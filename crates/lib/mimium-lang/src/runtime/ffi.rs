//! C-compatible FFI layer for plugin communication.
//!
//! This module defines the stable ABI that plugins use to interact with the
//! runtime.  Instead of depending on [`vm::Machine`] directly, plugins receive
//! a [`RuntimeHandle`] whose function-pointer table ([`RuntimeVTable`]) is
//! backed by either the native VM or the WASM engine.
//!
//! # Design rationale
//!
//! *   **`RuntimeHandle`** wraps an opaque pointer together with a static
//!     vtable.  The pointer addresses the concrete backend (e.g. `Machine` or
//!     `WasmModule`) while the vtable provides generic accessors.
//!
//! *   **`RuntimeVTable`** contains only *generic* operations that every plugin
//!     may require — argument extraction, return-value writing, and time
//!     queries.  Plugin-specific actions (e.g. scheduling closures) live in the
//!     plugin's own API.
//!
//! *   The `extern "C"` calling convention and `#[repr(C)]` layout guarantee
//!     ABI stability across dynamic libraries and across languages.

use std::ffi::c_void;

// -------------------------------------------------------------------------
// Core FFI types
// -------------------------------------------------------------------------

/// Opaque, C-compatible handle passed to every plugin function.
///
/// The handle bundles a raw pointer to the actual runtime with a vtable of
/// accessor functions.  Plugins never dereference `runtime_ptr` directly;
/// instead they call through the [`RuntimeVTable`].
#[repr(C)]
pub struct RuntimeHandle {
    /// Opaque pointer to the concrete runtime (VM `Machine`, WASM store, …).
    pub(crate) runtime_ptr: *mut c_void,
    /// Static function table.
    ///
    /// This is not a reference, because the table of an older host can be smaller than
    /// `RuntimeVTable` in a newer plugin. Access only single fields.
    pub(crate) vtable: *const RuntimeVTable,
}

/// Function-pointer table for generic runtime operations.
///
/// Every entry uses the `extern "C"` ABI so that the vtable can be shared
/// across FFI boundaries (dynamic libraries, WASM host imports, etc.).
///
/// Note: Time and sample rate are not included here as they are managed at
/// the driver level and passed through `on_sample` callbacks when needed.
///
/// The table is part of the [plugin ABI](crate::plugin::loader::PLUGIN_ABI). New functions
/// can only be added at the end, and a plugin has to check that they are within `size`,
/// because the host can be older than the plugin. For the same reason, it must not make a
/// reference to the whole table.
#[repr(C)]
pub struct RuntimeVTable {
    /// Size of the table in bytes in the version of the host.
    pub size: usize,

    /// Read a float argument at `idx` (0-based, relative to the current
    /// call frame).
    pub get_arg_f64: unsafe extern "C" fn(rt: *mut c_void, idx: u32) -> f64,

    /// Write a float return value at `idx`.
    pub set_return_f64: unsafe extern "C" fn(rt: *mut c_void, idx: u32, value: f64),

    /// Read a string argument at `idx`.
    ///
    /// Returns a pointer to UTF-8 text without a terminator, and writes its
    /// length in bytes to `out_len`.  The host owns the text, which is valid for
    /// the duration of the current plugin call.  Returns null when the index
    /// is out of bounds.
    pub get_arg_string:
        unsafe extern "C" fn(rt: *mut c_void, idx: u32, out_len: *mut usize) -> *const u8,

    /// Read a raw `u64` argument at position `idx`.
    ///
    /// This provides access to the raw stack value without any type
    /// interpretation.  Used for opaque handles such as closure indices
    /// or heap indices.
    pub get_arg_raw: unsafe extern "C" fn(rt: *mut c_void, idx: u32) -> u64,

    /// Resolve a heap-allocated closure handle into an executable closure
    /// index, and return it as a raw `u64`.
    ///
    /// The input `heap_handle` is the raw stack value for a heap-allocated
    /// closure.  The returned value is the backend-specific closure
    /// identifier that can later be passed to `execute_closure` or stored
    /// for deferred execution.
    pub resolve_closure: unsafe extern "C" fn(rt: *mut c_void, heap_handle: u64) -> u64,

    /// Execute a previously resolved closure.
    ///
    /// `closure_handle` is the raw value returned by `resolve_closure`.
    /// After execution the closure resources may be released.
    /// Returns 0 on success.
    pub execute_closure: unsafe extern "C" fn(rt: *mut c_void, closure_handle: u64) -> i64,
}

// The layouts below are part of the plugin ABI. See `PLUGIN_ABI` before changing them.
#[cfg(target_pointer_width = "64")]
const _: () = {
    use std::mem::{offset_of, size_of};

    assert!(size_of::<RuntimeHandle>() == 16);
    assert!(offset_of!(RuntimeHandle, runtime_ptr) == 0);
    assert!(offset_of!(RuntimeHandle, vtable) == 8);

    assert!(offset_of!(RuntimeVTable, size) == 0);
    assert!(offset_of!(RuntimeVTable, get_arg_f64) == 8);
    assert!(offset_of!(RuntimeVTable, set_return_f64) == 16);
    assert!(offset_of!(RuntimeVTable, get_arg_string) == 24);
    assert!(offset_of!(RuntimeVTable, get_arg_raw) == 32);
    assert!(offset_of!(RuntimeVTable, resolve_closure) == 40);
    assert!(offset_of!(RuntimeVTable, execute_closure) == 48);
};

// SAFETY: RuntimeHandle is only accessed on a single thread at a time (the
// audio thread or the main thread) and every raw pointer it contains is
// thread-confined in practice.
unsafe impl Send for RuntimeHandle {}

// -------------------------------------------------------------------------
// Safe Rust API over the raw handle
// -------------------------------------------------------------------------

impl RuntimeHandle {
    /// Create a new handle from a raw pointer and a vtable.
    ///
    /// # Safety
    ///
    /// `runtime_ptr` must point to a valid object whose lifetime exceeds that
    /// of the returned handle.  The vtable functions must be consistent with
    /// the runtime type behind the pointer.
    pub unsafe fn new(runtime_ptr: *mut c_void, vtable: &'static RuntimeVTable) -> Self {
        Self {
            runtime_ptr,
            vtable: &raw const *vtable,
        }
    }

    /// Read a `f64` argument at position `idx`.
    #[inline]
    pub fn get_arg_f64(&self, idx: u32) -> f64 {
        unsafe { ((*self.vtable).get_arg_f64)(self.runtime_ptr, idx) }
    }

    /// Write a `f64` return value at position `idx`.
    #[inline]
    pub fn set_return_f64(&mut self, idx: u32, value: f64) {
        unsafe { ((*self.vtable).set_return_f64)(self.runtime_ptr, idx, value) }
    }

    /// Read a string argument at position `idx`.
    ///
    /// Returns `None` when the vtable function returns a null pointer.
    pub fn get_arg_string(&self, idx: u32) -> Option<String> {
        let mut len = 0;
        let ptr = unsafe { ((*self.vtable).get_arg_string)(self.runtime_ptr, idx, &mut len) };
        (!ptr.is_null()).then(|| {
            // SAFETY: The host returned `len` bytes that are valid during this call.
            let bytes = unsafe { std::slice::from_raw_parts(ptr, len) };
            String::from_utf8_lossy(bytes).into_owned()
        })
    }

    /// Read a raw `u64` stack value at position `idx`.
    ///
    /// Use this for opaque handles (e.g. closure references) rather than
    /// interpreting the value as a typed quantity.
    #[inline]
    pub fn get_arg_raw(&self, idx: u32) -> u64 {
        unsafe { ((*self.vtable).get_arg_raw)(self.runtime_ptr, idx) }
    }

    /// Resolve a heap-allocated closure handle into an executable closure
    /// identifier.
    #[inline]
    pub fn resolve_closure(&self, heap_handle: u64) -> u64 {
        unsafe { ((*self.vtable).resolve_closure)(self.runtime_ptr, heap_handle) }
    }

    /// Execute a resolved closure and release its resources.
    ///
    /// Returns 0 on success.
    #[inline]
    pub fn execute_closure(&mut self, closure_handle: u64) -> i64 {
        unsafe { ((*self.vtable).execute_closure)(self.runtime_ptr, closure_handle) }
    }
}
