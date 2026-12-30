//! Dynamic plugin loader for native targets.
//!
//! This module provides functionality to load mimium plugins from shared
//! libraries (DLL/SO/DYLIB) at runtime. Plugins must export a standard set of
//! C-compatible functions that allow the runtime to discover and register them.
//!
//! # Plugin ABI
//!
//! A plugin library must export the following functions:
//!
//! - `mimium_plugin_abi() -> *const c_char`
//!   Returns the number of the plugin ABI, which has to equal [`PLUGIN_ABI`].
//!   The loader checks it before it calls anything else.
//!
//! - `mimium_plugin_metadata() -> *const PluginMetadata`
//!   Returns plugin name, version, and capabilities.
//!
//! - `mimium_plugin_create() -> *mut PluginInstance`
//!   Creates a new instance of the plugin.
//!
//! - `mimium_plugin_destroy(instance: *mut PluginInstance)`
//!   Destroys a plugin instance.
//!
//! - `mimium_plugin_free_buffer(ptr: *mut u8, len: usize)`
//!   Releases a buffer that a macro function of the plugin returned.
//!
//! It can also export `mimium_plugin_after_main(instance: *mut PluginInstance)`, which
//! is called after `main` was executed and before audio starts, on both backends.
//!
//! # Safety
//!
//! Loading plugins is inherently unsafe as it involves executing arbitrary code
//! from dynamic libraries. The loader performs basic validation but cannot
//! guarantee plugin correctness or safety.

#[cfg(not(target_arch = "wasm32"))]
use std::ffi::{CStr, c_char, c_void};
#[cfg(not(target_arch = "wasm32"))]
use std::path::{Path, PathBuf};
#[cfg(not(target_arch = "wasm32"))]
use std::sync::{Arc, Mutex, PoisonError};

#[cfg(not(target_arch = "wasm32"))]
use libloading::{Library, Symbol};

#[cfg(not(target_arch = "wasm32"))]
use crate::runtime::{ffi::RuntimeHandle, vm_ffi::runtime_handle_from_machine};

/// Number of the plugin ABI, compared for equality.
///
/// A plugin works with every host that has the same number, also if they were built with
/// other versions of mimium-lang or of the Rust compiler. The number is a string, so that
/// the type of `mimium_plugin_abi` never has to change.
///
/// # When to increase it
///
/// The ABI consists of the exports listed in the [module documentation](self), the
/// `repr(C)` types in their signatures, [`RuntimeHandle`], the format of
/// [`ffi_serde`](crate::runtime::ffi_serde), and the layout of arguments and results of
/// runtime functions. Any change to them needs a new number, except:
///
/// - A new export that is optional for the host. Older hosts ignore it, and the host has to
///   work with plugins that do not have it.
/// - A new function at the end of [`RuntimeVTable`](crate::runtime::ffi::RuntimeVTable).
///   Plugins have to check `size` before they use it.
/// - A new variant at the end of a serialized enum. A receiver that does not know it reports
///   an error for the data that contains it.
///
/// `PluginMetadata` and `FfiTypeInfo` cannot grow, because the host reads them by value and
/// in an array. Put new information in an optional export.
pub const PLUGIN_ABI: &CStr = c"1";

// The layouts below are part of the ABI. See `PLUGIN_ABI` before changing them.
#[cfg(target_pointer_width = "64")]
const _: () = {
    use std::mem::{offset_of, size_of};

    assert!(size_of::<PluginCapabilities>() == 3);
    assert!(offset_of!(PluginCapabilities, has_audio_worker) == 0);
    assert!(offset_of!(PluginCapabilities, has_macros) == 1);
    assert!(offset_of!(PluginCapabilities, has_runtime_functions) == 2);

    assert!(size_of::<PluginMetadata>() == 32);
    assert!(offset_of!(PluginMetadata, name) == 0);
    assert!(offset_of!(PluginMetadata, version) == 8);
    assert!(offset_of!(PluginMetadata, author) == 16);
    assert!(offset_of!(PluginMetadata, capabilities) == 24);

    assert!(size_of::<FfiTypeInfo>() == 32);
    assert!(offset_of!(FfiTypeInfo, name) == 0);
    assert!(offset_of!(FfiTypeInfo, type_data) == 8);
    assert!(offset_of!(FfiTypeInfo, type_len) == 16);
    assert!(offset_of!(FfiTypeInfo, stage) == 24);
};

// -------------------------------------------------------------------------
// Plugin interface types
// -------------------------------------------------------------------------

/// Metadata describing a plugin.
///
/// This struct is returned by the plugin's `mimium_plugin_metadata()` function
/// and provides basic information about the plugin.
#[repr(C)]
#[derive(Debug, Clone)]
pub struct PluginMetadata {
    /// Plugin name (null-terminated UTF-8).
    pub name: *const c_char,
    /// Plugin version string (null-terminated UTF-8).
    pub version: *const c_char,
    /// Author name (null-terminated UTF-8).
    pub author: *const c_char,
    /// Plugin capabilities flags.
    pub capabilities: PluginCapabilities,
}

// SAFETY: PluginMetadata contains only pointers to static strings that are
// guaranteed to outlive the program, so it is safe to share across threads.
#[cfg(not(target_arch = "wasm32"))]
unsafe impl Sync for PluginMetadata {}

// SAFETY: PluginMetadata contains only pointers to static strings that are
// guaranteed to outlive the program, so it is safe to send across threads.
#[cfg(not(target_arch = "wasm32"))]
unsafe impl Send for PluginMetadata {}

/// Flags describing plugin capabilities.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct PluginCapabilities {
    /// Plugin provides audio processing (has `on_sample` callback).
    pub has_audio_worker: bool,
    /// Plugin provides compile-time macros.
    pub has_macros: bool,
    /// Plugin provides runtime functions.
    pub has_runtime_functions: bool,
}

/// Opaque handle to a plugin instance.
///
/// The actual structure is defined by the plugin library; the runtime only
/// manipulates it through the plugin's exported functions.
#[repr(C)]
pub struct PluginInstance {
    _private: [u8; 0],
}

/// Type signature for plugin functions that use RuntimeHandle.
///
/// Plugin functions receive a mutable reference to the plugin instance and
/// a RuntimeHandle for accessing arguments and setting return values.
pub type PluginFunctionFn =
    unsafe extern "C" fn(instance: *mut PluginInstance, runtime: *mut RuntimeHandle) -> i64; // ReturnCode

/// Type signature for plugin macro functions.
///
/// Macro functions are compile-time transformations that take serialized
/// arguments and return a serialized result. The signature is:
///
/// - `instance`: Mutable pointer to the plugin instance
/// - `args_ptr`: Pointer to serialized arguments (see [`ffi_serde`](crate::runtime::ffi_serde))
/// - `args_len`: Length of the serialized arguments buffer
/// - `out_ptr`: Output pointer for the serialized result buffer
/// - `out_len`: Output length of the serialized result buffer
/// - Returns: Status code (0 = success, negative = error)
///
/// The plugin allocates the result buffer, so the host has to release it with
/// the plugin's `mimium_plugin_free_buffer`.
pub type PluginMacroFn = unsafe extern "C" fn(
    instance: *mut c_void,
    args_ptr: *const u8,
    args_len: usize,
    out_ptr: *mut *mut u8,
    out_len: *mut usize,
) -> i32;

// -------------------------------------------------------------------------
// Plugin function signatures
// -------------------------------------------------------------------------

/// Type of the `mimium_plugin_metadata` export.
type PluginMetadataFn = unsafe extern "C" fn() -> *const PluginMetadata;

/// Type of the `mimium_plugin_abi` export.
type PluginAbiFn = unsafe extern "C" fn() -> *const c_char;

/// Type of the `mimium_plugin_free_buffer` export.
type PluginFreeBufferFn = unsafe extern "C" fn(ptr: *mut u8, len: usize);

/// Type of the `mimium_plugin_create` export.
type PluginCreateFn = unsafe extern "C" fn() -> *mut PluginInstance;

/// Type of the `mimium_plugin_destroy` export.
type PluginDestroyFn = unsafe extern "C" fn(instance: *mut PluginInstance);

/// Type of the `mimium_plugin_after_main` export.
type PluginAfterMainFn = unsafe extern "C" fn(instance: *mut PluginInstance);

/// Type of the `mimium_plugin_get_function` export.
///
/// Returns a function pointer for the named plugin function, or null if not found.
type PluginGetFunctionFn = unsafe extern "C" fn(name: *const c_char) -> Option<PluginFunctionFn>;

/// Type of the `mimium_plugin_get_macro` export.
///
/// Returns a function pointer for the named macro function, or null if not found.
type PluginGetMacroFn = unsafe extern "C" fn(name: *const c_char) -> Option<PluginMacroFn>;

/// FFI-safe representation of type information.
///
/// Used to pass type information from plugins to the host.
#[repr(C)]
#[derive(Debug, Clone)]
pub struct FfiTypeInfo {
    /// Function/macro name (null-terminated UTF-8).
    pub name: *const c_char,
    /// Serialized type (see [`ffi_serde`](crate::runtime::ffi_serde)).
    pub type_data: *const u8,
    /// Length of serialized type data.
    pub type_len: usize,
    /// Stage where this function is available (0=Macro, 1=Machine, 2=Persistent).
    pub stage: u8,
}

// SAFETY: FfiTypeInfo contains only pointers to data that outlives the plugin,
// so it is safe to share across threads.
#[cfg(not(target_arch = "wasm32"))]
unsafe impl Sync for FfiTypeInfo {}

#[cfg(not(target_arch = "wasm32"))]
unsafe impl Send for FfiTypeInfo {}

/// Type of the `mimium_plugin_get_type_infos` export.
///
/// Returns an array of type information structures.
/// `out_len` is set to the number of elements in the returned array.
type PluginGetTypeInfosFn = unsafe extern "C" fn(out_len: *mut usize) -> *const FfiTypeInfo;

// -------------------------------------------------------------------------
// Loaded plugin handle
// -------------------------------------------------------------------------

/// A plugin instance together with the library that contains its code.
///
/// It is shared by everything that calls the plugin, so that both exist until the last
/// caller is dropped.
#[cfg(not(target_arch = "wasm32"))]
struct SharedInstance {
    ptr: *mut PluginInstance,
    /// Held during calls that can come from different threads.
    lock: Mutex<()>,
    destroy_fn: PluginDestroyFn,
    /// Dropped after `Drop::drop`, which still calls the library.
    _library: Library,
}

#[cfg(not(target_arch = "wasm32"))]
impl SharedInstance {
    /// Call `f` with the instance, while no other thread is in this method.
    ///
    /// `f` must not call this method again.
    fn with_lock<R>(&self, f: impl FnOnce(*mut PluginInstance) -> R) -> R {
        let _guard = self.lock.lock().unwrap_or_else(PoisonError::into_inner);
        f(self.ptr)
    }
}

#[cfg(not(target_arch = "wasm32"))]
impl Drop for SharedInstance {
    fn drop(&mut self) {
        // SAFETY: The instance was created by this library, and nothing else refers to it.
        unsafe { (self.destroy_fn)(self.ptr) };
    }
}

// SAFETY: Plugins have to support calls from different threads that do not overlap.
#[cfg(not(target_arch = "wasm32"))]
unsafe impl Send for SharedInstance {}
#[cfg(not(target_arch = "wasm32"))]
unsafe impl Sync for SharedInstance {}

/// A loaded plugin with its library and exported functions.
#[cfg(not(target_arch = "wasm32"))]
pub struct LoadedPlugin {
    /// Name of the library file, as returned by [`plugin_file_name`].
    file_name: Option<String>,
    /// Plugin metadata, which points into the library.
    metadata: PluginMetadata,
    /// The instance and the library.
    instance: Arc<SharedInstance>,
    /// Releases buffers returned by macro functions.
    free_buffer_fn: PluginFreeBufferFn,
    /// Hook called after `main` was executed (optional).
    after_main_fn: Option<PluginAfterMainFn>,
    /// Function lookup function pointer (optional).
    get_function_fn: Option<PluginGetFunctionFn>,
    /// Macro function lookup function pointer (optional).
    get_macro_fn: Option<PluginGetMacroFn>,
    /// Type information lookup function pointer (optional).
    get_type_infos_fn: Option<PluginGetTypeInfosFn>,
}

#[cfg(not(target_arch = "wasm32"))]
impl LoadedPlugin {
    /// Get plugin metadata.
    pub fn metadata(&self) -> &PluginMetadata {
        &self.metadata
    }

    /// Get the plugin name as a Rust string.
    pub fn name(&self) -> String {
        unsafe { CStr::from_ptr(self.metadata.name) }
            .to_string_lossy()
            .into_owned()
    }

    /// Get the plugin version as a Rust string.
    pub fn version(&self) -> String {
        unsafe { CStr::from_ptr(self.metadata.version) }
            .to_string_lossy()
            .into_owned()
    }

    /// Get a plugin function by name.
    ///
    /// Returns `None` if the function is not found or if the plugin doesn't
    /// support function lookup.
    pub fn get_function(&self, name: &str) -> Option<PluginFunctionFn> {
        let get_fn = self.get_function_fn?;
        let name_cstr = std::ffi::CString::new(name).ok()?;
        unsafe { get_fn(name_cstr.as_ptr()) }
    }

    /// Get a plugin macro function by name.
    ///
    /// Returns `None` if the macro is not found or if the plugin doesn't
    /// support macro function lookup.
    pub fn get_macro(&self, name: &str) -> Option<PluginMacroFn> {
        let get_fn = self.get_macro_fn?;
        let name_cstr = std::ffi::CString::new(name).ok()?;
        unsafe { get_fn(name_cstr.as_ptr()) }
    }

    /// Get type information from the plugin.
    ///
    /// Returns a vector of type information if the plugin supports it.
    pub fn get_type_infos(&self) -> Option<Vec<crate::plugin::ExtFunTypeInfo>> {
        use crate::interner::ToSymbol;
        use crate::plugin::{EvalStage, ExtFunTypeInfo};
        use crate::runtime::ffi_serde::deserialize_type;

        let get_fn = self.get_type_infos_fn?;
        let mut len: usize = 0;
        let array_ptr = unsafe { get_fn(&mut len as *mut usize) };

        if array_ptr.is_null() || len == 0 {
            crate::log::debug!("Plugin {} has no type info or returned null", self.name());
            return None;
        }

        crate::log::debug!("Plugin {} provided {} type info entries", self.name(), len);
        let mut result = Vec::with_capacity(len);
        for i in 0..len {
            let info = unsafe { &*array_ptr.add(i) };

            // Convert C string to Rust string
            let name_str = unsafe { CStr::from_ptr(info.name) }
                .to_string_lossy()
                .into_owned();
            let name = name_str.to_symbol();

            // Deserialize type data
            let type_slice = unsafe { std::slice::from_raw_parts(info.type_data, info.type_len) };
            let ty = match deserialize_type(type_slice) {
                Ok(t) => t,
                Err(e) => {
                    crate::log::warn!("Failed to deserialize type for {name_str}: {e}");
                    continue;
                }
            };

            // Convert stage number to EvalStage
            let stage = match info.stage {
                0 => EvalStage::Stage(0),   // Macro stage (compile-time)
                1 => EvalStage::Stage(1),   // Machine stage (runtime)
                2 => EvalStage::Persistent, // Persistent stage
                _ => {
                    crate::log::warn!("Unknown stage {} for {}", info.stage, name_str);
                    continue;
                }
            };

            result.push(ExtFunTypeInfo::new(name, ty, stage));
        }

        Some(result)
    }

    /// Get the plugin instance pointer (for advanced use).
    ///
    /// # Safety
    ///
    /// The returned pointer is valid for the lifetime of this LoadedPlugin.
    pub unsafe fn instance_ptr(&self) -> *mut PluginInstance {
        self.instance.ptr
    }
}

// -------------------------------------------------------------------------
// Dynamic plugin macro wrapper
// -------------------------------------------------------------------------

/// Wrapper for dynamically loaded plugin macro functions.
///
/// This implements the `MacroFunction` trait by calling the FFI bridge
/// and serializing/deserializing arguments and results.
#[cfg(not(target_arch = "wasm32"))]
pub struct DynPluginMacroInfo {
    name: crate::interner::Symbol,
    ty: crate::interner::TypeNodeId,
    instance: Arc<SharedInstance>,
    /// Macro function pointer
    macro_fn: PluginMacroFn,
    /// Releases the result buffer of the macro function
    free_buffer_fn: PluginFreeBufferFn,
}

#[cfg(not(target_arch = "wasm32"))]
impl DynPluginMacroInfo {
    /// Create a new dynamic plugin macro wrapper.
    ///
    /// # Safety
    ///
    /// - `macro_fn` must be a macro of the plugin of `instance`
    /// - `free_buffer_fn` must release the buffers returned by `macro_fn`
    unsafe fn new(
        name: crate::interner::Symbol,
        ty: crate::interner::TypeNodeId,
        instance: Arc<SharedInstance>,
        macro_fn: PluginMacroFn,
        free_buffer_fn: PluginFreeBufferFn,
    ) -> Self {
        Self {
            name,
            ty,
            instance,
            macro_fn,
            free_buffer_fn,
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
impl crate::plugin::MacroFunction for DynPluginMacroInfo {
    fn get_name(&self) -> crate::interner::Symbol {
        self.name
    }

    fn get_type(&self) -> crate::interner::TypeNodeId {
        self.ty
    }

    fn get_fn(&self) -> crate::plugin::MacroFunType {
        use std::cell::RefCell;
        use std::rc::Rc;

        let instance = self.instance.clone();
        let macro_fn = self.macro_fn;
        let free_buffer_fn = self.free_buffer_fn;

        Rc::new(RefCell::new(
            move |args: &[(crate::interpreter::Value, crate::interner::TypeNodeId)]| {
                use crate::runtime::ffi_serde::{deserialize_value, serialize_macro_args};

                // Serialize arguments
                let (args_bytes, handles) = match serialize_macro_args(args) {
                    Ok(b) => b,
                    Err(e) => {
                        crate::log::error!("Failed to serialize macro arguments: {e}");
                        let err_expr = crate::ast::Expr::Error
                            .into_id(crate::utils::metadata::Location::internal());
                        return crate::interpreter::Value::ErrorV(err_expr);
                    }
                };

                // Prepare output buffers
                let mut out_ptr: *mut u8 = std::ptr::null_mut();
                let mut out_len: usize = 0;

                // Call FFI function
                let result_code = instance.with_lock(|instance| unsafe {
                    macro_fn(
                        instance as *mut c_void,
                        args_bytes.as_ptr(),
                        args_bytes.len(),
                        &mut out_ptr,
                        &mut out_len,
                    )
                });

                if result_code != 0 {
                    crate::log::error!(
                        "Dynamic plugin macro function returned error code: {result_code}"
                    );
                    let err_expr = crate::ast::Expr::Error
                        .into_id(crate::utils::metadata::Location::internal());
                    return crate::interpreter::Value::ErrorV(err_expr);
                }

                if out_ptr.is_null() || out_len == 0 {
                    crate::log::error!("Dynamic plugin macro function returned null/empty result");
                    let err_expr = crate::ast::Expr::Error
                        .into_id(crate::utils::metadata::Location::internal());
                    return crate::interpreter::Value::ErrorV(err_expr);
                }

                // Deserialize result
                let out_bytes = unsafe { std::slice::from_raw_parts(out_ptr, out_len) };
                let result = match deserialize_value(out_bytes, &handles) {
                    Ok(v) => v,
                    Err(e) => {
                        crate::log::error!("Failed to deserialize macro result: {e}");
                        let err_expr = crate::ast::Expr::Error
                            .into_id(crate::utils::metadata::Location::internal());
                        crate::interpreter::Value::ErrorV(err_expr)
                    }
                };

                unsafe { free_buffer_fn(out_ptr, out_len) };

                result
            },
        ))
    }
}

// SAFETY: DynPluginMacroInfo doesn't implement Send/Sync by default due to raw pointers,
// but in our use case:
// - Macro functions are only called from the compiler thread, never concurrently
// - The instance is shared, so it is valid for the macro's lifetime
#[cfg(not(target_arch = "wasm32"))]
unsafe impl Send for DynPluginMacroInfo {}
#[cfg(not(target_arch = "wasm32"))]
unsafe impl Sync for DynPluginMacroInfo {}

// -------------------------------------------------------------------------
// Dynamic plugin runtime function wrapper
// -------------------------------------------------------------------------

/// Wrapper for dynamically loaded plugin runtime functions.
///
/// This implements the `MachineFunction` trait by calling the FFI bridge.
#[cfg(not(target_arch = "wasm32"))]
pub struct DynPluginFunctionInfo {
    name: crate::interner::Symbol,
    instance: Arc<SharedInstance>,
    function_fn: PluginFunctionFn,
}

#[cfg(not(target_arch = "wasm32"))]
impl DynPluginFunctionInfo {
    /// Create a new dynamic plugin function wrapper.
    ///
    /// # Safety
    ///
    /// `function_fn` must be a function of the plugin of `instance`.
    unsafe fn new(
        name: crate::interner::Symbol,
        instance: Arc<SharedInstance>,
        function_fn: PluginFunctionFn,
    ) -> Self {
        Self {
            name,
            instance,
            function_fn,
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
impl crate::plugin::MachineFunction for DynPluginFunctionInfo {
    fn get_name(&self) -> crate::interner::Symbol {
        self.name
    }

    fn get_fn(&self) -> crate::plugin::ExtClsType {
        use std::cell::RefCell;
        use std::rc::Rc;

        let instance = self.instance.clone();
        let function_fn = self.function_fn;

        Rc::new(RefCell::new(
            move |machine: &mut crate::runtime::vm::Machine| {
                // SAFETY: `machine` outlives the handle, which is only used in this call.
                let ret = unsafe {
                    let mut handle = runtime_handle_from_machine(machine);
                    instance.with_lock(|instance| function_fn(instance, &mut handle))
                };
                ret as crate::runtime::vm::ReturnCode
            },
        ))
    }
}

#[cfg(not(target_arch = "wasm32"))]
unsafe impl Send for DynPluginFunctionInfo {}
#[cfg(not(target_arch = "wasm32"))]
unsafe impl Sync for DynPluginFunctionInfo {}

// -------------------------------------------------------------------------
// Plugin loader
// -------------------------------------------------------------------------

/// Dynamic plugin loader.
///
/// Manages loading and unloading of plugin libraries. The loader searches
/// for plugins in standard directories and validates them before loading.
#[cfg(not(target_arch = "wasm32"))]
pub struct PluginLoader {
    /// All loaded plugins.
    plugins: Vec<LoadedPlugin>,
}

#[cfg(not(target_arch = "wasm32"))]
impl PluginLoader {
    /// Create a new plugin loader.
    pub fn new() -> Self {
        Self {
            plugins: Vec::new(),
        }
    }

    /// Load a plugin from the specified path.
    ///
    /// The path should point to a shared library without extension
    /// (e.g., "path/to/plugin" will load "path/to/plugin.dll" on Windows).
    pub fn load_plugin<P: AsRef<Path>>(&mut self, path: P) -> Result<(), PluginLoaderError> {
        let base_path = path.as_ref();
        let lib_path = get_library_path(base_path)?;

        // Load library
        // SAFETY: Loading arbitrary code is inherently unsafe.
        let library = unsafe { Library::new(&lib_path) }
            .map_err(|e| PluginLoaderError::LoadFailed(lib_path.clone(), e.to_string()))?;

        check_abi(&library)?;

        // Load required symbols
        let metadata_fn: Symbol<PluginMetadataFn> = unsafe {
            library
                .get(b"mimium_plugin_metadata\0")
                .map_err(|_| PluginLoaderError::MissingSymbol("mimium_plugin_metadata"))?
        };

        let create_fn: Symbol<PluginCreateFn> = unsafe {
            library
                .get(b"mimium_plugin_create\0")
                .map_err(|_| PluginLoaderError::MissingSymbol("mimium_plugin_create"))?
        };

        let destroy_fn: Symbol<PluginDestroyFn> = unsafe {
            library
                .get(b"mimium_plugin_destroy\0")
                .map_err(|_| PluginLoaderError::MissingSymbol("mimium_plugin_destroy"))?
        };

        let free_buffer_fn: Symbol<PluginFreeBufferFn> = unsafe {
            library
                .get(b"mimium_plugin_free_buffer\0")
                .map_err(|_| PluginLoaderError::MissingSymbol("mimium_plugin_free_buffer"))?
        };

        // Try to load the optional after_main symbol
        let after_main_fn: Option<Symbol<PluginAfterMainFn>> =
            unsafe { library.get(b"mimium_plugin_after_main\0").ok() };

        // Try to load the optional get_function symbol
        let get_function_fn: Option<Symbol<PluginGetFunctionFn>> =
            unsafe { library.get(b"mimium_plugin_get_function\0").ok() };

        // Try to load the optional get_macro symbol
        let get_macro_fn: Option<Symbol<PluginGetMacroFn>> =
            unsafe { library.get(b"mimium_plugin_get_macro\0").ok() };

        // Try to load the optional get_type_infos symbol
        let get_type_infos_fn: Option<Symbol<PluginGetTypeInfosFn>> =
            unsafe { library.get(b"mimium_plugin_get_type_infos\0").ok() };

        // Get metadata
        let metadata_ptr = unsafe { metadata_fn() };
        if metadata_ptr.is_null() {
            return Err(PluginLoaderError::InvalidMetadata);
        }
        let metadata = unsafe { (*metadata_ptr).clone() };

        // Create instance
        let instance = unsafe { create_fn() };
        if instance.is_null() {
            return Err(PluginLoaderError::CreateFailed);
        }

        // Copy the destroy function pointer before moving library
        let destroy_fn_ptr = *destroy_fn;
        let free_buffer_fn_ptr = *free_buffer_fn;
        let after_main_fn_ptr = after_main_fn.as_ref().map(|f| **f);
        let get_function_fn_ptr = get_function_fn.as_ref().map(|f| **f);
        let get_macro_fn_ptr = get_macro_fn.as_ref().map(|f| **f);
        let get_type_infos_fn_ptr = get_type_infos_fn.as_ref().map(|f| **f);

        // Store the loaded plugin
        let plugin = LoadedPlugin {
            file_name: plugin_file_name(&lib_path).map(str::to_string),
            metadata,
            instance: Arc::new(SharedInstance {
                ptr: instance,
                lock: Mutex::new(()),
                destroy_fn: destroy_fn_ptr,
                _library: library,
            }),
            free_buffer_fn: free_buffer_fn_ptr,
            after_main_fn: after_main_fn_ptr,
            get_function_fn: get_function_fn_ptr,
            get_macro_fn: get_macro_fn_ptr,
            get_type_infos_fn: get_type_infos_fn_ptr,
        };

        crate::log::info!("Loaded plugin: {} v{}", plugin.name(), plugin.version());
        let names: Vec<_> = self
            .exported_functions()
            .map(|(_, info)| info.name)
            .collect();
        plugin
            .get_type_infos()
            .unwrap_or_default()
            .iter()
            .filter(|info| names.contains(&info.name))
            .for_each(|info| {
                crate::log::warn!(
                    "Ignoring {} of plugin {}, because another plugin defines it already",
                    info.name,
                    plugin.name()
                )
            });
        self.plugins.push(plugin);

        Ok(())
    }

    /// Load all plugins from a specific directory, except the libraries in `skip`.
    ///
    /// A plugin that cannot be loaded, or is loaded already, is passed over. The result is the
    /// number of plugins from this directory that are available, including those that were loaded
    /// before. See [`skipped_by_default`] for `skip`.
    pub fn load_plugins_from_dir<P: AsRef<Path>>(
        &mut self,
        dir: P,
        skip: &[&str],
    ) -> Result<usize, PluginLoaderError> {
        let plugin_dir = dir.as_ref();

        if !plugin_dir.exists() {
            crate::log::debug!("Plugin directory not found: {}", plugin_dir.display());
            return Ok(0);
        }

        let mut loaded_count = 0;
        for entry in std::fs::read_dir(plugin_dir)
            .map_err(|e| PluginLoaderError::DirectoryReadFailed(plugin_dir.to_path_buf(), e))?
        {
            let entry = entry
                .map_err(|e| PluginLoaderError::DirectoryReadFailed(plugin_dir.to_path_buf(), e))?;
            let path = entry.path();

            if is_library_file(&path) && is_mimium_plugin(&path) {
                if is_skipped(&path, skip) {
                    crate::log::debug!("Skipping plugin by name: {}", path.display());
                    continue;
                }

                // Compare the whole name, so that `mimium_delay` does not hide `mimium_delay_line`.
                let already_loaded = self.plugins.iter().any(|p| {
                    let name = plugin_file_name(&path);
                    name == p.file_name.as_deref() || name == Some(&library_name(&p.name()))
                });

                if already_loaded {
                    crate::log::debug!("Skipping already loaded plugin: {}", path.display());
                    loaded_count += 1;
                    continue;
                }

                // Remove extension for load_plugin
                let stem = path.with_extension("");
                match self.load_plugin(&stem) {
                    Ok(_) => {
                        loaded_count += 1;
                    }
                    Err(e) => {
                        crate::log::warn!("Failed to load plugin {}: {e}", path.display());
                    }
                }
            }
        }

        Ok(loaded_count)
    }

    /// Load all plugins in a directory that the user selected.
    ///
    /// Files are chosen by the same naming convention as in the plugin directories. But a
    /// missing directory and a plugin that cannot be loaded are errors here. Libraries in `skip`,
    /// those with the same file name as a loaded plugin, and plugins that cannot be initialized on
    /// this computer are left out with a warning.
    pub fn load_all_from_dir<P: AsRef<Path>>(
        &mut self,
        dir: P,
        skip: &[&str],
    ) -> Result<usize, PluginLoaderError> {
        let dir = dir.as_ref();
        let mut paths = std::fs::read_dir(dir)
            .and_then(|entries| {
                entries
                    .map(|entry| entry.map(|e| e.path()))
                    .collect::<Result<Vec<_>, _>>()
            })
            .map_err(|e| PluginLoaderError::DirectoryReadFailed(dir.to_path_buf(), e))?;
        paths.retain(|path| is_library_file(path) && is_mimium_plugin(path));
        // The order in a directory differs between systems.
        paths.sort();
        paths.iter().try_fold(0, |count, path| {
            let name = plugin_file_name(path);
            if is_skipped(path, skip) {
                crate::log::warn!("Ignoring {}: mimium provides it itself", path.display());
                Ok(count)
            } else if self.plugins.iter().any(|p| p.file_name.as_deref() == name) {
                crate::log::warn!(
                    "Ignoring {}: a plugin with the same file name is loaded already",
                    path.display()
                );
                Ok(count)
            } else {
                match self.load_plugin(path) {
                    Ok(()) => Ok(count + 1),
                    // The file is fine, but the computer lacks something, such as a MIDI system.
                    // Programs that do not use the plugin still work.
                    Err(PluginLoaderError::CreateFailed) => {
                        crate::log::warn!(
                            "{} could not be initialized, so its functions are not available",
                            path.display()
                        );
                        Ok(count)
                    }
                    Err(e @ PluginLoaderError::LoadFailed(..)) => Err(e),
                    Err(e) => Err(PluginLoaderError::InFile(path.clone(), Box::new(e))),
                }
            }
        })
    }

    /// Load all plugins from the standard plugin directory, except the libraries in `skip`.
    pub fn load_builtin_plugins(&mut self, skip: &[&str]) -> Result<(), PluginLoaderError> {
        let plugin_dir = get_plugin_directory()?;
        self.load_plugins_from_dir(plugin_dir, skip)?;
        Ok(())
    }

    /// Get a list of all loaded plugins.
    pub fn loaded_plugins(&self) -> &[LoadedPlugin] {
        &self.plugins
    }

    /// Get type information from all loaded plugins.
    pub fn get_type_infos(&self) -> Vec<crate::plugin::ExtFunTypeInfo> {
        self.exported_functions().map(|(_, info)| info).collect()
    }

    /// Functions and macros of all plugins.
    ///
    /// If several plugins define a name, only the one that was loaded first counts. Types,
    /// macros, and the functions on both backends have to agree on this.
    fn exported_functions(
        &self,
    ) -> impl Iterator<Item = (&LoadedPlugin, crate::plugin::ExtFunTypeInfo)> {
        let mut owners = std::collections::HashMap::new();
        self.plugins
            .iter()
            .enumerate()
            .flat_map(|(index, plugin)| {
                plugin
                    .get_type_infos()
                    .unwrap_or_default()
                    .into_iter()
                    .map(move |info| (index, plugin, info))
            })
            .filter(move |(index, _, info)| *owners.entry(info.name).or_insert(*index) == *index)
            .map(|(_, plugin, info)| (plugin, info))
    }

    /// Get all macro functions from loaded plugins with their type information.
    ///
    /// Discovers macros automatically by iterating type info entries with
    /// stage 0 (macro/compile-time) and looking up the corresponding FFI
    /// function from `mimium_plugin_get_macro`.
    pub fn get_macro_functions(
        &self,
    ) -> Vec<(
        crate::interner::Symbol,
        crate::interner::TypeNodeId,
        Box<dyn crate::plugin::MacroFunction>,
    )> {
        self.exported_functions()
            .filter(|(plugin, info)| {
                plugin.metadata.capabilities.has_macros
                    && matches!(info.stage, crate::plugin::EvalStage::Stage(0))
            })
            .filter_map(|(plugin, info)| {
                let macro_fn = plugin.get_macro(info.name.as_str())?;
                // SAFETY: The instance and the macro belong to the same loaded plugin.
                let wrapper = unsafe {
                    DynPluginMacroInfo::new(
                        info.name,
                        info.ty,
                        plugin.instance.clone(),
                        macro_fn,
                        plugin.free_buffer_fn,
                    )
                };
                crate::log::info!("Registered dynamic macro: {}", info.name);
                let wrapper = Box::new(wrapper) as Box<dyn crate::plugin::MacroFunction>;
                Some((info.name, info.ty, wrapper))
            })
            .collect()
    }

    /// Get all runtime functions from loaded plugins.
    ///
    /// Discovers runtime functions by iterating type info entries with
    /// stage 1 (machine/runtime) and looking up the corresponding FFI
    /// function from `mimium_plugin_get_function`.
    pub fn get_runtime_functions(&self) -> Vec<Box<dyn crate::plugin::MachineFunction>> {
        self.runtime_functions()
            .map(|(plugin, name, func)| {
                crate::log::info!("Registered dynamic runtime function: {name}");
                // SAFETY: The instance and the function belong to the same loaded plugin.
                let wrapper =
                    unsafe { DynPluginFunctionInfo::new(name, plugin.instance.clone(), func) };
                Box::new(wrapper) as Box<dyn crate::plugin::MachineFunction>
            })
            .collect()
    }

    /// Get all runtime functions from loaded plugins as handlers for the WASM backend.
    ///
    /// Handlers can be called at the same time by the audio thread and by the thread that
    /// prepares the next module for a hot swap, so they lock the plugin.
    pub fn get_wasm_plugin_fns(&self) -> crate::runtime::wasm::WasmPluginFnMap {
        let mut fns = crate::runtime::wasm::WasmPluginFnMap::new();
        for (plugin, name, func) in self.runtime_functions() {
            let instance = plugin.instance.clone();
            fns.insert_handle_fn(
                name.to_string(),
                Arc::new(move |handle| {
                    // SAFETY: The instance and the function belong to the same plugin.
                    instance.with_lock(|instance| unsafe { func(instance, handle) });
                }),
            );
        }
        fns
    }

    /// Call the hook after `main` of all plugins that have one.
    pub fn run_after_main(&self) {
        for plugin in &self.plugins {
            if let Some(hook) = plugin.after_main_fn {
                // SAFETY: The instance and the hook belong to the same plugin.
                plugin
                    .instance
                    .with_lock(|instance| unsafe { hook(instance) });
            }
        }
    }

    /// Runtime functions of all plugins, discovered from their type information.
    fn runtime_functions(
        &self,
    ) -> impl Iterator<Item = (&LoadedPlugin, crate::interner::Symbol, PluginFunctionFn)> {
        self.exported_functions()
            .filter(|(plugin, info)| {
                plugin.metadata.capabilities.has_runtime_functions
                    && matches!(info.stage, crate::plugin::EvalStage::Stage(1))
            })
            .filter_map(|(plugin, info)| {
                plugin
                    .get_function(info.name.as_str())
                    .map(|func| (plugin, info.name, func))
            })
    }
}

#[cfg(not(target_arch = "wasm32"))]
impl Default for PluginLoader {
    fn default() -> Self {
        Self::new()
    }
}

// -------------------------------------------------------------------------
// Error types
// -------------------------------------------------------------------------

/// Errors that can occur during plugin loading.
#[derive(Debug)]
pub enum PluginLoaderError {
    /// Failed to load the library file.
    LoadFailed(PathBuf, String),
    /// Failure to load the plugin in this file.
    InFile(PathBuf, Box<PluginLoaderError>),
    /// Required symbol not found in the library.
    MissingSymbol(&'static str),
    /// The plugin was built for another ABI. `None` if it does not state one.
    IncompatibleAbi(Option<String>),
    /// Plugin metadata is invalid or null.
    InvalidMetadata,
    /// Plugin instance creation failed (returned null).
    CreateFailed,
    /// Failed to determine plugin directory.
    PluginDirectoryNotFound,
    /// Failed to read plugin directory.
    DirectoryReadFailed(PathBuf, std::io::Error),
    /// Invalid library path.
    InvalidPath,
}

impl std::fmt::Display for PluginLoaderError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::LoadFailed(path, msg) => {
                write!(f, "Failed to load plugin from {}: {}", path.display(), msg)
            }
            Self::InFile(path, error) => {
                write!(f, "Failed to load plugin from {}: {error}", path.display())
            }
            Self::MissingSymbol(name) => write!(f, "Missing required symbol: {}", name),
            Self::IncompatibleAbi(found) => write!(
                f,
                "The plugin has the ABI \"{}\", but this version of mimium needs \"{}\". \
                 Use a version of the plugin that was built for this ABI",
                found.as_deref().unwrap_or("unknown"),
                PLUGIN_ABI.to_string_lossy()
            ),
            Self::InvalidMetadata => write!(f, "Invalid or null plugin metadata"),
            Self::CreateFailed => write!(f, "Plugin instance creation failed"),
            Self::PluginDirectoryNotFound => write!(f, "Plugin directory not found"),
            Self::DirectoryReadFailed(path, err) => {
                write!(f, "Failed to read directory {}: {}", path.display(), err)
            }
            Self::InvalidPath => write!(f, "Invalid plugin path"),
        }
    }
}

impl std::error::Error for PluginLoaderError {}

// -------------------------------------------------------------------------
// Helper functions
// -------------------------------------------------------------------------

/// Check that a library was built for the plugin ABI of this host.
#[cfg(not(target_arch = "wasm32"))]
fn check_abi(library: &Library) -> Result<(), PluginLoaderError> {
    let abi = unsafe { library.get::<PluginAbiFn>(b"mimium_plugin_abi\0") }
        .ok()
        .map(|abi_fn| unsafe { abi_fn() })
        .filter(|abi| !abi.is_null())
        // SAFETY: The plugin returns a static null-terminated string.
        .map(|abi| unsafe { CStr::from_ptr(abi) });
    compare_abi(abi)
}

#[cfg(not(target_arch = "wasm32"))]
fn compare_abi(found: Option<&CStr>) -> Result<(), PluginLoaderError> {
    if found == Some(PLUGIN_ABI) {
        Ok(())
    } else {
        Err(PluginLoaderError::IncompatibleAbi(
            found.map(|abi| abi.to_string_lossy().into_owned()),
        ))
    }
}

/// Get the standard plugin directory.
///
/// Resolution order:
/// 1. `MIMIUM_PLUGIN_DIR` environment variable (if set)
/// 2. `$HOME/.mimium/plugins` (cross-platform default)
#[cfg(not(target_arch = "wasm32"))]
fn get_plugin_directory() -> Result<PathBuf, PluginLoaderError> {
    // Try environment variable first
    if let Ok(dir) = std::env::var("MIMIUM_PLUGIN_DIR") {
        return Ok(PathBuf::from(dir));
    }

    // Cross-platform default: $HOME/.mimium/plugins
    #[cfg(target_os = "windows")]
    let home = std::env::var("USERPROFILE").ok();
    #[cfg(not(target_os = "windows"))]
    let home = std::env::var("HOME").ok();

    home.map(|h| PathBuf::from(h).join(".mimium").join("plugins"))
        .ok_or(PluginLoaderError::PluginDirectoryNotFound)
}

/// Determine the correct library path with platform-specific extension.
#[cfg(not(target_arch = "wasm32"))]
fn get_library_path(base_path: &Path) -> Result<PathBuf, PluginLoaderError> {
    #[cfg(target_os = "windows")]
    let ext = "dll";

    #[cfg(target_os = "linux")]
    let ext = "so";

    #[cfg(target_os = "macos")]
    let ext = "dylib";

    Ok(base_path.with_extension(ext))
}

/// Check if a path is a library file.
#[cfg(not(target_arch = "wasm32"))]
fn is_library_file(path: &Path) -> bool {
    if let Some(ext) = path.extension() {
        #[cfg(target_os = "windows")]
        return ext == "dll";

        #[cfg(target_os = "linux")]
        return ext == "so";

        #[cfg(target_os = "macos")]
        return ext == "dylib";
    }
    false
}

/// Check if a library file is a mimium plugin based on naming convention.
/// Returns true if the file name starts with "mimium_" or "libmimium_".
#[cfg(not(target_arch = "wasm32"))]
fn is_mimium_plugin(path: &Path) -> bool {
    plugin_file_name(path).is_some()
}

/// Plugins that are not loaded from any directory, because the host provides them as system
/// plugins. The names are those of the libraries, without the prefix `lib` and the extension.
///
/// `guitools` needs the main loop of the host. `symphonia` is only a system plugin on the WASM
/// backend.
#[cfg(not(target_arch = "wasm32"))]
pub fn skipped_by_default(use_wasm_backend: bool) -> &'static [&'static str] {
    if use_wasm_backend {
        &["mimium_guitools", "mimium_symphonia"]
    } else {
        &["mimium_guitools"]
    }
}

#[cfg(not(target_arch = "wasm32"))]
fn is_skipped(path: &Path, skip: &[&str]) -> bool {
    plugin_file_name(path).is_some_and(|name| skip.contains(&name))
}

/// Name of a plugin library without the prefix `lib` and the extension, such as `mimium_midi`.
#[cfg(not(target_arch = "wasm32"))]
fn plugin_file_name(path: &Path) -> Option<&str> {
    let stem = path.file_stem()?.to_str()?;
    let name = stem.strip_prefix("lib").unwrap_or(stem);
    name.starts_with("mimium_").then_some(name)
}

/// Library name of a plugin with the given name: `mimium_midi` for `mimium-midi` and `midi`.
#[cfg(not(target_arch = "wasm32"))]
fn library_name(plugin_name: &str) -> String {
    let name = plugin_name.replace('-', "_");
    format!("mimium_{}", name.strip_prefix("mimium_").unwrap_or(&name))
}

// -------------------------------------------------------------------------
// Tests
// -------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn test_loader_creation() {
        let loader = PluginLoader::new();
        assert_eq!(loader.loaded_plugins().len(), 0);
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn test_abi_has_to_match() {
        assert!(compare_abi(Some(PLUGIN_ABI)).is_ok());
        assert!(matches!(
            compare_abi(Some(c"mimium-0.0.0+rustc-1.0.0")),
            Err(PluginLoaderError::IncompatibleAbi(Some(_)))
        ));
        assert!(matches!(
            compare_abi(None),
            Err(PluginLoaderError::IncompatibleAbi(None))
        ));
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn test_library_path() {
        let base = Path::new("/test/plugin");
        let lib_path = get_library_path(base).unwrap();

        #[cfg(target_os = "windows")]
        assert_eq!(lib_path, Path::new("/test/plugin.dll"));

        #[cfg(target_os = "linux")]
        assert_eq!(lib_path, Path::new("/test/plugin.so"));

        #[cfg(target_os = "macos")]
        assert_eq!(lib_path, Path::new("/test/plugin.dylib"));
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn test_plugin_file_name() {
        let is_file_of = |file: &str, plugin: &str| {
            plugin_file_name(Path::new(file)) == Some(&library_name(plugin))
        };
        assert!(is_file_of("/p/libmimium_midi.so", "mimium-midi"));
        assert!(is_file_of("mimium_midi.dll", "midi"));
        assert!(!is_file_of("libmimium_midi_clock.so", "mimium-midi"));
        assert_eq!(plugin_file_name(Path::new("libother.so")), None);
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn test_is_library_file() {
        #[cfg(target_os = "windows")]
        {
            assert!(is_library_file(Path::new("plugin.dll")));
            assert!(!is_library_file(Path::new("plugin.so")));
        }

        #[cfg(target_os = "linux")]
        {
            assert!(is_library_file(Path::new("plugin.so")));
            assert!(!is_library_file(Path::new("plugin.dll")));
        }

        #[cfg(target_os = "macos")]
        {
            assert!(is_library_file(Path::new("plugin.dylib")));
            assert!(!is_library_file(Path::new("plugin.so")));
        }
    }
}
