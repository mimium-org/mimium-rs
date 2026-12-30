//! WASM-backed implementation of [`RuntimeVTable`], for plugin functions that use a
//! [`RuntimeHandle`].

use std::ffi::c_void;

use wasmtime::{FuncType, Linker, Val, ValType};

use super::{RuntimeState, WasmPluginHandleFn};
use crate::runtime::ffi::{RuntimeHandle, RuntimeVTable};
use crate::runtime::primitives::Word;

/// Memory for the arguments and results of plugin calls.
#[derive(Default)]
pub(super) struct CallBuffers {
    args: Vec<Word>,
    results: Vec<Word>,
}

/// A single call of a plugin function.
struct PluginCall<'a> {
    args: &'a [Word],
    results: &'a mut [Word],
    /// Linear memory of the module, which contains the strings.
    memory: &'a [u8],
}

impl PluginCall<'_> {
    fn arg(&self, idx: u32) -> Word {
        self.args.get(idx as usize).copied().unwrap_or(0)
    }

    /// Decode a string made by `WasmGenerator::static_string`.
    fn string(&self, idx: u32) -> Option<&[u8]> {
        let word = *self.args.get(idx as usize)?;
        let address = word as u32 as usize;
        let len = (word >> 32) as usize;
        self.memory.get(address..address.checked_add(len)?)
    }
}

unsafe extern "C" fn get_arg_f64(rt: *mut c_void, idx: u32) -> f64 {
    f64::from_bits(unsafe { get_arg_raw(rt, idx) })
}

unsafe extern "C" fn set_return_f64(rt: *mut c_void, idx: u32, value: f64) {
    let call = unsafe { &mut *(rt as *mut PluginCall) };
    if let Some(result) = call.results.get_mut(idx as usize) {
        *result = value.to_bits();
    }
}

unsafe extern "C" fn get_arg_string(rt: *mut c_void, idx: u32, out_len: *mut usize) -> *const u8 {
    let call = unsafe { &*(rt as *const PluginCall) };
    call.string(idx).map_or(std::ptr::null(), |text| {
        unsafe { *out_len = text.len() };
        text.as_ptr()
    })
}

unsafe extern "C" fn get_arg_raw(rt: *mut c_void, idx: u32) -> u64 {
    unsafe { &*(rt as *const PluginCall) }.arg(idx)
}

unsafe extern "C" fn resolve_closure(_rt: *mut c_void, heap_handle: u64) -> u64 {
    heap_handle
}

unsafe extern "C" fn execute_closure(_rt: *mut c_void, _closure_handle: u64) -> i64 {
    log::error!("Plugin functions cannot execute closures on the WASM backend");
    -1
}

static WASM_RUNTIME_VTABLE: RuntimeVTable = RuntimeVTable {
    size: size_of::<RuntimeVTable>(),
    get_arg_f64,
    set_return_f64,
    get_arg_string,
    get_arg_raw,
    resolve_closure,
    execute_closure,
};

fn val_to_word(val: &Val) -> Word {
    match val {
        Val::F64(bits) => *bits,
        Val::I64(n) => *n as Word,
        Val::I32(n) => *n as u32 as Word,
        _ => 0,
    }
}

/// Register `handler` as the import `plugin.name` of WASM modules.
///
/// `dest_words` is the size of a result that is written to the address given as the
/// last parameter. It is `None` for a result that is returned directly.
pub(super) fn register(
    linker: &mut Linker<RuntimeState>,
    name: &str,
    func_type: FuncType,
    dest_words: Option<usize>,
    handler: WasmPluginHandleFn,
) -> Result<(), String> {
    let result_type = func_type.results().next();
    linker
        .func_new(
            "plugin",
            name,
            func_type,
            move |mut caller, params, results| {
                let (dest, params) = match (dest_words, params.split_last()) {
                    (Some(_), Some((Val::I32(address), params))) => {
                        (Some(*address as u32 as usize), params)
                    }
                    _ => (None, params),
                };
                // Buffers are reused, because this runs on the audio thread. A nested call
                // would only find empty ones.
                let mut buffers = std::mem::take(&mut caller.data_mut().plugin_call_buffers);
                buffers.args.clear();
                buffers.args.extend(params.iter().map(val_to_word));
                buffers.results.clear();
                buffers.results.resize(dest_words.unwrap_or(1), 0);
                let memory = caller.data().memory;

                let mut call = PluginCall {
                    args: &buffers.args,
                    results: &mut buffers.results,
                    memory: memory.as_ref().map_or(&[], |m| m.data(&caller)),
                };
                // SAFETY: `call` outlives the handle and is the type that the vtable expects.
                let mut handle = unsafe {
                    RuntimeHandle::new(&raw mut call as *mut c_void, &WASM_RUNTIME_VTABLE)
                };
                handler(&mut handle);

                if let (Some(address), Some(memory)) = (dest, memory) {
                    for (i, word) in buffers.results.iter().enumerate() {
                        memory.write(&mut caller, address + i * 8, &word.to_le_bytes())?;
                    }
                } else if let (Some(result), Some(ty)) = (results.first_mut(), &result_type) {
                    let word = buffers.results[0];
                    *result = match ty {
                        ValType::I64 => Val::I64(word as i64),
                        ValType::I32 => Val::I32(word as i32),
                        _ => Val::F64(word),
                    };
                }
                caller.data_mut().plugin_call_buffers = buffers;
                Ok(())
            },
        )
        .map(|_| ())
        .map_err(|e| format!("Failed to register plugin '{name}': {e}"))
}
