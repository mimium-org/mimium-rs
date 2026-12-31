// Wasmtime execution engine utilities
//
// This module provides higher-level execution utilities for the WASM runtime.

use super::{DspCaller, WasmModule, WasmRuntime};
use crate::compiler::IoChannelInfo;
use crate::mir::StateType;
use crate::runtime::primitives::Word;
use crate::runtime::{DspRuntime, ProgramPayload, ReturnCode, Time};
use state_tree::tree::StateTreeSkeleton;
use std::sync::{
    Arc,
    atomic::{AtomicU64, Ordering},
    mpsc,
};

/// High-level WASM execution engine
pub struct WasmEngine {
    runtime: WasmRuntime,
    current_module: Option<WasmModule>,
    /// Specialized typed caller for the `dsp` export; avoids Val/Vec overhead.
    dsp_caller: Option<DspCaller>,
    /// Channels of `dsp`, if the loaded module contains them.
    io_channels: Option<IoChannelInfo>,
    /// Audio workers that belong to the program of this engine, while it is not running.
    audioworkers: Option<Vec<Box<dyn super::WasmSystemPluginAudioWorker>>>,
}

impl WasmEngine {
    /// Create a new WASM execution engine.
    ///
    /// `ext_fns` provides external function type info from all plugin sources
    /// so that the runtime can register host trampolines for plugin functions.
    /// `plugin_fns` is an optional map of plugin function name to handler closures.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn new(
        ext_fns: &[crate::plugin::ExtFunTypeInfo],
        plugin_fns: Option<crate::runtime::wasm::WasmPluginFnMap>,
    ) -> Result<Self, String> {
        let runtime = WasmRuntime::new(ext_fns, plugin_fns)?;
        Ok(Self {
            runtime,
            current_module: None,
            dsp_caller: None,
            io_channels: None,
            audioworkers: None,
        })
    }

    /// Create a new WASM execution engine for wasm32 target.
    #[cfg(target_arch = "wasm32")]
    pub fn new(ext_fns: &[crate::plugin::ExtFunTypeInfo]) -> Result<Self, String> {
        let runtime = WasmRuntime::new(ext_fns)?;
        Ok(Self {
            runtime,
            current_module: None,
            dsp_caller: None,
            io_channels: None,
            audioworkers: None,
        })
    }

    /// Set the audio workers that replace the running ones when this engine is swapped in.
    ///
    /// Without this call, the running workers are kept.
    pub fn set_audioworkers_for_swap(
        &mut self,
        workers: Vec<Box<dyn super::WasmSystemPluginAudioWorker>>,
    ) {
        self.audioworkers = Some(workers);
    }

    /// Load a WASM module for execution
    pub fn load_module(&mut self, wasm_bytes: &[u8]) -> Result<(), String> {
        let mut module = self.runtime.load_module(wasm_bytes)?;
        self.io_channels = crate::compiler::wasmgen::read_dsp_io_channels(wasm_bytes);
        self.dsp_caller = module.make_dsp_caller("dsp");
        self.current_module = Some(module);
        Ok(())
    }

    /// Load a precompiled/serialized WASM module for execution.
    pub fn load_precompiled_module(&mut self, serialized_module: &[u8]) -> Result<(), String> {
        let mut module = self.runtime.load_precompiled_module(serialized_module)?;
        self.io_channels = None;
        self.dsp_caller = module.make_dsp_caller("dsp");
        self.current_module = Some(module);
        Ok(())
    }

    /// Whether the loaded module exports `dsp`.
    pub fn has_dsp(&self) -> bool {
        self.dsp_caller.is_some()
    }

    /// Execute the `dsp` export.
    ///
    /// Callers must ensure `load_module` was called successfully first.
    /// Uses the specialized [`DspCaller`] to avoid `Val`/`Vec` overhead.
    #[inline]
    pub fn execute_dsp(&mut self, inputs: &[Word]) -> Result<Vec<Word>, String> {
        let mut output = Vec::new();
        self.execute_dsp_into(inputs, &mut output)?;
        Ok(output)
    }

    /// Hot-path DSP execution: writes results into a caller-supplied buffer.
    ///
    /// Callers must ensure `load_module` was called successfully before calling this.
    /// Uses `unwrap_unchecked` on `current_module` and `dsp_caller` to eliminate
    /// branch overhead in the audio callback; panics in debug if module is missing.
    #[inline]
    pub fn execute_dsp_into(
        &mut self,
        inputs: &[Word],
        output: &mut Vec<Word>,
    ) -> Result<(), String> {
        debug_assert!(
            self.current_module.is_some(),
            "execute_dsp_into called before load_module"
        );
        debug_assert!(
            self.dsp_caller.is_some(),
            "execute_dsp_into: no dsp export in module"
        );
        // SAFETY: debug_asserts above verify; in release, guaranteed by module lifecycle.
        let module = unsafe { self.current_module.as_mut().unwrap_unchecked() };
        let caller = unsafe { self.dsp_caller.as_ref().unwrap_unchecked() };
        caller.call_into(module, inputs, output)
    }

    /// Execute a named function
    pub fn execute_function(&mut self, name: &str, args: &[Word]) -> Result<Vec<Word>, String> {
        let module = self
            .current_module
            .as_mut()
            .ok_or("No WASM module loaded")?;

        module.call_function(name, args)
    }

    /// Get mutable access to the current module (if loaded).
    pub fn current_module_mut(&mut self) -> Option<&mut super::WasmModule> {
        self.current_module.as_mut()
    }

    /// Read an f64 value from the WASM module's linear memory at the given byte offset.
    pub fn read_memory_f64(&mut self, offset: usize) -> Result<f64, String> {
        self.current_module
            .as_mut()
            .ok_or_else(|| "No WASM module loaded".to_string())
            .and_then(|m| m.read_memory_f64(offset))
    }

    /// Read the global state data from the current module's `RuntimeState`.
    ///
    /// Returns `None` if no module is loaded.
    pub fn get_global_state_data(&mut self) -> Option<&[u64]> {
        self.current_module
            .as_mut()
            .and_then(|m| m.get_runtime_state_mut())
            .map(|s| s.global_state.data.as_slice())
    }

    /// Overwrite the global state data in the current module's `RuntimeState`.
    ///
    /// Also resets the state position cursor to zero so the next `dsp` call
    /// starts reading from the beginning of the new buffer.
    pub fn set_global_state_data(&mut self, data: &[u64]) {
        if let Some(state) = self
            .current_module
            .as_mut()
            .and_then(|m| m.get_runtime_state_mut())
        {
            state.global_state.data = data.to_vec();
            state.global_state.pos = 0;
        }
    }
}

impl Default for WasmEngine {
    fn default() -> Self {
        Self::new(&[], None).expect("Failed to create WASM engine")
    }
}

/// [`DspRuntime`] implementation backed by a compiled WASM module.
///
/// This wraps a [`WasmEngine`] and exposes the same per-sample DSP interface
/// that the native VM runtime provides, so that audio drivers (cpal, CSV, etc.)
/// can work with either backend transparently.
pub struct WasmDspRuntime {
    engine: WasmEngine,
    io_channels: Option<IoChannelInfo>,
    /// Cached output buffer filled after each `run_dsp` call.
    output_cache: Vec<f64>,
    /// Input buffer passed to the DSP function on the next tick.
    input_cache: Vec<f64>,
    sample_rate: f64,
    /// State tree skeleton of the currently loaded DSP function.
    /// Used to perform state-preserving hot-swap via `state_tree::update_state_storage`.
    current_dsp_skeleton: Option<StateTreeSkeleton<StateType>>,
    /// Per-sample plugin workers for the WASM backend.
    /// Mirrors `VmDspRuntime::sys_plugin_workers` but uses the WASM-specific
    /// [`WasmSystemPluginAudioWorker`](super::WasmSystemPluginAudioWorker) trait.
    sys_plugin_workers: Vec<Box<dyn super::WasmSystemPluginAudioWorker>>,
    /// Sender used to transfer replaced engines to a non-RT thread.
    ///
    /// This keeps potentially expensive engine destruction (`drop`) out of the
    /// real-time callback during hot-swap.
    retired_engine_sender: Option<mpsc::Sender<WasmEngine>>,
    /// Reusable buffer for DSP function arguments (avoids per-sample allocation).
    dsp_args_buf: Vec<Word>,
    /// Reusable buffer for DSP function return values (avoids per-sample allocation).
    dsp_result_buf: Vec<Word>,
    /// Time of the sample that was processed last.
    clock: Arc<AtomicU64>,
}

impl WasmDspRuntime {
    /// Create a new WASM DSP runtime from a loaded engine and I/O info.
    ///
    /// `engine` must already have a WASM module loaded via
    /// [`WasmEngine::load_module`].
    pub fn new(
        engine: WasmEngine,
        io_channels: Option<IoChannelInfo>,
        dsp_skeleton: Option<StateTreeSkeleton<StateType>>,
    ) -> Self {
        let ochannels = io_channels.map_or(0, |io| io.output as usize);
        let ichannels = io_channels.map_or(0, |io| io.input as usize);
        Self {
            engine,
            io_channels,
            output_cache: Self::channel_buffer(ochannels),
            input_cache: Self::channel_buffer(ichannels),
            sample_rate: 48000.0,
            current_dsp_skeleton: dsp_skeleton,
            sys_plugin_workers: Vec::new(),
            retired_engine_sender: None,
            dsp_args_buf: Vec::new(),
            dsp_result_buf: Vec::new(),
            clock: Arc::default(),
        }
    }

    /// Buffer for one sample of all channels. It has room for a hot swap to more channels,
    /// so that the audio thread does not allocate.
    fn channel_buffer(channels: usize) -> Vec<f64> {
        const RESERVED_CHANNELS: usize = 64;
        let mut buffer = Vec::with_capacity(channels.max(RESERVED_CHANNELS));
        buffer.resize(channels, 0.0);
        buffer
    }

    /// Time in samples of the running program, which can be read from any thread.
    pub fn clock(&self) -> Arc<AtomicU64> {
        Arc::clone(&self.clock)
    }

    /// Set the sample rate used by the runtime.
    pub fn set_sample_rate(&mut self, sr: f64) {
        self.sample_rate = sr;
        if let Some(module) = self.engine.current_module_mut()
            && let Some(state) = module.get_runtime_state_mut()
        {
            state.sample_rate = sr;
        }
    }

    /// Attach per-sample audio workers for the WASM backend.
    ///
    /// Each worker's [`on_sample`](super::WasmSystemPluginAudioWorker::on_sample)
    /// is called before `dsp()` on every sample, mirroring how
    /// `VmDspRuntime` calls `SystemPluginAudioWorker::on_sample`.
    pub fn set_wasm_audioworkers(
        &mut self,
        workers: Vec<Box<dyn super::WasmSystemPluginAudioWorker>>,
    ) {
        self.sys_plugin_workers = workers;
    }

    /// Get a mutable reference to the underlying [`WasmEngine`].
    ///
    /// This is used by the host (e.g. the CLI) to call WASM-side
    /// lifecycle hooks (`on_init_wasm`, `after_main_wasm`) on plugins
    /// before and after `run_main()`.
    pub fn engine_mut(&mut self) -> &mut WasmEngine {
        &mut self.engine
    }

    /// Consume runtime and return the underlying engine.
    pub fn into_engine(self) -> WasmEngine {
        self.engine
    }

    /// Set sender used to defer old engine drops to non-RT thread.
    pub fn set_engine_retire_sender(&mut self, sender: mpsc::Sender<WasmEngine>) {
        self.retired_engine_sender = Some(sender);
    }

    /// Run the `mimium_main` (or global init) function if exported.
    pub fn run_main(&mut self) -> Result<(), String> {
        // Try "main" first (global initializer), then fall back to "mimium_main"
        match self.engine.execute_function("main", &[]) {
            Ok(_) => Ok(()),
            Err(e) if e.contains("not found") => {
                // Try old name for compatibility
                match self.engine.execute_function("mimium_main", &[]) {
                    Ok(_) => Ok(()),
                    Err(e) if e.contains("not found") => Ok(()), // no main  Ethat's fine
                    Err(e) => Err(e),
                }
            }
            Err(e) => Err(e),
        }
    }
}

impl DspRuntime for WasmDspRuntime {
    fn run_dsp(&mut self, time: Time) -> ReturnCode {
        self.clock.store(time.0, Ordering::Relaxed);
        if !self.engine.has_dsp() {
            return 0;
        }
        // Single module access: update current_time and read alloc_ptr together.
        let saved_alloc_ptr = if let Some(module) = self.engine.current_module_mut() {
            module.set_current_time(time.0);
            module.get_alloc_ptr().ok()
        } else {
            None
        };

        // Run plugin audio workers (e.g. scheduler drains due tasks here).
        for worker in &mut self.sys_plugin_workers {
            worker.on_sample(time, &mut self.engine);
        }

        // Convert input samples to Words (bit-cast f64 → u64).
        // Reuse a pre-allocated buffer to avoid per-sample allocation.
        self.dsp_args_buf.clear();
        self.dsp_args_buf
            .extend(self.input_cache.iter().map(|v| v.to_bits()));

        let out_channels = self.io_channels.map_or(1, |io| io.output as usize);

        // Take the result buffer out of self so we can borrow both `self.engine` and
        // the buffer simultaneously (they are different fields, but the borrow checker
        // cannot prove that through a field reference). Vec::new() is allocation-free;
        // the buffer's heap capacity is preserved when put back below.
        let mut result_buf = std::mem::take(&mut self.dsp_result_buf);

        // Use the specialized DSP caller (always unchecked; guaranteed by load_module).
        let result = match self
            .engine
            .execute_dsp_into(&self.dsp_args_buf, &mut result_buf)
        {
            Ok(()) => {
                self.output_cache.clear();
                if out_channels > 1 {
                    // Multi-channel (stereo, etc.): dsp() returns an i64 pointer
                    // to a tuple in linear memory. Dereference each element.
                    if let Some(&ptr_word) = result_buf.first() {
                        let ptr = ptr_word as usize;
                        for ch in 0..out_channels {
                            let val = self.engine.read_memory_f64(ptr + ch * 8).unwrap_or(0.0);
                            self.output_cache.push(val);
                        }
                    }
                } else {
                    // Mono: dsp() returns a single f64 directly.
                    self.output_cache
                        .extend(result_buf.iter().map(|&w| f64::from_bits(w)));
                }
                0 // success
            }
            Err(e) => {
                log::error!("WASM DSP execution error: {e}");
                -1
            }
        };

        // Restore the result buffer (retains its heap allocation for the next sample).
        self.dsp_result_buf = result_buf;

        if let Some(saved_ptr) = saved_alloc_ptr
            && let Some(module) = self.engine.current_module_mut()
            && let Err(err) = module.set_alloc_ptr(saved_ptr)
        {
            log::warn!("failed to restore __alloc_ptr after dsp tick: {err}");
        }

        result
    }

    fn get_output(&self, n_channels: usize) -> &[f64] {
        &self.output_cache[..n_channels.min(self.output_cache.len())]
    }

    fn set_input(&mut self, input: &[f64]) {
        let copy_len = input.len().min(self.input_cache.len());
        self.input_cache[..copy_len].copy_from_slice(&input[..copy_len]);
    }

    fn io_channels(&self) -> Option<IoChannelInfo> {
        self.io_channels
    }

    fn set_sample_rate(&mut self, sample_rate: f64) {
        WasmDspRuntime::set_sample_rate(self, sample_rate);
    }

    /// Real-time hot-swap commit stage.
    ///
    /// Assumes non-RT `prepare_hot_swap` already computed:
    /// - prepared engine with loaded module,
    /// - prewarmed global state after `main`,
    /// - state patch plan.
    ///
    /// This stage swaps in the prepared engine, applies state migration,
    /// and forwards the old engine to a non-RT thread for deferred drop.
    fn try_hot_swap(&mut self, new_program: ProgramPayload) -> bool {
        let ProgramPayload::WasmModule {
            bytes: _,
            prepared_engine,
            dsp_state_skeleton,
            state_patch_plan,
            prewarmed_global_state,
        } = new_program
        else {
            return false;
        };
        if !prepared_engine.has_dsp() {
            // Keep the current program, and drop the new one on a non-RT thread.
            if let Some(sender) = &self.retired_engine_sender {
                let _ = sender.send(*prepared_engine);
            }
            return false;
        }
        // This runs on the audio thread. State can be hundreds of MB (every delay
        // owns its whole buffer), so buffers are moved rather than cloned, at most one
        // copy of the matched state is made, and the buffers that are no longer needed
        // go back to the old engine, which is dropped on a non-RT thread.
        let mut old_engine = std::mem::replace(&mut self.engine, *prepared_engine);
        self.set_sample_rate(self.sample_rate);
        if let Some(io_channels) = self.engine.io_channels {
            self.io_channels = Some(io_channels);
            self.input_cache.resize(io_channels.input as usize, 0.0);
        }
        if let Some(workers) = self.engine.audioworkers.take() {
            // The old workers refer to closures of the old engine, and are dropped with it.
            old_engine.audioworkers =
                Some(std::mem::replace(&mut self.sys_plugin_workers, workers));
        }

        let old_data = old_engine
            .current_module_mut()
            .map(|m| m.take_global_state_data())
            .unwrap_or_default();

        let (next, unused) = match (&self.current_dsp_skeleton, &dsp_state_skeleton) {
            (Some(old_skel), Some(new_skel)) => {
                let feed_patches: std::borrow::Cow<[state_tree::patch::CopyFromPatch]> =
                    if old_skel == new_skel && state_patch_plan.feed_patches.is_empty() {
                        // Caller gave no feed plan for an unchanged layout (rare): build it here.
                        state_tree::StateStoragePatchPlan::identity(new_skel)
                            .feed_patches
                            .into()
                    } else {
                        state_patch_plan.feed_patches.as_slice().into()
                    };
                if let (Some(new_m), Some(old_m)) =
                    (self.engine.current_module_mut(), old_engine.current_module_mut())
                {
                    new_m.copy_feed_state_from(old_m, &feed_patches);
                }
                if old_skel == new_skel {
                    log::info!("No state structure change detected, reusing state buffers");
                    (old_data, prewarmed_global_state)
                } else {
                    let mut next = prewarmed_global_state;
                    if next.len() < state_patch_plan.total_size {
                        // Normally done off-RT by the caller; allocation here is a fallback.
                        next.resize(state_patch_plan.total_size, 0);
                    }
                    state_tree::patch::apply_patches(
                        next.as_mut_slice(),
                        &old_data,
                        state_patch_plan.patches.as_slice(),
                    );
                    (next, old_data)
                }
            }
            // No skeletons available; best-effort: keep the old data as is.
            _ => (old_data, prewarmed_global_state),
        };

        if let Some(m) = self.engine.current_module_mut() {
            m.put_global_state_data(next);
        }
        if let Some(m) = old_engine.current_module_mut() {
            m.put_global_state_data(unused);
        }
        if let Some(sender) = &self.retired_engine_sender {
            if let Err(err) = sender.send(old_engine) {
                log::warn!("Failed to defer old WASM engine drop to non-RT thread");
                std::mem::forget(err.0);
            }
        }

        // Update stored skeleton for subsequent hot-swaps.
        self.current_dsp_skeleton = dsp_state_skeleton;
        true
    }

    fn as_any(&self) -> &dyn std::any::Any {
        self
    }
    fn as_any_mut(&mut self) -> &mut dyn std::any::Any {
        self
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_wasm_engine_is_send() {
        fn assert_send<T: Send>() {}
        assert_send::<WasmEngine>();
    }

    #[test]
    fn test_wasm_engine_create() {
        let engine = WasmEngine::new(&[], None);
        assert!(engine.is_ok(), "Should create WASM engine");
    }

    #[test]
    fn test_wasm_engine_load_and_call() {
        let mut engine = WasmEngine::new(&[], None).unwrap();

        // Simple WASM module with an add function
        let wasm_bytes = wat::parse_str(
            r#"
            (module
                (memory (export "memory") 1)
                (func (export "add") (param i64 i64) (result i64)
                    local.get 0
                    local.get 1
                    i64.add
                )
            )
            "#,
        )
        .expect("Failed to parse WAT");

        engine.load_module(&wasm_bytes).expect("Should load module");

        let result = engine.execute_function("add", &[10, 20]);
        assert!(result.is_ok(), "Should execute add function");
        assert_eq!(result.unwrap(), vec![30], "Should compute 10 + 20 = 30");
    }

    #[test]
    fn test_closure_closed_wasm() {
        use crate::compiler::wasmgen::WasmGenerator;
        use crate::{Config, ExecContext};
        use std::sync::Arc;

        let src = r#"
fn test(x:float){
    let y = 5.0
    let f = | | {
        let z = 3.0
        let ff = | |{
            let a = x
            let b = y
            let c = z
            a-b*c
            }
         ff()
        }
    f
}
fn dsp(){
    let f2 = test(9.0)
    f2()
}"#;
        let mut ctx = ExecContext::new([].into_iter(), None, Config::default());
        ctx.prepare_compiler();
        let ext_fns = ctx.get_extfun_types();
        let mir = ctx
            .get_compiler()
            .unwrap()
            .emit_mir(src)
            .expect("MIR failed");
        let mut generator = WasmGenerator::new(Arc::new(mir), &ext_fns);
        let wasm_bytes = generator.generate().expect("WASM gen failed");

        let mut engine = WasmEngine::new(&ext_fns, None).expect("engine failed");
        engine.load_module(&wasm_bytes).expect("load failed");
        let _ = engine.execute_function("main", &[]);
        let result = engine.execute_dsp(&[]);
        eprintln!("closure_closed result: {:?}", result);
        let val = result
            .as_ref()
            .ok()
            .and_then(|v| v.first())
            .copied()
            .map(f64::from_bits);
        eprintln!("closure_closed value: {:?}", val);
        assert!(
            result.is_ok(),
            "closure_closed dsp failed: {:?}",
            result.err()
        );
        assert_eq!(val, Some(-6.0), "expected -6.0, got {:?}", val);
    }

    #[test]
    fn test_fb_mem_wasm() {
        use crate::compiler::wasmgen::WasmGenerator;
        use crate::{Config, ExecContext};
        use std::sync::Arc;

        let src = r#"
fn counter(){
    1.0+self
}
fn mem_by_hand(x){
    let (y,ys) = self
    (x,y)
}
fn dsp(){
    mem_by_hand(counter())
}"#;
        let mut ctx = ExecContext::new([].into_iter(), None, Config::default());
        ctx.prepare_compiler();
        let ext_fns = ctx.get_extfun_types();
        let mir = ctx.get_compiler().unwrap().emit_mir(src).expect("MIR failed");
        let mut generator = WasmGenerator::new(Arc::new(mir), &ext_fns);
        let wasm_bytes = generator.generate().expect("WASM gen failed");

        use super::super::WasmRuntime;
        let mut runtime = WasmRuntime::new(&ext_fns, None).expect("runtime failed");
        let mut module = runtime.load_module(&wasm_bytes).expect("load failed");
        let _ = module.call_function("main", &[]);

        // Expected: [(1.0, 0.0), (2.0, 1.0), (3.0, 2.0), ...]
        // stereo: dsp() returns pointer to (f64, f64) tuple
        let expected = vec![(1.0f64, 0.0f64), (2.0, 1.0), (3.0, 2.0)];
        for (i, (exp_l, exp_r)) in expected.iter().enumerate() {
            let result = module.call_function("dsp", &[]).expect("dsp failed");
            let ptr = result[0] as usize;
            let l = module.read_memory_f64(ptr).expect("read l");
            let r = module.read_memory_f64(ptr + 8).expect("read r");
            eprintln!("sample {i}: ({l}, {r})  expected ({exp_l}, {exp_r})");
            assert!((l - exp_l).abs() < 1e-10, "sample {i} left: got {l}, expected {exp_l}");
            assert!((r - exp_r).abs() < 1e-10, "sample {i} right: got {r}, expected {exp_r}");
        }
    }
}
