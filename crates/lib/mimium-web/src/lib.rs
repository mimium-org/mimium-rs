#![cfg(target_arch = "wasm32")]

use std::path::PathBuf;
use std::sync::mpsc;

use mimium_audiodriver::backends::local_buffer::LocalBufferDriver;
use mimium_audiodriver::driver::{Driver, RuntimeData};
use mimium_lang::ExecContext;
use mimium_lang::log;
use mimium_lang::runtime::{ProgramPayload, vm};
use mimium_lang::utils::error::{dump_to_string, report};
use mimium_lang::utils::fileloader;
use wasm_bindgen::prelude::*;
#[wasm_bindgen]
#[derive(Default)]
pub struct Config {
    pub sample_rate: f64,
    pub input_channels: u32,
    pub output_channels: u32,
    pub buffer_size: u32,
}
#[wasm_bindgen]
impl Config {
    #[wasm_bindgen]
    pub fn new() -> Self {
        Self::default()
    }
}

type Output<'a> = &'a mut [f32];
type Input<'a> = &'a [f32];

type Processer = Box<dyn FnMut(Input, Output) -> u64>;

#[wasm_bindgen]
#[derive(Default)]
pub struct Context {
    processor: Option<Processer>,
    swap_channel: Option<mpsc::Sender<vm::Program>>,
    config: Config,
    module_base_url: Option<String>,
}

fn get_default_context() -> ExecContext {
    let mut ctx = ExecContext::new([].into_iter(), None, Default::default());
    ctx.add_system_plugin(mimium_scheduler::get_default_scheduler_plugin());
    log::warn!("Midi plugin is disabled on mimium-web.");
    ctx
}

#[wasm_bindgen]
impl Context {
    #[wasm_bindgen(constructor)]
    pub fn new(config: Config) -> Self {
        std::panic::set_hook(Box::new(console_error_panic_hook::hook));
        Context {
            config,
            ..Default::default()
        }
    }
    fn compile_inner(&mut self, src: String) -> Result<(), JsValue> {
        let (sender, receiver) = mpsc::channel();
        let mut ctx = get_default_context();
        let effective_sample_rate = if self.config.sample_rate > 0.0 {
            self.config.sample_rate as u32
        } else {
            48_000
        };
        let mut driver = LocalBufferDriver::new(self.config.buffer_size as usize);
        driver.set_sample_rate(mimium_audiodriver::driver::SampleRate::from(
            effective_sample_rate,
        ));
        ctx.add_plugin(driver.get_as_plugin());

        let prepare_result = ctx.prepare_machine(src.as_str());
        if let Err(e) = prepare_result {
            report(&src, PathBuf::from("/"), &e);
            let message = dump_to_string(&e);
            let message = if message.is_empty() {
                "Compilation failed".to_string()
            } else {
                message
            };
            return Err(JsValue::from_str(&message));
        }

        ctx.run_main();
        let runtimedata = {
            let ctxmut: &mut ExecContext = &mut ctx;
            RuntimeData::try_from(ctxmut).map_err(|e| JsValue::from_str(&e.to_string()))?
        };
        let iochannels = driver.init(
            runtimedata,
            Some(mimium_audiodriver::driver::SampleRate::from(
                effective_sample_rate,
            )),
        );
        let (ichannels, ochannels) = iochannels.map_or((0, 0), |io| (io.input, io.output));
        self.config.input_channels = ichannels;
        self.config.output_channels = ochannels;
        self.processor = Some(Box::new(move |_input, output: Output| -> u64 {
            // Hot-swap with state migration (see `vm::Machine::new_resume`).
            if let Ok(prog) = receiver.try_recv()
                && let Some(vmdata) = driver.vmdata.as_mut()
            {
                vmdata.resume_with_program(ProgramPayload::VmProgram(prog));
            }
            driver.play();
            // The output channel count may change after a hot-swap, so the host buffer
            // can temporarily differ in length from the generated samples.
            let generated = driver.get_generated_samples();
            output
                .iter_mut()
                .zip(
                    generated
                        .iter()
                        .map(|f| *f as f32)
                        .chain(std::iter::repeat(0.0)),
                )
                .for_each(|(dst, src)| *dst = src);
            0
        }));
        self.swap_channel = Some(sender);
        Ok(())
    }

    fn emit_rust_inner(&self, src: String) -> Result<String, JsValue> {
        let mut ctx = get_default_context();
        ctx.prepare_compiler();
        let compiler = ctx
            .get_compiler()
            .ok_or_else(|| JsValue::from_str("Failed to initialize compiler context"))?;
        compiler
            .emit_rust(src.as_str())
            .map(|output| output.source)
            .map_err(|e| {
                report(&src, PathBuf::from("/"), &e);
                let message = dump_to_string(&e);
                let message = if message.is_empty() {
                    "Rust transpilation failed".to_string()
                } else {
                    message
                };
                JsValue::from_str(&message)
            })
    }

    #[wasm_bindgen]
    pub async fn compile(&mut self, src: String) -> Result<(), JsValue> {
        if fileloader::has_network_api() {
            self.init_github_lib_cache().await?;
            fileloader::preload_user_module_cache(src.as_str(), self.module_base_url.as_deref())
                .await
                .map_err(|e| JsValue::from_str(&e))?;
        }
        self.compile_inner(src)
    }

    #[wasm_bindgen]
    pub fn compile_direct(&mut self, src: String) -> Result<(), JsValue> {
        self.compile_inner(src)
    }

    #[wasm_bindgen]
    pub async fn emit_rust(&self, src: String) -> Result<String, JsValue> {
        if fileloader::has_network_api() {
            self.init_github_lib_cache().await?;
            fileloader::preload_user_module_cache(src.as_str(), self.module_base_url.as_deref())
                .await
                .map_err(|e| JsValue::from_str(&e))?;
        }
        self.emit_rust_inner(src)
    }

    #[wasm_bindgen]
    pub fn emit_rust_direct(&self, src: String) -> Result<String, JsValue> {
        self.emit_rust_inner(src)
    }

    #[wasm_bindgen]
    pub fn set_module_base_url(&mut self, base_url: String) -> Result<(), JsValue> {
        let normalized = if base_url.trim().is_empty() {
            None
        } else {
            Some(base_url)
        };
        fileloader::set_module_base_url(normalized.as_deref())
            .map_err(|e| JsValue::from_str(&e))?;
        self.module_base_url = normalized;
        Ok(())
    }

    #[wasm_bindgen]
    pub async fn init_github_lib_cache(&self) -> Result<(), JsValue> {
        mimium_lang::utils::fileloader::preload_github_stdlib_cache()
            .await
            .map_err(|e| JsValue::from_str(&e))
    }

    #[wasm_bindgen]
    pub async fn init_lib_cache_with_base_url(&self, base_url: String) -> Result<(), JsValue> {
        mimium_lang::utils::fileloader::preload_stdlib_cache_with_base_url(base_url.as_str())
            .await
            .map_err(|e| JsValue::from_str(&e))
    }

    #[wasm_bindgen]
    pub fn put_virtual_file_cache(&self, path: String, content: String) -> Result<(), JsValue> {
        fileloader::put_virtual_file_cache(path.as_str(), content.as_str())
            .map_err(|e| JsValue::from_str(&e))
    }

    #[wasm_bindgen]
    pub fn clear_virtual_file_cache(&self) -> Result<(), JsValue> {
        fileloader::clear_virtual_file_cache().map_err(|e| JsValue::from_str(&e))
    }

    #[wasm_bindgen]
    pub fn export_virtual_file_cache_json(&self) -> Result<String, JsValue> {
        fileloader::export_virtual_file_cache_json().map_err(|e| JsValue::from_str(&e))
    }

    #[wasm_bindgen]
    pub fn import_virtual_file_cache_json(&self, payload: String) -> Result<(), JsValue> {
        fileloader::import_virtual_file_cache_json(payload.as_str())
            .map_err(|e| JsValue::from_str(&e))
    }

    /// Compile the source without touching the running program.
    fn compile_to_program(&self, src: &str) -> Result<vm::Program, JsValue> {
        let mut ctx = get_default_context();
        // Only declares the driver functions. They are linked to the running driver on swap.
        ctx.add_plugin(LocalBufferDriver::new(0).get_as_plugin());
        ctx.prepare_compiler();
        let prog = ctx
            .get_compiler()
            .ok_or_else(|| JsValue::from_str("Failed to initialize compiler context"))?
            .emit_bytecode(src)
            .map_err(|e| {
                report(src, PathBuf::from("/"), &e);
                let message = dump_to_string(&e);
                JsValue::from_str(if message.is_empty() {
                    "Compilation failed"
                } else {
                    &message
                })
            })?;
        if prog.dsp_index.is_none() {
            return Err(JsValue::from_str("dsp function not found"));
        }
        Ok(prog)
    }

    fn send_program(&mut self, prog: vm::Program) -> Result<(), JsValue> {
        let iochannels = prog.iochannels;
        self.swap_channel
            .as_ref()
            .ok_or_else(|| {
                JsValue::from_str("Compiler context is not initialized. Call compile() first.")
            })?
            .send(prog)
            .map_err(|e| {
                JsValue::from_str(&format!("Failed to send program to audio thread: {e}"))
            })?;
        self.config.input_channels = iochannels.map_or(0, |io| io.input);
        self.config.output_channels = iochannels.map_or(0, |io| io.output);
        Ok(())
    }

    fn recompile_inner(&mut self, src: String) -> Result<(), JsValue> {
        let prog = self.compile_to_program(&src)?;
        self.send_program(prog)
    }

    /// Compile the source into bytes for [`Context::swap_program`].
    ///
    /// Call this outside of the audio thread. It does not access the network, so
    /// dependencies must be in the virtual file cache.
    #[wasm_bindgen]
    pub fn compile_program(&self, src: String) -> Result<Vec<u8>, JsValue> {
        self.compile_to_program(&src)?
            .to_bytes()
            .map_err(|e| JsValue::from_str(&e))
    }

    /// Replace the running program with one made by [`Context::compile_program`],
    /// possibly in another WebAssembly instance, while keeping internal states.
    #[wasm_bindgen]
    pub fn swap_program(&mut self, program: &[u8]) -> Result<(), JsValue> {
        let prog = vm::Program::from_bytes(program).map_err(|e| JsValue::from_str(&e))?;
        self.send_program(prog)
    }

    #[wasm_bindgen]
    pub async fn recompile(&mut self, src: String) -> Result<(), JsValue> {
        if fileloader::has_network_api() {
            self.init_github_lib_cache().await?;
            fileloader::preload_user_module_cache(src.as_str(), self.module_base_url.as_deref())
                .await
                .map_err(|e| JsValue::from_str(&e))?;
        }
        self.recompile_inner(src)
    }

    #[wasm_bindgen]
    pub fn recompile_direct(&mut self, src: String) -> Result<(), JsValue> {
        self.recompile_inner(src)
    }
    #[wasm_bindgen]
    pub fn get_input_channels(&self) -> u32 {
        self.config.input_channels
    }
    #[wasm_bindgen]
    pub fn get_output_channels(&self) -> u32 {
        self.config.output_channels.max(1)
    }
    /// .
    ///
    /// # Safety
    /// Array size of input and output must be equal to `input_channels * buffer_size` and `output_channels * buffer_size` respectively.
    /// .
    #[wasm_bindgen]
    pub fn process(&mut self, input: &[f32], output: &mut [f32]) -> u64 {
        unsafe { self.processor.as_mut().unwrap_unchecked()(input, output) }
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use wasm_bindgen_test::*;

    wasm_bindgen_test_configure!(run_in_browser);

    #[wasm_bindgen_test(async)]
    async fn test_iochannels() {
        let mut ctx = Context::new(Config::default());
        ctx.compile(
            r#"fn dsp(input:float){
        (0,input)
        }"#
            .to_string(),
        )
        .await
        .expect("compile should succeed");
        assert_eq!(1, ctx.get_input_channels());
        assert_eq!(2, ctx.get_output_channels());
    }

    #[wasm_bindgen_test(async)]
    async fn test_compile_error_returns_err() {
        let mut ctx = Context::new(Config::default());
        let result = ctx
            .compile("fn dsp(input:float){(0,input)".to_string())
            .await;
        assert!(
            result.is_err(),
            "compile should return Err on invalid source"
        );
    }

    #[wasm_bindgen_test]
    fn test_compile_inner_with_virtual_external_module() {
        let config = Config {
            sample_rate: 48_000.0,
            input_channels: 0,
            output_channels: 0,
            buffer_size: 1,
        };
        let mut ctx = Context::new(config);
        ctx.clear_virtual_file_cache()
            .expect("clear cache should succeed");
        ctx.put_virtual_file_cache(
            "module_external_math.mmm".to_string(),
            "pub fn sum(a,b){a+b}".to_string(),
        )
        .expect("put cache should succeed");

        ctx.compile_inner(
            r#"
mod module_external_math
use module_external_math::sum
fn dsp(){
    sum(5.0,7.0)
}
"#
            .to_string(),
        )
        .expect("compile should succeed with cached external module");

        let mut output = vec![0.0f32; 1];
        let input = vec![];
        ctx.process(input.as_slice(), output.as_mut_slice());
        assert_eq!(output[0], 12.0);
    }

    #[wasm_bindgen_test]
    fn test_recompile_preserves_state() {
        let config = Config {
            sample_rate: 48_000.0,
            input_channels: 0,
            output_channels: 0,
            buffer_size: 1,
        };
        let mut ctx = Context::new(config);
        ctx.compile_inner("fn dsp(){ self + 1.0 }".to_string())
            .expect("compile should succeed");
        let input = vec![];
        let mut output = vec![0.0f32; 1];
        (0..3).for_each(|_| {
            ctx.process(input.as_slice(), output.as_mut_slice());
        });
        assert_eq!(output[0], 3.0);

        ctx.recompile_inner("fn dsp(){ self + 10.0 }".to_string())
            .expect("recompile should succeed");
        ctx.process(input.as_slice(), output.as_mut_slice());
        assert_eq!(output[0], 13.0, "state should be carried over by hot-swap");
    }

    #[wasm_bindgen_test]
    fn test_swap_precompiled_program() {
        let config = || Config {
            sample_rate: 48_000.0,
            input_channels: 0,
            output_channels: 0,
            buffer_size: 1,
        };
        let mut ctx = Context::new(config());
        ctx.compile_inner("fn dsp(){ self + 1.0 }".to_string())
            .expect("compile should succeed");
        let mut output = vec![0.0f32; 1];
        ctx.process(&[], output.as_mut_slice());

        let compiler = Context::new(config());
        let program = compiler
            .compile_program("fn dsp(){ self + 10.0 }".to_string())
            .expect("compile should succeed");
        ctx.swap_program(&program).expect("swap should succeed");
        ctx.process(&[], output.as_mut_slice());
        assert_eq!(output[0], 11.0);
        assert!(compiler.compile_program("let x = 1.0".to_string()).is_err());
    }

    #[wasm_bindgen_test]
    fn test_recompile_with_channel_change() {
        let config = Config {
            sample_rate: 48_000.0,
            input_channels: 0,
            output_channels: 0,
            buffer_size: 2,
        };
        let mut ctx = Context::new(config);
        ctx.compile_inner("fn dsp(){ 1.0 }".to_string())
            .expect("compile should succeed");
        ctx.recompile_inner("fn dsp(){ (2.0, 3.0) }".to_string())
            .expect("recompile should succeed");
        assert_eq!(ctx.get_output_channels(), 2);
        let input = vec![];
        let mut output = vec![0.0f32; 4];
        ctx.process(input.as_slice(), output.as_mut_slice());
        assert_eq!(output, vec![2.0, 3.0, 2.0, 3.0]);
    }
}
