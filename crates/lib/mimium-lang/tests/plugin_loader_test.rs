//! Integration tests for dynamic plugin loading.

#![cfg(not(target_arch = "wasm32"))]

use std::env::consts::DLL_EXTENSION;
use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::sync::LazyLock;

use mimium_lang::interner::ToSymbol;
use mimium_lang::plugin::loader::{PluginLoader, skipped_by_default};

/// Build a plugin as a shared library, and return its path without extension.
///
/// A plugin is built separately, because `cargo test` neither enables the
/// feature that exports the plugin functions nor tells where the library is.
///
/// If the environment variable `MIMIUM_TEST_PLUGIN_TOOLCHAIN` is set, the plugin is built
/// with this toolchain of rustup, to test that the plugin ABI does not depend on it.
fn build_plugin(package: &str, library: &str) -> PathBuf {
    let mut command = match std::env::var("MIMIUM_TEST_PLUGIN_TOOLCHAIN") {
        Ok(toolchain) => {
            let mut command = Command::new("rustup");
            command
                .args(["run", &toolchain, "cargo"])
                .env_remove("RUSTC")
                .env(
                    "CARGO_TARGET_DIR",
                    format!("{}/plugins-{toolchain}", env!("CARGO_TARGET_TMPDIR")),
                );
            command
        }
        Err(_) => Command::new(env!("CARGO")),
    };
    let output = command
        .args([
            "build",
            "--package",
            package,
            "--lib",
            "--features=dynamic-plugin-abi",
            "--message-format=json-render-diagnostics",
        ])
        .current_dir(env!("CARGO_MANIFEST_DIR"))
        .stderr(Stdio::inherit())
        .output()
        .expect("Failed to run cargo");
    assert!(output.status.success(), "Failed to build the plugin");

    String::from_utf8(output.stdout)
        .expect("cargo printed invalid UTF-8")
        .lines()
        .filter_map(|line| serde_json::from_str::<serde_json::Value>(line).ok())
        .filter(|message| message["target"]["name"] == library)
        .filter_map(|message| message["filenames"].as_array().cloned())
        .flatten()
        .filter_map(|file| file.as_str().map(PathBuf::from))
        .find(|file| file.extension() == Some(DLL_EXTENSION.as_ref()))
        .expect("cargo did not report the shared library")
        .with_extension("")
}

fn sampler_plugin_path() -> PathBuf {
    static PATH: LazyLock<PathBuf> =
        LazyLock::new(|| build_plugin("mimium-symphonia", "mimium_symphonia"));
    PATH.clone()
}

/// The plugin in `tests/plugin_fixture`.
fn fixture_path() -> PathBuf {
    static PATH: LazyLock<PathBuf> =
        LazyLock::new(|| build_plugin("mimium-plugin-fixture", "plugin_fixture"));
    PATH.clone()
}

/// A path for a directory of plugins that no other process uses, because the tests of the VM and
/// the WASM backend run at the same time. Nothing exists at the path.
fn unused_plugin_dir(name: &str) -> PathBuf {
    let dir =
        PathBuf::from(env!("CARGO_TARGET_TMPDIR")).join(format!("{name}_{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    dir
}

fn context_with_fixture() -> mimium_lang::ExecContext {
    let mut ctx = mimium_lang::ExecContext::new(std::iter::empty(), None, Default::default());
    ctx.load_dynamic_plugin(fixture_path())
        .expect("Failed to load plugin");
    ctx
}

/// Uses a string argument, a result of two words, and the hook after `main`.
/// The label has a multi-byte character.
const FIXTURE_SRC: &str = r#"
fixture_set_label("ラベル1")
fn dsp(){
    let r = fixture_sum_and_difference(5.0, 3.0)
    let other = fixture_sum_and_difference(1.0, 1.0)
    let hook = fixture_had_label_after_main("ラベル1") - fixture_had_label_after_main("other")
    r.sum * 100.0 + r.difference * 10.0 + hook + other.difference
}
"#;
const FIXTURE_RESULT: f64 = 821.0;

#[test]
fn test_plugin_functions_and_after_main_on_vm() {
    use mimium_lang::runtime::vm::Machine;

    let mut ctx = context_with_fixture();
    ctx.prepare_machine(FIXTURE_SRC)
        .unwrap_or_else(|e| panic!("Failed to compile: {}", e[0]));
    ctx.run_main();

    let vm = ctx.get_vm_mut().unwrap();
    vm.execute_entry("dsp");
    assert_eq!(Machine::get_as::<f64>(vm.get_top_n(1)[0]), FIXTURE_RESULT);
}

#[test]
fn test_plugin_functions_and_after_main_on_wasm() {
    use mimium_lang::runtime::wasm::engine::{WasmDspRuntime, WasmEngine};

    let mut ctx = context_with_fixture();
    ctx.prepare_compiler();
    let output = ctx
        .get_compiler()
        .unwrap()
        .emit_wasm(FIXTURE_SRC)
        .unwrap_or_else(|e| panic!("Failed to compile: {}", e[0]));

    let mut engine = WasmEngine::new(&output.ext_fns, ctx.freeze_wasm_plugin_fns()).unwrap();
    engine.load_module(&output.bytes).unwrap();
    let mut runtime = WasmDspRuntime::new(engine, None, None);
    runtime.run_main().unwrap();
    ctx.run_wasm_after_main(runtime.engine_mut());

    // The handlers keep the plugin alive.
    drop(ctx);
    let result = runtime.engine_mut().execute_dsp(&[]).unwrap();
    assert_eq!(f64::from_bits(result[0]), FIXTURE_RESULT);
}

#[test]
fn test_load_sampler_plugin() {
    use mimium_lang::plugin::loader::PluginLoader;

    let plugin_path = sampler_plugin_path();

    // Path to the compiled Sampler plugin
    let mut loader = PluginLoader::new();

    println!("Attempting to load plugin from: {}", plugin_path.display());

    // Try to load the plugin
    match loader.load_plugin(&plugin_path) {
        Ok(_) => {
            let loaded = loader.loaded_plugins();
            assert_eq!(loaded.len(), 1, "Should have loaded 1 plugin");

            let plugin = &loaded[0];
            assert_eq!(plugin.name(), "mimium-symphonia");
            assert!(plugin.metadata().capabilities.has_macros);
            assert!(plugin.metadata().capabilities.has_runtime_functions);
            assert!(!plugin.metadata().capabilities.has_audio_worker);

            println!(
                "✓ Successfully loaded plugin: {} v{}",
                plugin.name(),
                plugin.version()
            );
        }
        Err(e) => {
            panic!("Failed to load plugin: {:?}", e);
        }
    }
}

#[test]
fn test_load_nonexistent_plugin() {
    use mimium_lang::plugin::loader::PluginLoader;

    let mut loader = PluginLoader::new();
    let result = loader.load_plugin(PathBuf::from("/nonexistent/path/to/plugin"));

    assert!(result.is_err(), "Should fail to load nonexistent plugin");
}

#[test]
fn test_call_plugin_function() {
    use mimium_lang::plugin::loader::PluginLoader;
    use mimium_lang::runtime::vm::{Machine, Program};
    use mimium_lang::runtime::vm_ffi::runtime_handle_from_machine;

    let plugin_path = sampler_plugin_path();

    // Load the plugin
    let mut loader = PluginLoader::new();

    println!("Loading plugin from: {}", plugin_path.display());

    loader
        .load_plugin(&plugin_path)
        .expect("Failed to load plugin");

    let plugin = &loader.loaded_plugins()[0];
    println!("✓ Loaded plugin: {} v{}", plugin.name(), plugin.version());

    // Get the function
    let get_sampler_fn = plugin
        .get_function("__get_sampler")
        .expect("Failed to get __get_sampler function");

    println!("✓ Got function pointer for __get_sampler");

    // Create a minimal VM with a program
    let empty_program = Program::default();
    let mut machine = Machine::new(empty_program, std::iter::empty(), std::iter::empty());

    // Set up arguments on the stack
    // get_sampler expects: (pos: f64, sample_idx: f64)
    machine.set_stack(0, Machine::to_value(0.0)); // pos
    machine.set_stack(1, Machine::to_value(0.0)); // sample_idx

    // Call the plugin function
    let return_code = unsafe {
        let mut handle = runtime_handle_from_machine(&mut machine);
        get_sampler_fn(plugin.instance_ptr(), &mut handle)
    };

    println!("✓ Called function, return code: {}", return_code);

    // get_sampler returns 1 value (f64)
    assert_eq!(return_code, 1, "Should return 1 value");

    // Get the result from the stack
    let result = Machine::get_as::<f64>(machine.get_stack(0));
    println!("✓ Result: {}", result);

    // Since we didn't load any actual samples, it should return 0.0 (error fallback)
    assert_eq!(result, 0.0, "Should return 0.0 for invalid sample index");
}

/// Types of a plugin have to use the symbols of the host.
#[test]
fn test_plugin_types_use_host_symbols() {
    use mimium_lang::plugin::loader::PluginLoader;
    use mimium_lang::types::Type;

    let plugin_path = sampler_plugin_path();
    let field = "player".to_symbol();

    let mut loader = PluginLoader::new();
    loader
        .load_plugin(&plugin_path)
        .expect("Failed to load plugin");
    let sampler = loader
        .get_type_infos()
        .into_iter()
        .find(|info| info.name == "Sampler_mono".to_symbol())
        .expect("Sampler_mono should be exported");

    let Type::Function { ret, .. } = sampler.ty.to_type() else {
        panic!("Sampler_mono should be a function");
    };
    let Type::Code(record) = ret.to_type() else {
        panic!("Sampler_mono should return code");
    };
    let Type::Record(fields) = record.to_type() else {
        panic!("The code should evaluate to a record");
    };
    assert!(fields.iter().any(|record_field| record_field.key == field));
}

/// Code made by a macro has to be valid in the host's interner.
#[test]
fn test_call_plugin_macro() {
    use mimium_lang::ast::Expr;
    use mimium_lang::interpreter::Value;
    use mimium_lang::plugin::loader::PluginLoader;
    use mimium_lang::types::{PType, Type};

    let mut loader = PluginLoader::new();
    loader
        .load_plugin(sampler_plugin_path())
        .expect("Failed to load plugin");
    let (_, _, sampler) = loader
        .get_macro_functions()
        .into_iter()
        .find(|(name, _, _)| *name == "Sampler_mono".to_symbol())
        .expect("Sampler_mono should be exported");

    // The macro returns a silent player if the file does not exist.
    let args = [(
        Value::String("nonexistent.wav".to_symbol()),
        Type::Primitive(PType::String).into_id(),
    )];
    let result = sampler.get_fn().borrow()(&args);

    let Value::Code(code) = result else {
        panic!("Expected code, got {result:?}");
    };
    let Expr::RecordLiteral(fields) = code.to_expr() else {
        panic!("Expected a record, got {:?}", code.to_expr());
    };
    let names: Vec<_> = fields.iter().map(|field| field.name).collect();
    assert_eq!(names, ["length".to_symbol(), "player".to_symbol()]);
    assert!(matches!(fields[1].expr.to_expr(), Expr::Lambda(..)));
}

#[test]
fn test_selected_directory_is_loaded_completely() {
    let dir = unused_plugin_dir("selected_plugins");
    let mut loader = PluginLoader::new();
    assert!(loader.load_all_from_dir(&dir, &[]).is_err());

    std::fs::create_dir_all(&dir).unwrap();
    let file = |name: &str| dir.join(name).with_extension(DLL_EXTENSION);
    let fixture = fixture_path().with_extension(DLL_EXTENSION);
    // One name contains the other, and a library without the prefix is no plugin.
    std::fs::copy(&fixture, file("mimium_a")).unwrap();
    std::fs::copy(&fixture, file("libmimium_a_b")).unwrap();
    std::fs::write(file("other"), "").unwrap();
    std::fs::write(file("mimium_guitools"), "").unwrap();
    let skip = skipped_by_default(false);
    assert_eq!(loader.load_all_from_dir(&dir, skip).unwrap(), 2);
    assert_eq!(loader.loaded_plugins().len(), 2);

    // A file that is not a library is not passed over, and the error names it.
    let error = PluginLoader::new()
        .load_all_from_dir(&dir, &[])
        .unwrap_err();
    assert!(error.to_string().contains("mimium_guitools"), "{error}");

    // Both plugins define the same functions, and only those of the first one are used.
    let functions = [
        "fixture_had_label_after_main",
        "fixture_set_label",
        "fixture_sum_and_difference",
    ];
    let sorted = |mut names: Vec<String>| {
        names.sort();
        names
    };
    let types = loader.get_type_infos();
    let types = types.iter().map(|info| info.name.to_string()).collect();
    assert_eq!(sorted(types), functions);
    // The functions keep the libraries loaded, and Windows cannot delete loaded libraries.
    let on_vm = {
        let functions = loader.get_runtime_functions();
        functions.iter().map(|f| f.get_name().to_string()).collect()
    };
    assert_eq!(sorted(on_vm), functions);

    // Files with the names of loaded plugins are not loaded again, but count as available.
    assert_eq!(loader.load_all_from_dir(&dir, skip).unwrap(), 0);
    assert_eq!(loader.load_plugins_from_dir(&dir, skip).unwrap(), 2);
    assert_eq!(loader.loaded_plugins().len(), 2);

    drop(loader);
    let _ = std::fs::remove_dir_all(&dir);
}

/// A missing device must not stop programs that do not need it.
#[test]
fn test_plugin_that_cannot_be_initialized_is_left_out() {
    // The variable must not affect the other tests, so this test runs itself in a new process.
    const FAILS: &str = "MIMIUM_FIXTURE_FAILS";
    const DIR: &str = "MIMIUM_TEST_FAILING_PLUGIN_DIR";
    if let Some(dir) = std::env::var_os(DIR) {
        let mut loader = PluginLoader::new();
        assert_eq!(loader.load_all_from_dir(&dir, &[]).unwrap(), 0);
        assert!(loader.get_type_infos().is_empty());
        return;
    }
    let dir = unused_plugin_dir("failing_plugins");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::copy(
        fixture_path().with_extension(DLL_EXTENSION),
        dir.join("mimium_a").with_extension(DLL_EXTENSION),
    )
    .unwrap();
    assert_eq!(PluginLoader::new().load_all_from_dir(&dir, &[]).unwrap(), 1);
    let output = Command::new(std::env::current_exe().unwrap())
        .args([
            "--exact",
            "test_plugin_that_cannot_be_initialized_is_left_out",
        ])
        .env(FAILS, "1")
        .env(DIR, &dir)
        .output()
        .unwrap();
    let _ = std::fs::remove_dir_all(&dir);
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(output.status.success(), "{stdout}");
    assert!(stdout.contains("1 passed"), "{stdout}");
}
