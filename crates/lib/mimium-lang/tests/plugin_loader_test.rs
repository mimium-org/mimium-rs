//! Integration tests for dynamic plugin loading.

#![cfg(not(target_arch = "wasm32"))]

use std::env::consts::DLL_EXTENSION;
use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::sync::LazyLock;

/// Build the sampler plugin as a shared library, and return its path without extension.
///
/// A plugin is built separately, because `cargo test` neither enables the
/// feature that exports the plugin functions nor tells where the library is.
fn sampler_plugin_path() -> PathBuf {
    static PATH: LazyLock<PathBuf> = LazyLock::new(|| {
        let output = Command::new(env!("CARGO"))
            .args([
                "build",
                "--package=mimium-symphonia",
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
            .filter(|message| message["target"]["name"] == "mimium_symphonia")
            .filter_map(|message| message["filenames"].as_array().cloned())
            .flatten()
            .filter_map(|file| file.as_str().map(PathBuf::from))
            .find(|file| file.extension() == Some(DLL_EXTENSION.as_ref()))
            .expect("cargo did not report the shared library")
            .with_extension("")
    });
    PATH.clone()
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

/// The host and the plugin have to assign the same symbol to the same string.
#[test]
fn test_plugin_shares_symbols_with_host() {
    use mimium_lang::interner::ToSymbol;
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
