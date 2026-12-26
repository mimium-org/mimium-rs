//! Compiled programs must behave the same after being encoded, sent to another process
//! (which has its own interner, like another WebAssembly instance) and decoded.
#![cfg(not(target_arch = "wasm32"))]

use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::{Path, PathBuf};

use mimium_audiodriver::backends::local_buffer::LocalBufferDriver;
use mimium_audiodriver::driver::{Driver, RuntimeData};
use mimium_lang::runtime::{ProgramPayload, vm::Program};
use mimium_lang::{Config, ExecContext};

const SAMPLES: usize = 50;
/// Some fixtures need deep recursion to be compiled in debug builds.
const STACK_SIZE: usize = 256 * 1024 * 1024;
const DIR_ENV: &str = "MIMIUM_PROGRAM_TRANSFER_DIR";

fn context(path: Option<PathBuf>) -> (ExecContext, LocalBufferDriver) {
    let driver = LocalBufferDriver::new(SAMPLES);
    let mut ctx = ExecContext::new([].into_iter(), path, Config::default());
    ctx.add_system_plugin(mimium_scheduler::get_default_scheduler_plugin());
    ctx.add_plugin(driver.get_as_plugin());
    (ctx, driver)
}

fn compile(src: &str, path: Option<PathBuf>) -> Option<Program> {
    let (mut ctx, _driver) = context(path);
    ctx.prepare_compiler();
    ctx.get_compiler()?.emit_bytecode(src).ok()
}

fn start(prog: Program) -> LocalBufferDriver {
    let (mut ctx, mut driver) = context(None);
    ctx.prepare_machine_with_bytecode(prog);
    ctx.run_main();
    driver.init(RuntimeData::try_from(&mut ctx).unwrap(), None);
    driver
}

/// Output as raw bits, or `None` when the program is not runnable.
fn run(prog: Program) -> Option<Vec<u64>> {
    prog.dsp_index?;
    catch_unwind(AssertUnwindSafe(|| {
        let mut driver = start(prog);
        driver.play();
        let samples = driver.get_generated_samples();
        samples.iter().map(|s| s.to_bits()).collect()
    }))
    .ok()
}

fn with_large_stack(f: fn()) {
    std::thread::Builder::new()
        .stack_size(STACK_SIZE)
        .spawn(f)
        .unwrap()
        .join()
        .unwrap();
}

fn files_with_extension(dir: &Path, ext: &str) -> Vec<PathBuf> {
    std::fs::read_dir(dir)
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| p.extension().is_some_and(|e| e == ext))
        .collect()
}

/// Receiver side, executed in a child process by `programs_run_in_another_process`.
#[test]
#[ignore]
fn run_received_programs() {
    with_large_stack(receive);
}

fn receive() {
    let dir = PathBuf::from(std::env::var(DIR_ENV).unwrap());
    files_with_extension(&dir, "prog").iter().for_each(|p| {
        let prog = Program::from_bytes(&std::fs::read(p).unwrap()).unwrap();
        std::fs::write(p.with_extension("out"), format!("{:?}", run(prog))).unwrap();
    });
}

#[test]
fn programs_run_in_another_process() {
    with_large_stack(send_and_compare);
}

fn send_and_compare() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    // The test suite may run in several processes at the same time.
    let dir = PathBuf::from(env!("CARGO_TARGET_TMPDIR"))
        .join(format!("program_transfer-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();

    let expected = files_with_extension(&root.join("tests/mmm"), "mmm")
        .into_iter()
        .filter_map(|file| {
            let src = std::fs::read_to_string(&file).unwrap();
            let prog =
                catch_unwind(AssertUnwindSafe(|| compile(&src, Some(file.clone())))).ok()??;
            let bytes = prog.to_bytes().unwrap();
            let output = run(prog)?;
            let sent = dir.join(file.file_name()?).with_extension("prog");
            std::fs::write(&sent, bytes).unwrap();
            Some((sent, format!("{:?}", Some(output))))
        })
        .collect::<Vec<_>>();
    assert!(expected.len() > 100, "only {} programs ran", expected.len());

    let status = std::process::Command::new(std::env::current_exe().unwrap())
        .args(["--exact", "run_received_programs", "--ignored"])
        .env(DIR_ENV, &dir)
        .status()
        .unwrap();
    assert!(status.success());

    let mismatches = expected
        .iter()
        .filter(|(p, out)| std::fs::read_to_string(p.with_extension("out")).unwrap() != *out)
        .map(|(p, _)| p.file_stem().unwrap())
        .collect::<Vec<_>>();
    assert!(mismatches.is_empty(), "{mismatches:?}");
    std::fs::remove_dir_all(&dir).unwrap();
}

#[test]
fn decoded_program_takes_over_state() {
    let mut driver = start(compile("fn dsp(){ self + 1.0 }", None).unwrap());
    driver.play();
    let next = compile("fn dsp(){ self + 10.0 }", None).unwrap();
    let next = Program::from_bytes(&next.to_bytes().unwrap()).unwrap();
    let runtime = driver.vmdata.as_mut().unwrap();
    assert!(runtime.resume_with_program(ProgramPayload::VmProgram(next)));
    driver.play();
    let first = driver.get_generated_samples()[0];
    assert_eq!(first, SAMPLES as f64 + 10.0);
}

#[test]
fn malformed_bytes_are_rejected() {
    assert!(Program::from_bytes(b"junk").is_err());
}
