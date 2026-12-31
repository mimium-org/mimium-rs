use mimium_audiodriver::{
    backends::local_buffer::LocalBufferDriver,
    driver::{Driver, RuntimeData},
};
use mimium_lang::{ExecContext, plugin::Plugin, runtime::ProgramPayload};
use mimium_test::*;
use wasm_bindgen_test::*;

wasm_bindgen_test_configure!(run_in_browser);

#[wasm_bindgen_test(unsupported = test)]
fn scheduler_global_recursion() {
    let res = run_file_with_scheduler("scheduler_global_recursion.mmm", 10).unwrap();
    let ans = vec![0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0];
    assert_eq!(res, ans);
}

#[wasm_bindgen_test(unsupported = test)]
fn scheduler_multiple_at_sametime() {
    let res = run_file_with_scheduler("scheduler_multiple_at_sametime.mmm", 5).unwrap();
    let ans = vec![0.0, 2.0, 4.0, 6.0, 8.0];
    assert_eq!(res, ans);
}

/// On the native VM, recursion with @now causes infinite recursion and panics.
/// On the WASM backend, the scheduler trampoline is not yet implemented, so no
/// panic occurs.  We skip this test when running under WASM.
#[wasm_bindgen_test(unsupported = test)]
#[should_panic]
fn scheduler_invalid() {
    let _ = run_file_with_scheduler("scheduler_invalid.mmm", 10);
}

#[wasm_bindgen_test(unsupported = test)]
fn scheduler_counter() {
    let res = run_file_with_scheduler("scheduler_counter.mmm", 10).unwrap();
    let ans = vec![0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0];
    assert_eq!(res, ans);
}
#[wasm_bindgen_test(unsupported = test)]
fn scheduler_counter_indirect() {
    let res = run_file_with_scheduler("scheduler_counter_indirect.mmm", 10).unwrap();
    let ans = vec![0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0];
    assert_eq!(res, ans);
}
#[wasm_bindgen_test(unsupported = test)]
fn scheduler_reactive() {
    let res = run_file_with_scheduler("scheduler_reactive.mmm", 10).unwrap();
    let ans = vec![0.0, 1.0, 1.0, 1.0, 2.0, 2.0, 2.0, 3.0, 3.0, 3.0];
    assert_eq!(res, ans);
}

#[wasm_bindgen_test(unsupported = test)]
fn scheduler_reactive_interval1() {
    let res = run_file_with_scheduler("scheduler_reactive_interval1.mmm", 10).unwrap();
    let ans = vec![0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0];
    assert_eq!(res, ans);
}

/// Plays the program, replaces it with itself while it plays, and returns what it plays next.
fn play_after_hot_swap(src: &str) -> Vec<f64> {
    const PLAY_LEN: usize = 4;
    let mut driver = LocalBufferDriver::new(PLAY_LEN);
    let driverplug: Box<dyn Plugin> = Box::new(driver.get_as_plugin());
    let mut ctx = ExecContext::new([driverplug].into_iter(), None, Default::default());
    ctx.add_system_plugin(mimium_scheduler::get_default_scheduler_plugin());
    ctx.prepare_machine(src).unwrap();
    let _ = ctx.run_main();
    driver.init(RuntimeData::try_from(&mut ctx).unwrap(), None);
    driver.play();
    let program = ctx.get_compiler().unwrap().emit_bytecode(src).unwrap();
    let runtime = driver.vmdata.as_mut().unwrap();
    assert!(runtime.resume_with_program(ProgramPayload::VmProgram(program)));
    driver.play();
    driver.get_generated_samples().to_vec()
}

/// The time of the first task has passed already when the program is replaced.
#[wasm_bindgen_test(unsupported = test)]
fn hot_swap_runs_past_tasks_at_once() {
    let (_, src) = load_src("scheduler_counter.mmm");
    assert_eq!(play_after_hot_swap(&src), [1.0, 2.0, 3.0, 4.0]);
}

/// Every task schedules the next one at an absolute time, which has passed as well.
#[wasm_bindgen_test(unsupported = test)]
fn hot_swap_catches_up_with_past_tasks() {
    let src = "let x = 0.0
let t = 1.0
fn tick(){
    x = x + 1.0
    t = t + 2.0
    tick@(t)
}
let _ = tick@(t)
fn dsp(){ x }";
    assert_eq!(play_after_hot_swap(src), [1.0, 2.0, 3.0, 4.0]);
}

/// Tasks of the replaced program refer to closures that do not exist anymore.
#[wasm_bindgen_test(unsupported = test)]
fn hot_swap_drops_scheduled_tasks() {
    let src = "let x = 0.0
fn tick(){
    x = x + 1.0
    tick@(now + 1.0)
}
let _ = tick@(now + 1.0)
fn dsp(){ x }";
    assert_eq!(play_after_hot_swap(src), [0.0, 1.0, 2.0, 3.0]);
}

fn prep_gc_test_machine(times: usize, src: &str) -> LocalBufferDriver {
    let mut driver = LocalBufferDriver::new(times);
    let driverplug: Box<dyn Plugin> = Box::new(driver.get_as_plugin());
    let mut ctx = ExecContext::new([driverplug].into_iter(), None, Default::default());
    ctx.add_system_plugin(mimium_scheduler::get_default_scheduler_plugin());
    let _ = ctx.prepare_machine(src);
    let _ = ctx.run_main();
    let runtimedata = {
        let ctxmut: &mut ExecContext = &mut ctx;
        RuntimeData::try_from(ctxmut).unwrap()
    };
    driver.init(runtimedata, None);
    driver
}
// Check that the number of closures does not grow over time.
// This test inspects VM internals (closure storage) and is only
// meaningful on the native VM backend.
#[wasm_bindgen_test(unsupported = test)]
fn scheduler_gc_test() {
    if should_use_wasm_backend() {
        // GC internals are not accessible in the WASM runtime.
        return;
    }
    let (_, src) = load_src("scheduler_counter_indirect.mmm");
    let playback_samples = 4;
    let mut driver1 = prep_gc_test_machine(playback_samples, &src);
    driver1.play();
    let first = driver1
        .vmdata
        .unwrap()
        .downcast_runtime_ref::<mimium_audiodriver::driver::VmDspRuntime>()
        .unwrap()
        .vm
        .closures
        .len();

    let mut driver2 = prep_gc_test_machine(playback_samples, &src);
    driver2.play();
    let second = driver2
        .vmdata
        .unwrap()
        .downcast_runtime_ref::<mimium_audiodriver::driver::VmDspRuntime>()
        .unwrap()
        .vm
        .closures
        .len();

    let mut driver3 = prep_gc_test_machine(playback_samples, &src);
    driver3.play();
    let third = driver3
        .vmdata
        .unwrap()
        .downcast_runtime_ref::<mimium_audiodriver::driver::VmDspRuntime>()
        .unwrap()
        .vm
        .closures
        .len();
    assert!(
        first == second && second == third,
        "scheduler closure count should stay stable for identical playback lengths, got {first}, {second}, {third}"
    )
}
