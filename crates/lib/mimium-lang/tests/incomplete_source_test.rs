//! Regression tests for compiling unfinished sources and empty bodies.
//!
//! Editors compile while the user is typing, so every prefix of a program has
//! to produce either a program or a list of errors, but never a panic.
//!
//! Native only: `emit_wasm` is not available on wasm32, where panics cannot be
//! caught either.
#![cfg(not(target_arch = "wasm32"))]

use mimium_lang::compiler::{Config, Context};

const MACRO_PRELUDE: &str = "#stage(macro)\nfn m() { `{1.0} }\n#stage(main)\n";

const SYNTAX_SAMPLES: &str = r#"
type alias P = {freq:float, gain:float}
type Shape = Circle(float) | Rect(float, float)
mod inner {
    pub fn id(x:float) -> float { x }
}
use inner::id
fn empty() {}
fn play(p:P) -> float { p.freq * -p.gain }
fn counter(step:float) { self + step }
fn pick(x) {
    match x {
        0 => 1.0,
        _ => { 2.0 }
    }
}
fn dsp() {
    let (a, b) = (1.0, 2.0)
    letrec fact = |n:float| -> float { if (n > 1.0) n * fact(n - 1.0) else 1.0 }
    let arr = [a, fact(b)]
    let r = {freq = 440.0, gain = 0.5}
    empty()
    (play(r) + arr[1] |> id, counter(1.0))
}
"#;

fn context() -> Context {
    Context::new([], [], None, Config::default())
}

/// Compile with both backends and check that they agree on success.
fn compiles(src: &str) -> bool {
    let bytecode = context().emit_bytecode(src);
    let wasm = context().emit_wasm(src);
    assert_eq!(
        bytecode.is_ok(),
        wasm.is_ok(),
        "backends disagree on {src:?}"
    );
    bytecode.is_ok()
}

/// Returns every prefix of `body` whose compilation panics after `prelude`.
fn panicking_prefixes(prelude: &str, body: &str) -> Vec<String> {
    body.char_indices()
        .map(|(end, _)| &body[..end])
        .chain(std::iter::once(body))
        .filter(|prefix| {
            let src = format!("{prelude}{prefix}");
            std::panic::catch_unwind(|| compiles(&src)).is_err()
        })
        .map(str::to_string)
        .collect()
}

#[test]
fn empty_function_body_is_valid() {
    [
        "fn g() {}\nfn dsp() { (0.0, 0.0) }",
        "fn g() {\n // only a comment\n}\nfn dsp() { (0.0, 0.0) }",
        "fn g() {}\nfn dsp() { g()\n 0.0 }",
        "fn dsp() {}",
    ]
    .iter()
    .for_each(|src| {
        assert!(compiles(src), "should compile: {src:?}");
        let with_macro = format!("{MACRO_PRELUDE}{src}\nfn h() {{ m!() }}");
        assert!(compiles(&with_macro), "should compile: {with_macro:?}");
    });
}

#[test]
fn source_without_statements_is_valid() {
    ["", "\n", "// only a comment\n", "#stage(main)\n"]
        .iter()
        .for_each(|src| assert!(compiles(src), "should compile: {src:?}"));
}

#[test]
fn incomplete_source_reports_error() {
    [
        "fn ",
        "fn g",
        "fn g(",
        "fn g()",
        "fn g(x: float)",
        "fn g() -> ",
        "fn g() -> float",
        "fn g(){ 1.0 + ",
        "fn g(x){ x. }",
        "macro ",
        "macro g()",
        "type alias P =",
        "type P = A(",
        "let x:",
        "let f = |x|",
        "use ",
        "1.0 + ",
    ]
    .iter()
    .for_each(|src| {
        assert!(!compiles(src), "should be rejected: {src:?}");
        let with_macro = format!("{MACRO_PRELUDE}fn dsp() {{ m!() }}\n{src}");
        assert!(!compiles(&with_macro), "should be rejected: {with_macro:?}");
    });
}

#[test]
fn parse_errors_do_not_hide_type_errors() {
    let src = "fn dsp() { undefined_name }\nfn g(";
    let messages = context()
        .emit_bytecode(src)
        .expect_err("should be rejected")
        .iter()
        .map(|e| e.get_message())
        .collect::<Vec<_>>();
    assert!(
        messages.iter().any(|m| m.contains("undefined_name")),
        "type error is missing: {messages:?}"
    );
    assert!(messages.len() > 1, "parse error is missing: {messages:?}");
}

#[test]
fn full_sample_compiles() {
    let messages = context()
        .emit_bytecode(SYNTAX_SAMPLES)
        .err()
        .into_iter()
        .flatten()
        .map(|e| e.get_message())
        .collect::<Vec<_>>();
    assert_eq!(messages, Vec::<String>::new());
}

#[test]
fn no_prefix_panics() {
    assert_eq!(panicking_prefixes("", SYNTAX_SAMPLES), Vec::<String>::new());
}

#[test]
fn no_prefix_panics_with_macro() {
    let prelude = format!("{MACRO_PRELUDE}fn use_macro() {{ m!() }}\n");
    assert_eq!(
        panicking_prefixes(&prelude, SYNTAX_SAMPLES),
        Vec::<String>::new()
    );
}
