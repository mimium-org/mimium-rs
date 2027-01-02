---
name: coding-mimium
description: Basic language spec of mimium, and how to write sound with it (state, delay, library, examples). Use when writing code in the mimium language.
---

mimium has a similar syntax to Rust language but has slightly different specs.

## Type Annotation

- Function type uses arrow like `(a)->b` . Parentheses are necessary even for single argument.
- Code type for type-safe macro can be used with backquote `` `a ``.
- **Any single-small-cap characters in type annotation** is treated as type parameter. We do not use angle brackets like `<T>`.
- Type alias declaration can be used like `type alias Id = (a)->a`.
- Recursive type is supported without box types with `type rec` declaration like `type rec List = Nil | Cons(float,List float)`

## Expressions

- Recursive function definition can be used with `letrec`. `fn hoge(a){...}` is equivalent to `letrec hoge = |a| {...}`.
- Record updating syntax can be used with `{var <- hoge = 10, ... }`. This is equivalent to `{ let tmp = var; tmp.hoge =10; tmp }`
- Parameter pack can be used for any functions. Function with multiple argument is always equivalent to the single-argument function with corresponding record type. Also unpacking for tuple is available if each type of elements are equal to the records.
- There are two pipe operators:
  - `a |> f` applies a function: it is equivalent to `f(a)`. The right side is a function, without `_`.
  - `a ||> f(_, b)` is the macro pipe: it puts `a` in the place of `_`, so it is equivalent to `f(a, b)`. It also works as `a ||> _.field` and `a ||> _.0`. Use it when the function takes more arguments.
  - `a |> f(_, b)` is an error, and so is `_` without a pipe, as in `let g = f(_, b)`. Write `|x| f(x, b)` there.
- Parameters can have default values, as in `fn f(a, b=0.5){...}`. To leave some out, pass a record with the names of the others: `f({a = 1.0})`. `f(1.0)` is a type error. The record can also end with `..`, as in `f({a = 1.0, ..})`, to show that some are left out. When all parameters have default values, `f({..})` uses all of them. `f()` is an error.
- `let` variables can be assigned again with `x = x + 1.0`. There is no `let mut`.
- Do not name a function like the function behind an operator: `add`, `sub`, `mult`, `div`, `modulo`, `pow`, `neg`, `eq`, `ne`, `lt`, `le`, `gt`, `ge`, `and`, `or`. The operator would call yours, so `fn sub(a,b){ a - b }` calls itself without end.
- Built-in functions: `sin`, `cos`, `tan`, `sinh`, `cosh`, `tanh`, `atan`, `atan2`, `sqrt`, `abs`, `log` (natural), `min`, `max`, `ceil`, `floor`, `round`.

## Multi stage computation

mimium has special macro system called multi-stage computation. The user can use bracket `` `expr `` and splice `$expr` for embedding/extracting code between stage like Lisp's quote system.

- Bracket value for type a has code type `` `a ``.
- User can specify the stage of computation by declaraing `#stage(macro)` or `#stage(main)`.
- The variable can only be referred from same stage. If you want to use the variable defined in the macro stage in main stage, you have to use `lift` primitive function.
- Macro invocation notation `hoge!(a)` is equivalent to `$(hoge(a))`
- Functions under `#stage(macro)` in a file, also in the library, are macros. Call them with `!`, as in `white!()`. Without it, the error is "defined in stage 0 but accessed from stage 1".

## Sound

`dsp` runs once for every sample. It returns a number for mono, or a tuple `(left, right)` for stereo. Keep the output between -1 and 1. An effect takes the input as a parameter, as in `fn dsp(input:(float,float)){...}`.

`samplerate` is the number of samples per second, and `now` is the number of samples since the start. Both are variables, not functions.

### State

These remember values from one sample to the next. Every place that calls a function with state has its own state, so two calls of the same oscillator do not disturb each other.

- `self` is what the function returned one sample ago. It starts at 0. When the function returns a tuple, `self` is a tuple too: `let (a, b) = self`.
- `mem(x)` is `x` one sample ago.
- `delay(max, x, time)` is `x` from `time` samples ago. `time` can change while the program runs, but has to be at least 1 and less than `max`, and its fraction is ignored.
- `max` has to be a number literal such as `48000.0`. A name or a calculation there, such as `delay(samplerate * 2.0, x, time)`, panics the compiler.

```mimium
// repeats the input every `seconds`, up to 2 seconds at 96 kHz
fn echo(input, seconds, feedback){
    delay(192000.0, input + self * feedback, seconds * samplerate)
}
fn click(){
    if (now % samplerate < 1.0) 0.5 else 0.0
}
fn dsp(){
    let dry = click()
    let out = dry + echo(dry, 0.3, 0.5)
    (out, out)
}
```

### Library

`use osc::saw` loads one function from `lib/osc.mmm`, `use osc::{saw,tri}` several, and `use osc::*` all of them. After `use osc`, write `osc::saw(440.0, 0.0)`. Look up names and arguments in the files of `lib`.

| Module | Has |
|---|---|
| `osc` | Oscillators from -1 to 1: `sinwave`, `saw`, `tri`, `rect`. From 0 to 1: `phasor`, `lfsinwave`, `lftri`, `lfrect` |
| `env` | `adsr`, `hold`, `hold_sec` |
| `filter` | `lowpass`, `highpass`, `bandpass`, `allpass`, `peakeq`, `onepole`, `smooth` |
| `delay` | `fbdelay`, `stereo_delay`, `pingpong_delay`, and the macro `fdelay` for times with a fraction |
| `reverb` | `jcrev`, `freeverb_mono`, `freeverb_stereo`, `fdn_rev` |
| `modulation` | `vibrato`, `chorus`, `comb`, `flanger`, each also for stereo, as in `chorus_st` |
| `drive` | `saturate`, `clamp`, `bitcrush`, `fold_dist`, `sah` (sample and hold), `degrade` |
| `dynamics` | `rms`, `avg`, `compressor` |
| `noise` | The function `noise` from 0 to 1, and the macros `white` and `perlin` |
| `space` | `pan2`, `autopan2` |
| `core` | `midi_to_hz`, `hz_to_midi`, `dbtolinear`, `scale`, `mix`, `tostereo`, and the macros `map` and `foldl` for arrays |
| `math` | `PI`, `E`, `exp`, `log2`, `log10`. The constants are functions: `PI()` |
| `sequencer` | `step_seq`, `changed` |
| `reactive` | `metro` |
| `pattern`, `mininotation` | Macros for patterns of notes, such as `run_note!(mini("60 64 67"), 1.0)` |
| `composition` | Macros for scales in the module `scale`, such as `major` and `dorian` |
| `parser` | Macros to parse strings, used by `mininotation` |

A macro without arguments cannot be called with its module, as in `noise::white!()`. Load it by its name:

```mimium
use noise::white

fn dsp(){
    let out = white!() * 0.1
    (out, out)
}
```

### Examples

An oscillator, written with `self`:

```mimium
use math::PI

fn phase(freq){
    (self + freq / samplerate) % 1.0
}
fn dsp(){
    let out = sin(phase(440.0) * 2.0 * PI()) * 0.2
    (out, out)
}
```

An envelope, that opens for half of every second. The arguments of `adsr` are the attack, decay, sustain and release, then the gate. Times are in seconds:

```mimium
use osc::{tri,lfrect}
use env::adsr

fn dsp(){
    let gate = lfrect(1.0, 0.0, 0.5)
    let amp = adsr(0.01, 0.2, 0.5, 0.3, gate)
    let out = tri(330.0, 0.0) * amp * 0.3
    (out, out)
}
```

A filter, with a cutoff that moves between 300 and 2300 Hz. The last argument of `lowpass` is the resonance:

```mimium
use osc::{saw,lfsinwave}
use filter::lowpass

fn dsp(){
    let cutoff = 300.0 + lfsinwave(0.5, 0.0) * 2000.0
    let out = lowpass(saw(110.0, 0.0), cutoff, 2.0) * 0.2
    (out, out)
}
```
