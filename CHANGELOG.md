# CHANGELOG

## Unreleased

### Fixed bugs

- Reloading a file that uses `@` no longer crashes, on both the VM and WASM. Tasks scheduled by the old program are dropped, and tasks that the new program schedules at a time that has already passed run at the next sample.
- WASM: `now` in the global scope is the current time after a reload. It was 0.
- VM: `Control!`, `Probe!` and the other GUI macros no longer crash when a file is reloaded while it plays.
- Reloading a file without a `dsp` function no longer crashes. The previous version keeps playing.
- The number of input and output channels can change on a reload. WASM returned wrong values, and the VM played only the left channel or crashed. The audio device keeps the channels that it was opened with, so a restart is still needed to use the audio input in a file that started without it, or more device channels than at the start (at least stereo for output).
- WASM: `Control!`, `Probe!` and `Sampler_mono!` that are added or reordered on a reload no longer use the slider, plot or sample of another one.

## v4.2.0

### Fixed bugs

- The plugins in the release archives, and those installed by `scripts/install_local_artifacts.sh`, have the file names that `mimium-cli` looks for, such as `libmimium_midi.so`. Previously they were never loaded.
- Default values of parameters can contain operators and qualified names, such as `fn f(x, min=-0.7)`, also in programs without macros. Such programs panicked the compiler, for example with only `use drive::clamp`.
- Calls with an incomplete record, such as `f({a = 1.0, ..})`, now fill in the default values of the omitted parameters. The VM returned wrong values and WASM made an invalid module.
- `f({..})` now also works for a function whose only parameter has a default value.
- Operators and `self` in an incomplete record, such as `f({a = -1.0, ..})`, no longer panic the compiler.
- Leaving out a parameter without a default value, or giving a field twice, in an incomplete record is now a compile error.
- Macros of dynamic plugins that return a record, such as `Sampler_mono!`, no longer fail on the VM with an error that an existing field does not exist(#220).
- MIDI input now works in `mimium-cli`. The dynamically loaded MIDI plugin never connected to a device, and its functions returned 0 on the WASM backend(#220).
- The 16th MIDI channel is no longer ignored.
- WASM: runtime functions of dynamic plugins are now called. They can take strings and return tuples and records(#220).
- WASM: programs with more than 64 words of state no longer return wrong values when functions return tuples or records.
- Importing a name or a module that does not exist, such as `use osc::nothing`, is now a compile error at the `use` statement, even if the name is never used.

### New features

- `mimium-cli --plugin-dir <DIR>` loads all dynamic plugins in a directory, in addition to those that come with mimium. It fails if one of them cannot be loaded. A plugin that cannot be initialized on this computer is left out with a warning.
- The release archives contain the license notices of the libraries used in the binaries(#215).

### Changed behavior

- Dynamic plugins now have an ABI number, and work with every version of mimium that has the same number, whichever version of the Rust compiler was used. Other plugins, including all plugins built for v4.1.5 or older, are rejected instead of causing undefined behavior. `mimium-cli --print-plugin-abi` prints the number(#220).
- For plugin authors: runtime functions listed in `mimium_export_plugin!` now need `#[mimium_plugin_fn]`, which also accepts `String` arguments(#220).
- For plugin authors: `mimium_export_plugin!` accepts `after_main`, a method that is called after `main` was executed(#220).
- For plugin authors: macros of dynamic plugins can now return only literals, variables, calls, lambdas, tuples and records, and cannot inspect code that they receive. Types and code are serialized instead of sharing the interner of the host(#220).
- Names imported by `use` are now visible only in the module that contains the statement, including the modules nested in it in the same file. Previously they were visible in the whole program, so that modules importing different functions with the same name conflicted. Code that relied on names imported by another module, such as `phasor` after only `use drive::*`, needs its own `use`. `pub use` still exports names, now also for `pub use foo::*`.
- Paths such as `util::f` now refer to a submodule `util` of the current module before a top-level module with the same name.
- `use foo::...` is now a compile error when `foo` is already loaded from a different file with different content. Previously the functions of the file loaded first were used silently. `mod foo` loads a file as a submodule instead.
- `mimium-cli` prints information messages with the prefix `[I]` instead of `[*]`(#215).

## v4.1.5

### Fixed bugs

- Passing a record to a function that uses only some of its fields no longer reads the wrong field, e.g. `note.velocity > 0.7` in a function called with `{pitch, velocity}`(#206).
- WASM: record fields, tuple elements and array elements used directly in comparisons or `if` now use their value instead of their address(#206).
- Accessing, assigning or destructuring a record field that does not exist is now a compile error instead of reading unrelated memory(#208).
- `if` inside a tuple or record literal no longer panics the compiler or returns wrong values on WASM(#209).
- WASM: `not`, `&&` and `||` now return the same results as the VM, including for negative values(#210).
- Tuples whose first element is long are no longer rejected as a syntax error(#211).
- Empty functions, empty files and unfinished code no longer panic the compiler(#212).

### Changed behavior

- `([1, 2])`, `({a = 1, b = 2})` and `(|x, y| x)` are now plain parenthesized expressions. They were mistaken for one-element tuples, which are written with a trailing comma: `(a,)`(#211).
- Declarations with a missing name or body, such as `fn g(x: float)`, are now reported as syntax errors(#212).

## v4.1.4

### Improved experience

- mimium-web: compilation for hot swapping is now done in main-thread, not on audio thread to prevent timeout.

## v4.1.3

### Fixed bugs

- mimium-web: hot-swapping a program (`recompile`) that changes the number of output channels no longer panics on the audio thread. Combined with `updateMimiumAudioWorklet` in mimium-webaudio, code updates on the Web now keep internal states via the state-tree diff, as on the native backend.

## v4.1.2

### Fixed bugs

- WASM hot-swap from mimium-cli (subprocess compile) now migrates state by the state-tree diff instead of a raw copy, so delay tails survive edits that insert or remove stateful code. The DSP state skeleton is embedded in the module as a custom section.
- `self` (feed) state is now carried over on WASM hot-swap (it lives in linear memory and was reset on every swap).
- State patching no longer panics when the old storage is shorter than its skeleton (lazily grown delay buffers).
- WASM hot-swap no longer clones the whole state on the audio thread: buffers are moved, allocation happens beforehand, and old buffers are freed off the audio thread.

## v4.1.1

### Performance improvement

- Updated Rust Code generator for better runtime performance(#202)
- Improved Wasm JIT code performance.

## v4.1.0

### Added features

- Experimental Rust code transpiler has added with `--emit-rust` option.(#201)

## v4.0.2

### Fixed bugs

- Fixed midi plugin was not properly loaded on default build config(#200)
- Fixed crashes when scheduler is used on wasm backend(#200)


## v4.0.1

### Fixed bugs

- Fixed library loading bug.
- Fixed samplerate loading strategy on Web platform.
- Fixed remote library loading strategy on Web.

## v4.0.0

### Breaking changes

- `Slider!` is replaced to `Control!`. It is generic function. If you give record and tuple type value to initial value, multiple sliders appear. Minimum/Maximum values are automatically inferred.
- `Probe!` is now generic function too.
- `length_array` has been replaced to `len`.
- `Sampler_mono now returns`` `{player:(float)->float,length:float}``

### New features / improvements

- Introduced **Module Semantics** and rewrote standard libraries to use it (#180). `include` is still available but not recommended to use.
- Introduced WASM backend and dynamic plugin loading (#185). `--backend=vm` option switches back to the native vm backend.
- Introduced generics (#188).
- Introduced basic standard operations between tuples and auto expansion (#187).
- Introduced variant types and type aliases (#183, #184).
- Added OSC control support for GUI sliders (#189).
- Added Signature Help provider and Completion provider to the Language Server (#190).
- Added a pattern library with a mini-notation subset interpreter based on parser combinators.
- Improved WASM backend hot swap so that global context evaluation can run without blocking audio.
- Improved macro execution performance by running macros on VM.

### Bug fix

- Fixed file change event watching during live coding on Windows.
- Fixed glitch noise when delay time is modulated.

## v3.2.0

3.2.0 contains many new language features.

### Added Features

- **Abstract Data Type** with variant and type alias declaration syntax is introduced. `match` expression to decompose variants with pattern matching is also introduced. Recursive data structure like List and Tree is also supported.(#183, #184)
- **Module Semantics** is introduced. This feature is very based on it of Rust. Users can export/import namespace of functions and types.(#180)

Those change also contains some restructuring in VM deisgn and implementations, specifically for garbage collection.

### Improved Features

- Semantic highlighting in the language server is now fully functional by the refactoring of parser component. Code formatting is also supported in language server. Formatter can treat code without removing code trivias such as comments(though it is unstable in some situations)(#179,#181)


## v3.1.2

### Fixed bug

- Fixed that copy patches are not applied correctly(#177).

## v3.1.1

### Fixed bug

- Fixed crash in live coding when new function is added or some functions are deleted caused by that the wrong index to dsp function is referred (#176 by @karnpapon)
- Improved system plugin cross thread safety and live state update stability (#173 #175)


## v3.1.0

### Fixed bug


- Fixed wrong operator precedence and associativity for product operator (#172 by @karnpapon)
- Fixed that Then expression does not generate correct statesize in mirgen and causes crash(#171)

### Added feature

- Added primitive array operation like `split_tail` and `lift_arrayf` for future library implementation(experimental, #168, #169)


## v3.0.1

### Fixed bug

- Fixed crush when 0-input deivce is used (#167 by @karnpapon)

## v3.0.0

### Added feature

- Added Live State Updating feature, which enables live coding on mimium. When you save the mimium file that you're running on, the compiler automatically renew instances without audio interruption.(#159)
- Added a global stage decalaration syntax `#stage(main) / #stage(macro)`.(#154)
- Now a destructive assignment in stage 0 evaluation is allowed. With this feature, standard library function `unoise` is newly implemented with this manner.(#162)
- Added record update syntax `{rec_var <- field1 = 100, field2 = 200}`(#158)
- Multichannel audio hardware is supported(#165 by @karnpapon) and processing microphone input is now available. (#166)


### Breaking changes

- `gen_sampler_mono` was replaced with `Sampler_mono!("file_path")` macro.(#161)
- `make_probe` function was replaced with `Probe!("name")` macro.(#156)
- `bind_midi_note_mono` function was replaced with `midi_note_mono!` macro(#163)


## v2.4.2

- Fixed language server crashes

## v2.4.1

- Added a hygienic macro feature with multi stage computation paradigm(experimental).(#136)
- Added record type and parameter-packing feature(experimental).(#128,#134,#130)
- Added basic language server support(#151)
- Added a simple slider ui(#147)

- (For developers, the directory structure is significantly changes to organize many crates)

## v2.3.1

(2.3.0 is skipped due to the release workflow)

### Added feature

- Basic implementation for Array has done(#124)
- `cargo-dist` is switched to the forked version by Astral(#125 by @yutannihilation)
- Now minimal rust edition is required to be **2024**(due to the limitation by `coreaudio-sys` crate).

### Others

- Improved CI caching (#120 by @yutannihilation)
- Experimenting development w/ LLM. Added `.clinerules` and `.cline/` for the basic bank for models. Added some documentation comment using this.(#119)

## v2.2.7

### Bugfix

- Added option to control the initial return value of the function which uses `self` and changed the default behavior.(#118)
- Fixed singe-line comment lexer consumes linebreak and causes parse error (#119)

### Other

- Added manually triggerable release workflow for Github Action CI

## v2.2.6

### Bugfix

- Fixed an incorrect lookup order of local variables(#116)
- Fixed type checker so that the block with curly brace creates local variable scope(#117)

### Other

- Now integration test is done in wasm build too, using node.js as filesystem host

## v2.2.5

### Bugfix

This release fixes several degradations introduces in the web platform.

- Fixed audio driver crash
- Fixed file loader is not working on native platform

## v2.2.4

### New Features

- Basic setting for WASM build is completed(#112). The actual entrypoint for webaudio is [mimium-webaudio](https://github.com/mimium-org/mimium-webaudio). The editor webcomponent is now working on [mimium-web-component](https://github.com/tomoyanonymous/mimium-web-component). Example of the mimium-webaudio usage is on there.

### Bug fix

- Fixed the type inference bug in the let declaration.(#114)

## v2.2.3

### Library update

- added `delay.mmm` which contains ping-pong delay
- added `reverb.mmm` which contains freeverb

### Bug fix

- Fixed incorrect format in parsing error.
- Fixed incorrect implementation in `core.mmm`


## v2.2.2

### Bug fix

- fixed incorrect type unifications in function type.
- fixed higher-order function type inference.
- fixed possible infinite loop `include` tries to expand itself.(Note that mutually recursive inclusion is still possible)
- Better error report for `include` 

## v2.2.1

updated examples

## v2.2.0

### Improvement

- `include("file.mmm")` directive can now find files in `${HOME}/.mimium/lib` (#109).
- added "reactive.mmm" example

### Bug fix

- Fixed incorrect inplementation of `log` function(#107)

## v2.1.1

### Bug fix

- Fixed another bug incomment tokenizer so that the line comment on the last line can be parsed correctly (#106)
- Fixed crash on WSL by trying to load midi plugin though it is not available on wsl(#105)

## v2.1.0

### Improvement

- Error reporting is improved so that the multiple errors can be reported(#84).
- The maximum size of PopState/ShiftState is now 24bit(#102)

### Bug fix

- Fixed bug in comment parser (#97)
- Other small refactors(#103)

## v2.0.0

TODO

## v0.4.0

### New Language Feature

Struct type and type alias are introduced(#56).

```rust
type stereo = (float,float)
type composite = {signal:stereo , id:float}
fn test2(){
    ogya = composite{(100,200), 100}
    ho,fu = ogya.signal
    he = ogya.id
    println(ho)
    println(fu)
    println(he)
}
test2()
```

Still struct type has several limitations.

- Embedding function type variable onto struct (and tuple) cannot be used for closure.
- destructive assignment for struct variable by dot operator is not implemented yet(only a parser is implemented).

### Bugfixes

- Fixed a behaviour of CLI when it could not find an input file path(#62,by @t-sin).

### Refactoring

- Some internal helper functions such as recursive variants are refined.

## v0.3.1(2021-02-25)

### Bugfixes

- fixed a bug in code generator when if statement has void block(#51)
- added missing `==` and `!=` infix operators (#53)

### Refactoring

- `ExecutionEngine` class has been made by splitting from `Runtime` class toward implementing interpreter backend and environment variables feature.

### New Function

Though this release is a patch release, a subtle new feature is added.

- `mem`, a 1-sample delay function has been added. A simple example of biquad filter using this function is added to `mimium-core/filter.mmm`(#44).

### Other updates

A list of all contributers is added to readme by using [all-contributors](https://allcontributors.org/).

## v0.3.0 (2021-02-03)

### New language features

#### Tuple and Array type

New aggregate type, tuple and array have been added.

Tuple type can be constructed with parenthesis and comma.
Currently, the only way to get value of tuple type is like C++'s structural binding.

```rust
# Tuple Construction
triples = (100,200,300)//type signature is (float,float,float)

one,two,three = triples
```

In the future, dot access operator like `triples.0` will be added.

Array type can be constructed with angle brackets and comma.
Currently All the array is mutable , fixed sized and declared as a private global variable in llvm module.
As a unique feature, an interpolation with floating pointer index is supported as same as reading audio files.

```rust
# Array Construction
myarr = [100,200,300]
internalv = myarr[0]//zero-based index
myarr[2] = 400//the array is now [100,200,400]
interp = myarr[0.5]//the result will be 150(linear interpolation)
```

#### Multichannel support for dsp function

Now mimium supports more than mono output, stereo and more many channels.

Numbers of inputs and outputs are determined by a type of `dsp function`.
For example, stereo panning can be written like below.

```rust
fn panner(input:float,pan:float) -> (float,float){
    return (input*pan,input*(1-pan))
}

fn dsp(input:(float,float))->(float,float){
    src = random()*0.2
    res = panner(src,sin(5*now/48000)+1*0.5)
    return res
}
```

This is the breaking change because, 1. input parameter for `dsp` was `time` before v0.2 (this was a temporary solution before `now` was implemented), 2. output type for `dsp` was `float` but now the type for `dsp` should be `(tuple of float)->(tuple of float)`, a function that takes 1 variable with tuple of floats and returns tuple of floats.
Even if you want to process mono, the output type should be a tuple of 1 float.

Some examples were rewritten to match with this language spec.

### Using mimium as C++ library

Dependencies of library headers and frontend(application instance and CLI) were tidied up.
We can now use mimium as C++ Library.
You can import mimium easily by using CMake.
A minimal example is on https://github.com/mimium-org/mimium-libimport-example.

### other changes

- Supported version of LLVM is now 11.
- Code_Of_Conduct.md was added.

## v0.2.0 (2020-12-24)

### Improvements

- Windows build(on MSYS2) is ready. Check GitHub Actions workflow if you want to build.
- `delay(input,delaytime)` primitive function has been added.
  - maximum delay time is currently fixed to 44100 samples.
- (experimental) a simple macro preprocessor has been added.
  - you can now include other source files with `include "otherfile.mmm"` put on a global context.
- Refactored Mid-Level internal representation.

## v0.1.5 (2020-09-28)

### Fixed bugs

- fixed a compile error when if statement contains only a single fcall inside braces(Thanks @t-sin).

### Improvements

- Automatically copies changelog to release body in GitHub actions

### Other

Now new features such as delay primitive function which will be included in v0.2.0 are under development.

## v0.1.4 (2020-09-11)

### Fixed bugs

- fixed compile error with a combination of clang & libstdc++.
- fixed crashes on returning if as expression in function.

## Improvement

- introduced address sanitizer and simple fuzzing test in develop environments.
- memory allocations on user-code are freed on a destructor call of runtime.
  - heap allocations by user-code was not freed in previous versions but it's not a serious problem because a program itself are exited when a destructor of runtime is called. This improvement makes sense mostly for a fuzzing test that iterates compilations many times in same process.

## v0.1.3 (2020-09-09)

### fixed bugs

- fixed unusual crash when if-statement used on linux
- fixed operator precedence of if statement when used as expression

```rust
// mathmatical operators have higher precedence than if or else!
myvar = if(cond) 100+20 else 200*50
```

## v0.1.2 (2020-09-07)

### fixed bugs

- Previous release did not contain llvm generation for if statement. Now if statement/expression works correctly.
- fixed a bug that comment-out which ends with a line break could not be parsed correctly.

### Refactoring

MIR(Mid-Level Representation)-related classes' implementation has been made more simplified.
As like ast classes refined in v0.1.0, data does not have member functions and is initiallized with aggregate initialization.

## v0.1.1 (2020-09-05)

### Fixed Bug

This release mainly fixed a parser.

Now, a specification of **block** , statements inside curly-brackets is similar to Rust.

The block can be treated as just an **expression**, like function call or infix operations, when you put a single expression on last line of statements in block, or put `return` statement. That value becomes the block's value itself.

Thus, all examples below is valid.

```rust
fn test(x,y){
    localvar = x*y+100
    localvar //last line is expression.
}
fn test(x,y){
    localvar = x*y+100
    return localvar //last line is return statement.
}

testvar = { velylocal = 100
            verylocal*2004} * 300 // this is also valid...
```

By this change, `if` statement can be both of an expression and a statement. When the contents of then/else statement do not have return value, it is just treated as like function of `void` type.

## v0.1.0 (2020-08-21)

This release is mostly refactoring of internal processings, especialy AST(Abstract Syntax Tree)-related classes which was written in very early stage of development and is completely different style of implementation compared to newly introduced class such as MIR and Type related classes. A dynamic polymorphism in this compiler development is unified to the way using `std::variant`, not an class inheritance.

The release does neither contains new features nor breaking changes but fixed many instabilities, particularly incorrectness of type inference.

Also, build on Ubuntu has prepared. You can check dependencies from [github action workflow page](https://github.com/mimium-org/mimium/actions/runs/217956579/workflow). Seeking people who can test on windows!

## v0.0.0 (2020-02-15)

first release! no arrays, no structs, no include/modules. This is a "proof of concept" version of mimium.

### known bugs

- Calling same functions that uses `self` more than twice, instantiation of self will not be performed properly. (can avoid this behaviour by defining alias of function)
- in `dsp` function, at least 1 global variable should be used.

### limitations

- `if` can have only a expression, not multiple statements(it's like conditional operator(`(cond)? then_expr : else_expr`) in other languages.)
- array access `[]` can be used only for audio files loaded by using `loadwav(path)`. No boundary checks for array access. You can get a size of the array by `loadwavsize(path)`.
