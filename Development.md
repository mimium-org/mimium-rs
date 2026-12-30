# Document for Developers

mimium compiler & runtimes are developed with Rust language.

## Prepare Development Environment

On windows, you need to install git and Visual Studio.

On macOS, you need to install XCode from AppStore and execute `xcode-select --install` on the terminal.

### Install Rust with rustup

To install rust language toolchains, follow the instruction of this page.

https://www.rust-lang.org/tools/install

#### Install additional cargo tools.

We uses several additional tools to improve developing experience and automate a deployment process.

You can install them with the command below.

```sh
cargo install clippy cargo-release
```

### Install IDE

Install Visual Studio Code.

https://code.visualstudio.com/

### Clone Repository

```sh
git clone https://github.com/tomoyanonymous/mimium-rs.git
```

Open `mimium-rs.code-workspace` with VSCode. The workspace contains recommended extensions, notification to install them will come up when you open the workspace first time.

- mimium-language(Syntax highlight for mimium language)
- rust-analyzer (Rust Language Server)
- CodeLLDB (Better debugger)
- Even better TOML(Better language support for Cargo.toml)

## Repository structure

- `crates/lib/mimium-lang` the main repository of the development.
- `crates/lib/mimium-test` repository for integration tests. 
- `crates/lib/mimium-web` Wrapper API for webassembly.
- `crates/lib/plugins` Builtin-plugins for mimium
  - `mimium-scheduler` core scheduling functionalities for `@` operator.
  - `mimium-midi` simple rmidi binding
  - `mimium-symphonia` Sampler implememntation using symphonia decoder
  - `mimium-guitools` GUI application tools for `Slider` and `Probe` macro
- `crates/bin/mimium-bintools` Wrapping 3 binary crates to distribute in one folder
 - `crates/bin/mimium-cli` A main frontend of mimium compiler.
 - `crates/bin/mimium-fmt` A code formatter(experimental, not compatible with handling code trivia such as comments)
 - `crates/bin/mimium-language-server` A language server for IDE, compatible with semantic highlighting and error reporting.
- `examples` basic examples of mimium codes.
- `lib` core mimium libraries that will be bundled with main binaries.


## How to Run & Debug

You can run built `mimium-cli` by running `cargo run --bin mimium-cli -- path/to/file.mmm`. Note that you need to be in `crates/bin/mimium-bintools` directory.

Note that the binary with debug configuration is slow, you may hear the glitch noise (because of audio driver underrun). You should try with release build when you are trying to check audio with `--release` option.

You can also debug the binary with LLDB from the debug menu on the left sidebar of VSCode. It has several config options but mostly you use "Debug executable 'mimium-CLI'". You can change target `.mmm` file and optional arguments by modifying the line of `"args": ["mimium-cli/examples/sinewave.mmm"].`.

(Make sure not committing this change.)

You can emit abstract syntax tree (lisp style) with `--emit-ast` option, Mid-level intermediate representation with `--emit-mir`, Bytecodes for VM with `--emit-bytecode`. These are also useful for debugging.


## How to bump release (for the core maintainer)

Merge `dev` branch into `main` on your local repository, and write changelog.

You should write the version at h2 level. It should be reflected on release note on succeeding action.

You can trigger Github Actions Workflow to trigger release manually.

It internally execute `cargo-release`. You have to specify newer version number like `2.0.0-alpha2` as a workflow input.

```sh
cargo release 2.0.0-alpha2 --execute
```

The version should follow SemVer rule and do not require `v` prefix.

Note that this command will modify the version in the root `Cargo.toml` and make a commit and tag for them, and pushes it onto the remote.

Also it internally executes `cargo publish` to upload crates into crate.io, so make sure you have a write permission token to publish. (Set `CRATEIO_TOKEN` for repository secrets.)

For the wasm build, it executes `wasm-pack build --target web`, updates `crates/lib/mimium-web/pkg/package.json` `files` to include `snippets`, and publishes with `npm publish`. It also requires npm publish token. (Set `NPM_PUBLISH_TOKEN` secret.)

If you need to run the wasm package publish manually, use the same sequence as CI:

```sh
wasm-pack build crates/lib/mimium-web --target web
npm pkg set --prefix crates/lib/mimium-web/pkg \
  'files[0]=mimium_web_bg.wasm' \
  'files[1]=mimium_web.js' \
  'files[2]=mimium_web.d.ts' \
  'files[3]=snippets' \
  'files[4]=snippets/**'
npm publish ./crates/lib/mimium-web/pkg --access public
```

If tagged commit is pushed to github, the another workflow is triggered.

The release workflow builds and packages binaries/plugins on GitHub Actions and uploads zip assets directly to GitHub Release.

Do not forget re-merge commits on `main` into `dev` branch after main release is done.

### Third-party licenses

Each release archive contains the license notices of the software linked into the binaries: `THIRD_PARTY_LICENSES.txt` for the crates and `COPYRIGHT-rust-library.html` for the Rust standard library. To generate them locally, run the commands below.

```sh
cargo install cargo-about --version 0.9.3 --locked --features cli
scripts/generate_third_party_licenses.sh aarch64-apple-darwin tmp/licenses
```

`about.toml` lists the accepted licenses, and the CI fails when a dependency has another one. Before accepting a new license, check that it allows distributing statically linked binaries under MPL-2.0. In particular, avoid GPL and LGPL. When a crate bundles material under a different license, such as fonts or C sources, add a `clarify` section for it.

## Versioning Strategy

We generally follow the rules of [Semantic Versioning](https://semver.org/), but for software such as compilers, it is unclear whether a major update should be performed when destructive changes are included in the **language specification (syntax or semantics)** or when they are included in the **public API of the software toolchain (compiler and runtime)**. In mimium, minor upgrades may currently include changes that break compatibility with the software's public API. This is because there are still few use cases where this toolchain is integrated into other systems.