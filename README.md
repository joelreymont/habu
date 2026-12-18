# Habu — Checked Forth

Habu is a self-hosted Forth with a static stack-effect checker. Every checked
word declares the values it consumes and produces, and the checker verifies that
the implementation matches that contract before the word can run.

```forth
: SQUARE ( i64 -- i64 ) dup * ;   \ accepted
: BAD    ( i64 -- i64 ) dup ;     \ rejected: leaves an extra i64
```

The native `bin/hb` engine provides the REPL, checker, ARM64 JIT and AOT
compiler, debugger, profiler, source loader, and image builder.

Loom, the ML framework and model-CAD layer formerly kept in this tree, now lives
in the sibling [`loom`](../loom/README.md) repository, together with the PTX
backend, the checked GPU-kernel vocabulary and the CUDA driver bindings. Loom
depends on Habu. Habu's language, compiler, runtime, standard libraries, numeric
types and FFI remain here, including the substrate the moved code still needs:
the GPU type families and barrier hooks in the checker, the PTX target row in
the compiler, and the PTX error codes in `src/lib/error.f`.

## Quick start

Report the engine's semantic version and the source commit embedded at build
time with `bin/hb --version`. The commit comes from the source checkout's Git
HEAD, or the source tree's `REVISION` file when built without Git metadata.
Unversioned source reports `unknown` for the commit. Local edits do not change
the checkout's Git commit.
`bin/hb --sources` prints the SHA-256 digest of the source files the engine
was built from, then one line per file: its SHA-256 and its path under the
source tree. Local edits change the digest; a commit or rebase over identical
files does not.

Start the checked REPL:

```sh
bin/hb
```

Load a source file or run the native suite from the repository root:

```sh
bin/hb --load path/to/program.f
bin/hb --load test/run.f
```

The deliberate crash tests run in CI (`CI=true`) or on request with
`bin/hb --load test/run.f -- memory-fault`. Routine local runs skip them.

Build a source file into a WebAssembly module whose `run` export calls its
global word `MAIN`; `bun test/wasm/run.mjs program.wasm` runs it. The build
compiles the libraries the source requires for Wasm, as a program build does
for any target. The design is in [docs/xcomp.md](docs/xcomp.md#wasm), "Wasm":

```sh
bin/hb --load tools/hb-build.f -- --target wasm path/to/program.f -o program.wasm
```

If `bin/hb` is missing or broken, read the current recovery status and procedure
in [docs/bootstrap.md](docs/bootstrap.md). The build recipes live in
[`skills/habu-build/SKILL.md`](skills/habu-build/SKILL.md), and the test suite
in [`test/AGENTS.md`](test/AGENTS.md).


## Dependencies

The `hb` compiler and REPL need a supported host and its normal system
runtime. To rebuild Habu from source, start with a trusted `hb` for your
host, as described in [Bootstrap](docs/bootstrap.md#recovery). PostgreSQL,
HarfBuzz, and mbedTLS are **not** prerequisites for running the compiler
or REPL. Native libraries are loaded by the features that use them.

The **full native suite** exercises optional libraries and host features
as well as the compiler:

- **Database:** PostgreSQL 18 or newer, libpq 17 or newer, and the
  dedicated `habu-test` service described in the bootstrap requirements.
- **Fonts and document rendering:** HarfBuzz 14.2 or newer with
  HarfBuzz Vector for shaping and glyph outlines; the rendering checks
  also use the documented fonts, image libraries and PDF tools.
- **Network and HTML:** mbedTLS 4 and OpenSSL for the TLS/HTTP fixtures,
  curl-impersonate for the Linux curl tests, and libxml2 for HTML.
- **Host tools:** the applicable tests use `jj`, a C compiler, `socat`,
  Chrome, Bun, and `wasm-tools`. Some Linux tests also need working PTYs,
  local sockets, and the D-Bus/keyring tools.

See [the full test prerequisites](docs/bootstrap.md#requirements) for
versions, platform-specific setup, and shared-library names. To exercise a
particular feature, run its named tests as described in
[the test guide](test/AGENTS.md).

## What the checker covers

Checked definitions use ordinary Forth with typed stack comments. The checker
supports concrete and nominal types, row-polymorphic effects, quotations,
locals, control flow, loops, recursion, return-stack effects, packages, and
algebraic data types. Explicit `TRUSTED:` and `TRUST` sites mark the small set of
compiler or runtime boundaries the checker cannot express directly.

## Repository layout

```text
src/core/         checker, type families, source loading, core words
src/compiler/     compiler policy and shared compiler support
src/arch/arm64/   ARM64 assembler and native code generation
src/habu/         native engine, JIT, AOT, debugger, profiler, image tools
src/os/           Linux and macOS target seams
src/lib/          checked standard, numeric, FFI, and runtime libraries
tools/            build, lint, inspection, and backend smoke tools
test/             native Habu suite and focused compiler/runtime tests
docs/             language, compiler, runtime, and backend documentation
skills/           operational recipes
```

Everything PTX and GPU lives in the sibling Loom repository: the emitter, the
typed kernel vocabulary, the CUDA bindings, application kernel producers,
benchmarking, autotuning, device goldens and the ML expression IR. Loom's README
documents native scoped-root loading against Habu's shared libraries.

## Documentation

- [`docs/forth-card.md`](docs/forth-card.md) — the language on one card.
- [`docs/forth.md`](docs/forth.md) — Forth conventions and checker rules.
- [`docs/design.md`](docs/design.md) — why the type system and language are shaped as they are.
- [`docs/architecture.md`](docs/architecture.md) — the parts Habu is made of and their rules.
- [`docs/compilation.md`](docs/compilation.md) — from source to native code and an image.
- [`docs/xcomp.md`](docs/xcomp.md) — cross-compilation, targets and porting.
- [`docs/bootstrap.md`](docs/bootstrap.md) — bootstrap and self-hosting.
- [`docs/debugging.md`](docs/debugging.md) — debugger and inspection tools.
- [`docs/swiftforth.md`](docs/swiftforth.md) — SwiftForth's reference manual, restated for comparison.

Each library module's header states its contract and storage class.

## License

Licensed under either of [Apache License, Version 2.0](LICENSE-APACHE) or
[MIT license](LICENSE-MIT) at your option. The Unicode data in
[`data/unicode/`](data/unicode/16.0.0/LICENSE.txt), the CLDR collation data in
[`data/cldr/`](data/cldr/46.0/LICENSE.txt) and the Encoding Standard data in
[`data/encoding/`](data/encoding/LICENSE) each keep their own licence.

Unless you explicitly state otherwise, any contribution intentionally submitted
for inclusion in Habu by you, as defined in the Apache-2.0 license, shall be
dual licensed as above, without any additional terms or conditions.
