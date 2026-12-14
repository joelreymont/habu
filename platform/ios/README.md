# Habu on iOS: bundled checked programs

This milestone executes a real Habu program in a native UIKit app. On the
build host, the existing checked Habu compiler emits an import-free core
Wasm module. WABT's `wasm2c` translates it ahead of time. Apple's compiler
then links the generated C, its small memory runtime, and the UIKit host
into normal native app code. The Wasm file is not included in the app. There
is no WebKit, VM, JIT, executable heap, private entitlement, or subprocess
on the phone. The module's linear memory uses allocation and bounds
checks, not runtime signal handlers for memory accesses.

## First build on an Apple silicon Mac

1. Install full **Xcode** with an iOS simulator SDK and make it the active
   developer directory. For Duo-specific full-screen simulator testing,
   use Xcode/iOS SDK 27.1 or later. Command Line Tools alone are insufficient.
2. Install WABT (`brew install wabt` if using Homebrew) and make a trusted
   arm64 macOS `hb` available. See [bootstrap](../../docs/bootstrap.md).
   `HABU_HB` can point to the executable; the default is the checkout's
   `bin/hb`. A remote build host can prepare this executable via
   `hb --load tools/hb-build.f -- --engine --target macos-aarch64 -o /absolute/path/hb-macos`;
   verify its receipt and run it on the Mac before using it as the build tool.
3. In this checkout, run:

   ```sh
   HABU_HB=/absolute/path/to/hb platform/ios/build-app.sh
   ```

   Then open `platform/ios/Habu.xcodeproj`, select your development team,
   choose the connected Duo, and Run. Use an available app identifier if
   Xcode reports a conflict. The app should show `6 factorial = 720` and
   `64-bit cells: 1099511627776`. Nothing needs to be signed or provisioned
   to run the host smoke test below.

To bundle another checked program, run `platform/ios/build-aot.sh
platform/ios/generated path/to/program.f` from the repo root and rebuild
in Xcode. The entry is `MAIN ( -- )`. Only programs supported by Habu's
current standalone Wasm profile are eligible. The on-device host currently
displays output only. Install inputs are prepared before Xcode; rerun the
generation command when the Habu source changes.

## Host check and next milestone

```sh
HABU_HB=/absolute/path/to/hb WABT_PREFIX=/path/to/wabt platform/ios/test-aot.sh
```

This builds from Habu source using the normal build entry, then runs the
same generated native program and runner used by the iOS app. It verifies
native execution on the build host, not Apple SDK linking, signing or
installation.

This is not a REPL, source evaluator, or native Darwin engine port.
The existing self-hosted interpreter consumes its native compiler's
runtime-published code, and the macOS image/runtime has macOS-specific
loader and process assumptions. It cannot just be relabelled iOS. A
non-JIT interactive engine needs existing parsing and static checking
separated from native publication, with a data-only execution backend for
new words. First prove that path with the same source and effects next to
the desktop evaluator, including rejection and exception behavior, before
exposing a writable REPL. Do not treat compilation of the bundled sample
as evidence for interactive Habu.

The interactive frontend is the same `INTERPRETER:REPL-WITH` loop used
by the desktop console. A native host supplies a line reader on the
engine thread; the real engine, not the app, owns input history for error
locations, the dictionary, stack, unfinished definitions, and recovery.
`HABU_HB=/absolute/path/to/hb platform/ios/test-repl-host.sh` builds a
desktop engine, drives that loop without a terminal, and runs the normal
PTY regression. That check does not enable source execution in the iOS
app.

For a JIT development backend, [Apple's porting guide](https://developer.apple.com/documentation/Apple-Silicon/porting-just-in-time-compilers-to-apple-silicon)
describes JIT memory and allowlisted writes. Do not assume the macOS
Hardened Runtime entitlement is available in an iOS signing profile, that
ordinary debug signing grants a standalone JIT, or that the Mac runtime's
code-publishing implementation works unchanged on a stock phone.
