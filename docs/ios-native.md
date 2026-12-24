# Native iOS target

The native device profile is `ios-aarch64` (`aarch64-apple-ios`).
It shares the ARM64 backend and AAPCS64 Darwin calling convention with
macOS, but is a distinct OS and Mach-O platform. The profile is not yet
an application builder: the native binding rejects it until the iOS
runtime and image writer are connected. It must never emit a macOS
image labelled iOS.

## Implementation order

1. Build a normal iOS ARM64 AOT executable from checked Habu, using the
   existing ARM64 emitter and Mach-O/link machinery where applicable.
   The iOS runtime must not inherit unsupported macOS process, JIT,
   fixed-address/memory-reservation or Homebrew assumptions. Use the
   documented iOS process and framework APIs. Produce a real iOS device
   platform load command, bundle, and standard signing integration.
2. Extend the existing typed FFI, not a second foreign-call mechanism.
   The current size-based record clauses explicitly exclude homogeneous
   floating-point/vector aggregates. CoreGraphics records such as
   CGPoint and CGRect are HFA values on Apple arm64. Clang's device
   ABI puts an HFA of four doubles in d0–d3, or spills the whole value
   when fewer than four FP registers remain (subsequent FP arguments
   also spill). Return classification is independent of record size.
   Extend the existing argument planner and return staging with record
   shape, and check it with compiler-built functions; preserve ordinary
   scalar and record calls. No extra work on the ordinary call path.
3. Generate bindings from public Apple SDK declarations via Clang's AST.
   `tools/objc-bind.f` implements the initial raw scalar/object-pointer
   signature extraction for a selected class method or instance method.
   Inherited and category declarations, forward declarations, nullable
   and protocol-qualified object pointers, and lightweight generic object
   pointers now resolve to raw signatures. Ambiguous same-level methods
   fail without emitting a signature. It is not yet a public managed API:
   selectors/classes, protocol-declared methods, record shapes, ownership
   and nullability semantics still need binding. Do not
   silently substitute a guessed ABI for an unsupported signature.
4. Use Objective-C ownership, autorelease pools, and compiled callbacks
   for delegates, target/action, subclasses and blocks. Native UIKit
   calls stay on the main thread. Reuse the same bridge in AppKit.
   Public Habu word names are subject to Joel's review.
5. Acceptance is one native Habu UIKit app built with Xcode, signed
   normally, installed and run on a real iPhone/iPad: create a window,
   display a label, lay out a control using a rectangle, handle a tap
   via Habu, change the label, and exercise object lifetime. Simulator
   platform output is distinct from the device output. No Swift, Wasm,
   wasm2c, or handwritten wrapper per widget.

## Initial checks

- Native target contract was compiled in the x86-64 engine's latest
  available published seed revision, ee20201c, with this exact target
  model change. `test/compiler/target-resolve.f` passes, including iOS
  aliases, OS identity and ABI. Trying the not-yet-connected target
  rejects with E-UNSUPPORTED-TARGET and creates no executable.
- Clang 19.1.7 produced a real `arm64-apple-ios17.0` AST from
  `test/fixtures/objc-bind.h`. Eight scalar/object declarations
  generated correctly; six unsupported or absent declarations failed
  without emitting a partial declaration. Integer and FP declarations
  generated from the AST called the same dispatch symbol through
  the existing Habu FFI on a Linux x86-64 native fixture.
- Expanded the same real Clang iOS AST fixture: 17 successful raw
  declarations, including inherited class/instance methods, categories,
  forward declarations, direct overrides, nullable and qualified object
  pointers; seven rejected unsupported, absent or ambiguous declarations.
  All rejections emitted zero declaration bytes. This does not exercise
  ownership or records.
- The Apple lane can use the same normal Xcode link and platform inspection
  as Kaji's known device/simulator builds. An unsigned link, a simulator run
  and signed device execution are different checks; do not claim one from
  another. An ARM64 macOS executable is not a valid iOS device executable.
- These are compiler and FFI checks, not an iOS app result. The full
  current-master engine build was unavailable on the cloud x86 host
  because the published x86 seed predates current engine definitions.
  The documented staged-host route also stops at earlier checker changes:
  caa4f4d67 requires keep-call, and its introducing revision bd437ec27
  requires the &^u8 signature type absent from ee20201c. The same seed
  cannot load spec-cites (unknown &^VEC:vector); no full suite pass is
  claimed. Use a current
  working native hb rather than weakening the checker or shipping
  untested linker changes. The Apple SDK/link/sign/run check requires
  a Mac with Xcode.

Nothing in this branch has been merged or installed. The interactive
on-device evaluator is separate and does not block AOT app delivery.
