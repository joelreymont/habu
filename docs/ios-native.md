# Native iOS target

The native device profile is `ios-aarch64` (`aarch64-apple-ios`).
It shares the ARM64 backend and AAPCS64 Darwin calling convention with
macOS, but is a distinct OS and Mach-O platform. Native stripped programs
and a UIKit application bundle now cross-build on Linux. They still need
normal Apple signing and actual device qualification. The target never
emits a macOS image labelled iOS.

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
   `tools/objc-bind.f` emits raw checked FFI signatures for one selected
   class method or instance method or a whole framework's Objective-C
   method declarations (including categories and protocols). Fixed-base
   enums, raw data addresses and object-pointer ABI qualifiers are handled
   without guessing a record's shape. Ambiguous same-level lookup fails.
   It is not a managed API: typed selector/class dispatch, mixed records,
   blocks, ownership and nullability semantics remain work.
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
- The same Linux x86 seed now stages a full current branch compiler.
  Three successive self-builds of 9ab40023 matched byte-for-byte
  (SHA-256 ea63ce1230819529d5a750176b942ed890492385056019e5f5bc490592837932).
  spec-cites and target resolution passed with that compiler. No Mac
  is needed to build the host or generate native ARM64 output.
- The shared Mach-O writer now emits an unsigned iOS device image with
  explicit LC_BUILD_VERSION platform 2, deployment and SDK versions,
  and no macOS Homebrew load paths. The compiler test exercises that
  real writer followed by the macOS writer in the same process.
  A separately decoded image contains the emitted arm64 instructions
  and expected commands; the macOS fixture matches the old writer
  byte-for-byte. This is image-format coverage only: it does not connect
  the device runtime or claim UIKit app acceptance. The native target
  still rejects executable builds until that runtime is connected.

- The device image writer can now place a writable zero-fill DATA
  segment beside the image, using an explicit byte count from the caller.
  The section contains no file bytes, has read/write (not executable)
  protection, and leaves the import GOT and file offset of LINKEDIT
  unchanged. The fixup starts table accounts for the new segment without
  adding a chain for it. A real ARM64 store/load fixture addresses the
  final cell of a 0x6008-byte section using ADRP/ADD. An independent
  decoder checked it at three load slides and the generated image did
  not grow. The same macOS fixture, with a non-empty import table,
  was byte-identical before and after the change. The iOS boot and
  linker still need to select this layout and initialize DATA; zero-fill
  is not a working runtime or a decision to allocate a large static heap.

- Native ARM64 final placement can now rewrite either width of the
  compiler's data address carrier to ADRP/ADD (plus one NOP for the
  three-instruction carrier). Null and cut addresses stay zero, and
  ordinary desktop placement still writes its original absolute value.
  The image writer exposes the final DATA address from the exact text
  extent and import table. The emitted store/load fixture uses both
  carrier widths, a nonzero page offset, and a null carrier; code size
  and following instructions stay unchanged. Actual cross-built
  macOS and Linux ARM64 stripped programs that read and write a variable
  match their preceding-compiler binaries byte-for-byte. The relative
  placement mode is not yet selected by the device target.

### Completing the AOT memory layout

The stripped link knows the final routine-band size after LAYOUT,
and no stripped routine has a dictionary trailer. It now prepares and
serializes its Mach-O DATA runs and relocation list before placing the
routine band, using the existing carrier buffer; the complete byte count
and run/list boundary are available without a second code placement.
A cross-built program storing and loading a variable and printing a
string produced identical macOS and Linux ARM64 images before and after
this change. The device linker must combine the actual tail size with the
aligned BAND-END and the import table to compute its final DATA address.
Data pointers in that copy must be offsets from DATA, marked separately
from code pointers so startup adds the actual appropriate base. The boot
and compiler must agree on the main task's area, its allocation limit and
the separately allocated heap. Do not inherit the desktop's enormous
fixed DATA reservation.

The ARM64 assembler now records DATA references in the existing kernel
object reference table as an offset and a distinct kind, not as code
labels. CUT moves retained pairs and discards removed pairs, and the
final DATA-base pass patches the retained ADRP/ADD instructions without
searching for literals. The device image fixture removes a dead pair
and verifies the final retained instructions address both offset 0 and
a nonzero page offset; a macOS cross-built program remains byte-identical.
The actual kernel main-region sites in habu1.f, habu2.f and crash.f
now use MAIN-ADDRESS, with a DATA offset; it selects the recorded form
for the distinct HB-TARGET-IOS? flag and preserves the desktop literal
emission. The fixed-map desktop startup remains separate. Both desktop
ARM64 cross-builds match byte-for-byte. The device boot selection, high-level
main-region access from foreign threads, DATA layout and OS calls still
need to be connected before the CLI accepts iOS executable builds. For the stripped product, defer/steps/units
trailers are deliberately absent (link-band.f LAY-ONE); the AOT device
path need not implement a dynamic compiler's dictionary trailers.

### Device DATA initialization

The stripped device link now carries the retained DATA extent followed by
main's task area, and uses the exact prepared tail and import table to
resolve the final DATA address. Non-null DATA cells carry offsets and the
existing address-cell DATA tag; code cells retain their text slide. The
device boot's relocation loop distinguishes those forms, and its data
setup selects the zero-fill image segment instead of the desktop fixed
mapping. The OS layout supplies a child's main-region address: a fixed
constant on existing targets, the base published by the device boot and
copied to its task regions on iOS. The device layout's 4 GiB value is only
the encoding range, never a mapping reservation.

The device CLI remains unavailable until its real OS and startup path
is complete, including the SDK/deployment metadata and writer selection,
runtime allocation policy, and supported libc entry points. The target
flags and the initial layout are in source, not a successful device boot.
The desktop variable/string ARM64 cross-built images match the earlier
ones byte-for-byte. The target, linker, spec-cites, task-area and ffi-cabi
native suites pass.

### Device imports

The device kernel's emitted import references are ADRP/LDR pairs, recorded
with their original name-table slot and carried through the kernel object.
Code removal discards the corresponding records. Final placement compacts
only the names kept by reachable code and resolves the pairs at the exact
GOT address, including calls before the main DATA register exists. The
device layout uses that same compact import table to locate DATA. A real
Mach-O fixture removes a dead fork import, retains calloc and free,
checks both uses of a duplicate import and the final two-entry chained
fixups table. Existing desktop ARM64 stripped outputs are byte-identical;
spec-cites, compiler-target-resolve, and linker pass. The iOS libc ABI and
unsupported-operation availability remain to be connected to this path.

### Public libc call seam

The device emitter now has shared native call thunks for the public libc
I/O and memory entry points. They preserve the integer registers and link
register the old low-level callers rely on, handle the Darwin fixed and
variadic call shapes (including pipe's returned pair), normalize C int
or wide results and retrieve errno on failure. Carry is set to the
low-level caller's expected status after the C call. Device exit calls
the public _exit entry. A device operation not yet available emits a
recorded final-link rejection; unused unavailable operations are cut rather
than imported or turned into a runtime stub. Device imports use PC-relative
addresses, including before DATA exists.

A Mach-O fixture checks that two write sites share one thunk, open and
pipe receive separate thunks, and the live table binds write, open, pipe
and __error. A retained forbidden fork reference rejects the link;
a removed one does not bind or reject. Existing ARM64 desktop images
still match byte-for-byte; three focused suites pass. Actual iOS
startup, public signal registration, task/OS platform selection and
Apple execution remain unqualified.

### Native device AOT through hb-build

The native CLI now accepts stripped iOS device programs, requiring the
deployment and SDK versions explicitly in packed Mach-O hexadecimal form:

```sh
bin/hb --load tools/hb-build.f -- --target ios-aarch64 \
  --ios-minos 120000 --ios-sdk 120100 app.f -o app
```

This builds the ARM64 kernel from the device target, then links the app's
code and DATA, using the retained public libc imports and the device
Mach-O writer. The image is unsigned; app packaging and signing are
separate. Engine and REPL device builds are rejected. A program that
reaches fork is rejected rather than importing or emulating it.

The device crash handler uses the public Darwin sigaction structure and
C callback convention, returning through the system's trampoline after
amending the context. The desktop raw handler remains unchanged. The
shared Darwin ABI checks are selected explicitly for macOS and iOS rather
than treating the device as macOS.

The CLI integration fixture builds a real program with a variable, a
string and a declared C call, checks the ARM64 Mach-O header, platform and
version command, zero-fill DATA, retained imports and absence of a
signature, and rejects a reachable fork. This is an actual cross-built
device executable, not an Apple execution result. The runtime's dynamic
DATA growth, aggregate FFI shapes, UIKit lifecycle and Apple device
signing and execution remain to be qualified.

## Rebuild the Linux x86 host from the published seed

Use the trusted ee20201c x86-64 seed and the staged host procedure in
[bootstrap.md](bootstrap.md#staged-hosts). Build these exact revisions
using the previous stage as the host, with the documented engine build
command. The duplicate first stage is deliberate: the new area cell
must be initialized by its own linker before building its consumers.

1. cf4d3f1ff twice (task-area layout and linker).
2. 8ce73c82b (task variable access).
3. 9c2e9deea (lent input type parser).
4. bd437ec27 (keep-call).
5. caa4f4d67 (block-note).
6. 272eea77d (primitive u32 pointee).
7. a5ef2609c (errno-cell).
8. cb3ee78de (strerror-r).
9. 746f5669d (code area bounds).
10. The iOS branch twice and a third time for convergence.

Each stage is stock source from the repository; no checker rule,
primitive, or bootstrap validation was disabled. The standard
spec-cites suite requires the real jj executable and a jj checkout.

Nothing in this branch has been merged or installed. The interactive
on-device evaluator is separate and does not block AOT app delivery.

## UIKit example

The device linker records public system frameworks and dylibs named in
existing `LIBRARY` declarations as `LC_LOAD_DYLIB` commands. libSystem
keeps ordinal 1 for the kernel GOT; no framework version is guessed.
The app still uses Habu's checked FFI for the C/Objective-C calls.

`test/fixtures/ios-hello.f` is a single-scene UIKit application written
entirely in Habu. It registers Objective-C app/scene delegate classes
with checked, statically linked callback entries. The scene creates its
window and root view controller, and centers a label with native
Auto Layout. It creates a button using an actual CGRect, checks the
rectangle round-trip, and a target/action callback changes the label. `test/fixtures/ios-hello.plist` declares the corresponding
UIWindowScene configuration, without a storyboard or an Objective-C shim.

Build the unsigned bundle on Linux, for the selected deployment and SDK
versions (the fixture uses 18.0 and 18.1):

```sh
mkdir -p build/HabuHello.app
bin/hb --load tools/hb-build.f -- --target ios-aarch64 \
  --ios-minos 120000 --ios-sdk 120100 \
  test/fixtures/ios-hello.f -o build/HabuHello.app/HabuHello
mv build/HabuHello.app/HabuHello.map build/HabuHello.map
cp test/fixtures/ios-hello.plist build/HabuHello.app/Info.plist
```

Change the bundle identifier to one belonging to the signing development
team and keep the plist deployment version consistent with the executable.
The result is an unsigned app bundle, not an installable iPhone build.
It needs Apple's normal development provisioning/signing and a real device
launch before execution or rendering can be claimed. The command-line
integration check cross-builds this same application and checks its Mach-O
platform, DATA, public imports, framework commands and Objective-C symbols.

## Homogeneous floating aggregates

The AAPCS64 FFI planner has explicit homogeneous float/double record shapes.
The provisional declaration clauses on this branch are `idx count width
HFA-ARG` (the ^u8 source input) and `count width HFA-RESULT` (the final
^u8 destination). Count is 1–4, width is 4 or 8 bytes. The record occupies
consecutive FP registers or spills whole, with the Apple packed fixed
stack and generic AAPCS64 stack layouts handled separately. The native
return path carries v0–v3 and emits precisely the stores the declared
result occupies. Ordinary scalar and integer-record calls keep their
existing call paths. Variadic HFA and non-ARM64 HFA declarations reject.

`tools/objc-bind.f` follows Clang's record/declaration identities through
typedefs and nested structures and emits these clauses for uniform
float or double fields. It rejects mixed, packed, bit-field or unknown
records instead of guessing. For instance, a UIKit frame method returns
a four-double HFA; its setter takes that HFA at C argument index 2.
The non-layout `ObjCBoxableAttr` on the actual SDK's CGRect does not change
its shape; other unknown layout attributes still fail closed.

### Whole-framework Objective-C declarations

On a host with Clang and public iPhoneOS SDK headers (set SDK to the SDK
root and CLANG to the clang executable), generate raw declarations:

```sh
printf '#import <UIKit/UIKit.h>\n' > /tmp/UIKit.m
"$CLANG" -target arm64-apple-ios18.0 -isysroot "$SDK" -fsyntax-only \
  -fblocks -fobjc-arc -x objective-c -Xclang -ast-dump=json /tmp/UIKit.m > /tmp/UIKit.json
bin/hb --load tools/objc-bind.f -- /tmp/UIKit.json --framework UIKit > /tmp/UIKit-raw.f
```

Use `Foundation` in place of `UIKit` for Foundation. The generator indexes
declarations once, follows Clang's omitted repeated file locations, and
emits only the named public framework's methods, with owner and selector
comments. Every unsupported method appears with a reason. Raw ordinals
are provisional, not stable API names. Object ownership qualifiers do
not change the raw ABI; C data addresses are nullable and not dereferenced
by the bridge. Fixed-base enums use Clang's documented underlying type.
Extern C functions are emitted under their framework's own library, with
the same ABI classifier and return typedefs. Inline/static functions,
variadics, renamed symbols, attributed function types and function/block
pointer results are reported rather than linked to nonexistent or guessed
symbols. Block-valued Objective-C parameters and results are opaque native
addresses; their callback signatures and lifetimes must be supplied explicitly.
General aggregates and enum constants remain unimplemented.

Clang 19.1.7 with iPhoneOS 18.1 public header mirror pinned to
`xybp888/iOS-SDKs@e006ed40fc54e646622695c057bf430cc4babd57`
parsed both umbrella headers. The generator emitted 3,556 of 3,967
Foundation and 7,510 of 8,178 UIKit method declarations (11,066 raw
signatures, not unique public API symbols). Extern C function translation
adds 74 of 141 Foundation and 68 of 100 UIKit declarations. Loading both
generated files
and substituting the generated UIView frame and setFrame: signatures in
the UIKit fixture produced an iOS device Mach-O. The generated
UIApplicationMain and NSArray enumeration declarations also build that same
app. The NSURLSessionWebSocketTask send and receive completion-handler
methods now generate raw declarations; asynchronous callback delivery has
not yet been run. The artifact
has public Foundation and UIKit library dependencies and platform 2.
This is a cross-build, not a signed or device-run app. The SDK mirror is
unofficial; compare with installed Xcode headers when available.

The reference C functions in `test/fixtures/ffi-hfa.c` and the checked
caller in `test/fixtures/ffi-hfa.f` exercise a three-float record, an
entire spilled HFA after seven FP arguments, two four-double arguments
and result, and a scalar FP result. With a native ARM64 Linux toolchain:

```sh
cc -shared -fPIC -O2 test/fixtures/ffi-hfa.c -o build/libhfa.so
bin/hb --load tools/hb-build.f -- --target linux-aarch64   test/fixtures/ffi-hfa.f -o build/ffi-hfa
LD_PRELOAD="$PWD/build/libhfa.so" build/ffi-hfa
```

The Linux-host build qualifies static cross-output, not that execution.
The emitted Apple spill places the byte at SP+0, the three floats at
SP+4 and the next float at SP+16; generic AAPCS64 uses SP+0, SP+8 and
SP+24. Clang 19.1.7 independently emits the same offsets. The Habu
UIKit app exercises the native shape through both setFrame: and frame
and a compiled target/action callback. Signed device execution, HFA
callback inputs/results and Objective-C block binding remain separate
work; do not claim them from this cross-build.

### Capture-free Objective-C blocks

The Apple ARM64 block layout is specified by [Clang's Blocks ABI](https://clang.llvm.org/docs/Block-ABI-Apple.html).
`src/lib/objc-block.f` initializes a global block and descriptor in
caller-owned, process-lifetime storage. Clang's reference fixture
`test/fixtures/ios-block-abi.m` emits a 32-byte literal, flags
`0x50000000`, a 32-byte descriptor with null layout, and an invoke function
whose first argument is the block. `FFI-CB:ENTRY` supplies that invoke
address. The UIKit fixture passes this block to Foundation's
`NSArray enumerateObjectsUsingBlock:` and expects the callback to execute
inside the existing main-thread context. It does not support capturing
blocks or calls from foreign threads: the current FFI callback context
requires a thread with an outstanding outbound call. A cross-build cannot
establish actual iOS block execution.
