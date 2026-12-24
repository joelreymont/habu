\ objc-block.f - capture-free Apple Objective-C blocks on ARM64.
\ https://clang.llvm.org/docs/Block-ABI-Apple.html
\ Storage is caller-owned and must remain at a fixed address for process
\ lifetime, as must the signature and registered native callback. Initialize
\ once, before publishing; a global block's copies may outlive its caller.
\ The callback receives the block itself as C argument zero. The binding and
\ thread constraints of FFI-CB:ENTRY apply; no foreign-thread delivery is
\ implied. This does not construct capturing or heap blocks.
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/string.f
require src/lib/error.f

HB-TARGET-ARM64? HB-TARGET-IOS? HB-TARGET-MACOS? or and ?TARGET

package OBJC-BLOCK
public

32 constant BLOCK-BYTES
32 constant DESCRIPTOR-BYTES

\ Clang's ARM64 global-block descriptor includes a null layout pointer.
\ The signature is the caller's NUL-terminated Objective-C type encoding.
target
: INIT-GLOBAL ( n ^u8 ^u8 ^u8 -- n )
   {: invoke:n signature:^ descriptor:^ block:^ :}
   -2 s\" _NSConcreteGlobalBlock\z" STR:DATA FFI:DLSYM {: isa:n :}
   isa 0= if E-FFI-DLSYM throw then
   0 descriptor LE:U64!
   BLOCK-BYTES descriptor 8 + LE:U64!
   signature FFI:>CELL descriptor 16 + LE:U64!
   0 descriptor 24 + LE:U64!
   isa block LE:U64!
   $50000000 block 8 + LE:U32!
   0 block 12 + LE:U32!
   invoke block 16 + LE:U64!
   descriptor FFI:>CELL block 24 + LE:U64!
   block FFI:>CELL ;
host
;package
