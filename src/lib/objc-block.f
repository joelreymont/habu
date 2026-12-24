\ objc-block.f - Apple Objective-C blocks with scalar captures on ARM64.
\ https://clang.llvm.org/docs/Block-ABI-Apple.html
\ Storage is caller-owned and must remain at a fixed address for process
\ lifetime, as must the signature and registered native callback. Initialize
\ once, before publishing; a global block's copies may outlive its caller.
\ The callback receives the block itself as C argument zero. The binding and
\ thread constraints of FFI-CB:ENTRY apply; no foreign-thread delivery is
\ implied. Scalar-only captures may be copied into an owned heap block;
\ no object/byref capture or foreign-thread callback support is implied.
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/string.f
require src/lib/error.f

HB-TARGET-ARM64? HB-TARGET-IOS? HB-TARGET-MACOS? or and ?TARGET

package OBJC-BLOCK
public

32 constant BLOCK-BYTES
32 constant DESCRIPTOR-BYTES
40 constant CELL-BLOCK-BYTES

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
LIBRARY /usr/lib/libSystem.B.dylib
FUNCTION: COPY-BLOCK _Block_copy ( n -- n ) ;FUNCTION
FUNCTION: RELEASE _Block_release ( n -- ) ;FUNCTION
private
CAST: >BLOCK ( n -- ^u8 )
public

\ A scalar capture uses Clang's 40-byte literal and extended empty layout.
\ Initialize a descriptor once; it and its signature must outlive all copies.
: INIT-CELL-DESCRIPTOR ( ^u8 ^u8 -- )
   {: signature:^ descriptor:^ :}
   0 descriptor LE:U64!
   CELL-BLOCK-BYTES descriptor 8 + LE:U64!
   signature FFI:>CELL descriptor 16 + LE:U64!
   s\" \z" STR:DATA FFI:>CELL descriptor 24 + LE:U64! ;

\ The caller owns the returned copy and releases it after handing it off.
\ scratch may be reused immediately after the copy. The captured cell is a
\ scalar, not an owned object; use an immutable generation number.
: COPY-CELL ( n n ^u8 ^u8 -- n )
   {: invoke:n value:n descriptor:^ scratch:^ :}
   -2 s\" _NSConcreteStackBlock\z" STR:DATA FFI:DLSYM {: isa:n :}
   isa 0= if E-FFI-DLSYM throw then
   isa scratch LE:U64!
   $c0000000 scratch 8 + LE:U32!
   0 scratch 12 + LE:U32!
   invoke scratch 16 + LE:U64!
   descriptor FFI:>CELL scratch 24 + LE:U64!
   value scratch 32 + LE:U64!
   scratch FFI:>CELL COPY-BLOCK ;

: CELL@ ( n -- n ) >BLOCK 32 + LE:U64@ ;

host
;package
