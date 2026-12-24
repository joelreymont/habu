\ objc-block.f - Apple Objective-C blocks on ARM64.
\ https://clang.llvm.org/docs/Block-ABI-Apple.html
\ Storage is caller-owned and must remain at a fixed address for process
\ lifetime, as must the signature and registered native callback. Initialize
\ once, before publishing; a global block's copies may outlive its caller.
\ The callback receives the block itself as C argument zero. The binding and
\ thread constraints of FFI-CB:ENTRY apply; no foreign-thread delivery is
\ implied. Scalar-only captures may be copied into an owned heap block;
\ Native no-op and one-object forwarding entries never enter Habu.
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/le.f
require src/lib/string.f
require src/lib/error.f

HB-TARGET-ARM64? HB-TARGET-IOS? HB-TARGET-MACOS? or and ?TARGET

package OBJC-BLOCK
public

32 constant BLOCK-BYTES
32 constant DESCRIPTOR-BYTES
40 constant CELL-BLOCK-BYTES
72 constant OBJECT-BLOCK-BYTES
48 constant OBJECT-DESCRIPTOR-BYTES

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

private
CALLBACK: NATIVE-NOOP ( n n -- ) 0 NATIVE-BLOCK ;CALLBACK
CALLBACK: NATIVE-FORWARD ( n n n -- ) 1 NATIVE-BLOCK ;CALLBACK
CALLBACK: NATIVE-COPY ( n n -- ) 2 NATIVE-BLOCK ;CALLBACK
CALLBACK: NATIVE-DISPOSE ( n -- ) 3 NATIVE-BLOCK ;CALLBACK
public

\ These fixed entries use the native C ABI and no Habu task state. The
\ no-op accepts a scalar completion value and intentionally discards it.
: INIT-NOOP ( ^u8 ^u8 ^u8 -- n )
   {: signature:^ descriptor:^ block:^ :}
   NATIVE-NOOP-ENTRY signature descriptor block INIT-GLOBAL ;

\ The forwarding block retains one ObjC target and tail-calls its selector
\ with the first object argument. The second block argument is not used.
\ Both descriptor and signature must outlive all block copies.
: INIT-OBJECT-DESCRIPTOR ( ^u8 ^u8 -- )
   {: signature:^ descriptor:^ :}
   0 descriptor LE:U64!
   OBJECT-BLOCK-BYTES descriptor 8 + LE:U64!
   NATIVE-COPY-ENTRY descriptor 16 + LE:U64!
   NATIVE-DISPOSE-ENTRY descriptor 24 + LE:U64!
   signature FFI:>CELL descriptor 32 + LE:U64!
   \ Clang extended layout: one strong capture, remaining cells unretained.
   $100 descriptor 40 + LE:U64! ;

private
: RESOLVE ( ^u8 -- n )
   -2 swap FFI:DLSYM dup 0= if E-FFI-DLSYM throw then ;
public

\ Caller owns the returned block and may immediately reuse scratch.
\ The native copy/dispose functions manage the retained target. The three
\ function-address cells and selector are plain scalars, not objects.
: COPY-OBJECT-FORWARD ( n n ^u8 ^u8 -- n )
   {: object:n selector:n descriptor:^ scratch:^ :}
   s\" _NSConcreteStackBlock\z" STR:DATA RESOLVE scratch LE:U64!
   $c2000000 scratch 8 + LE:U32!
   0 scratch 12 + LE:U32!
   NATIVE-FORWARD-ENTRY scratch 16 + LE:U64!
   descriptor FFI:>CELL scratch 24 + LE:U64!
   object scratch 32 + LE:U64!
   selector scratch 40 + LE:U64!
   s\" objc_msgSend\z" STR:DATA RESOLVE scratch 48 + LE:U64!
   s\" _Block_object_assign\z" STR:DATA RESOLVE scratch 56 + LE:U64!
   s\" _Block_object_dispose\z" STR:DATA RESOLVE scratch 64 + LE:U64!
   scratch FFI:>CELL COPY-BLOCK ;
host
;package
