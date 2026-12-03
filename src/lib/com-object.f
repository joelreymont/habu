\ com-object.f - COM objects implemented in Habu, package COM. An object is
\ one heap block, `this` to its callbacks: an `instance`, then the IIDs it
\ answers besides IUnknown. COM calls an object made in a single-threaded
\ apartment only on that apartment's thread, inside a foreign call the thread
\ made: the count is a plain cell, and the IUnknown entries every apartment's
\ objects share bind to the calling thread. The Release that takes the count
\ to 0 frees the block, whoever makes it.
\ STORAGE CLASS. CALLER-OWNED: each object's block, freed by its last
\ Release.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/com.f
require src/lib/allocator.f
require src/lib/arena.f
require src/lib/ffi-abi.f
require src/lib/ffi-callback.f
require src/lib/heap.f
require src/lib/string.f
require src/lib/task.f

package COM
private

$80004003 constant E-POINTER
$8000FFFF constant E-UNEXPECTED
16 constant IID-BYTES

GUID: IUNKNOWN {00000000-0000-0000-c000-000000000046}

\ `vtable` stays first: COM reads it at offset 0.
STRUCTURE instance DERIVE addr
   FIELD vtable n
   FIELD refs n
   FIELD data n
   FIELD count n
;STRUCTURE

CAST: N>INSTANCE ( n -- ^instance )
CAST: N>UNKNOWN ( n -- unknown )

: IID-AT ( ^instance n -- str )
   IID-BYTES * swap BYTE-VIEW INSTANCE-BYTES + + IID-BYTES >str ;

: ANSWERS? ( ^instance ^u8 -- bool )
   {: o:^ riid:^ :}
   riid IID-BYTES >str {: want:str :}
   want IUNKNOWN IID-BYTES >str STR:=
   o INSTANCE-COUNT @ 0 ?do want o i IID-AT STR:= or loop ;

: ANSWER-QUERY ( n ^u8 ^u8 -- n )
   {: this:n riid:^ out:^ :}
   out NULL-PTR = if E-POINTER exit then
   this N>INSTANCE {: o:^ :}
   o riid ANSWERS? 0= if 0 out CELL-VIEW ! E-NOINTERFACE exit then
   this out CELL-VIEW !
   1 o INSTANCE-REFS +!
   0 ;

: ADD-REF ( n -- n )
   N>INSTANCE INSTANCE-REFS {: refs:^ :}
   refs @ 1+ dup refs ! ;

: DROP-REF ( n -- n )
   N>INSTANCE {: o:^ :}
   o INSTANCE-REFS @ 1- {: left:n :}
   left o INSTANCE-REFS !
   left 0= if
      HEAP:ALLOCATOR o BYTE-VIEW ALLOC:FREE
   then
   left ;

CALLBACK: ON-QUERY ( n ^u8 ^u8 -- u32 ) E-UNEXPECTED FALLBACK ;CALLBACK
CALLBACK: ON-ADDREF ( n -- u32 ) 0 FALLBACK ;CALLBACK
CALLBACK: ON-RELEASE ( n -- u32 ) 0 FALLBACK ;CALLBACK

' ANSWER-QUERY ON-QUERY-BODY !
' ADD-REF ON-ADDREF-BODY !
' DROP-REF ON-RELEASE-BODY !

: ENTRY! ( FFI-CB:callback ^u8 n -- )
   {: cb vtbl:^ k:n :}
   cb TASK:CALLER-CONTEXT FFI-CB:ENTRY  vtbl k cells + CELL-VIEW ! ;

public

\ Binds IUnknown's three entries into a vtable's first slots; the caller binds
\ and stores the rest.
: UNKNOWN-ENTRIES ( ^u8 -- )
   {: vtbl:^ :}
   ON-QUERY vtbl 0 ENTRY!
   ON-ADDREF vtbl 1 ENTRY!
   ON-RELEASE vtbl 2 ENTRY! ;

\ An object answering IUnknown and the n IIDs at the second address, which it
\ copies; the arena holds its first reference, the vtable must outlive its last.
: OBJECT ( ^ARENA:arena ^u8 ^u8 n -- unknown )
   {: a:^ vtbl:^ iids:^ k:n :}
   HEAP:ALLOCATOR INSTANCE-BYTES k IID-BYTES * + ALLOC:BYTES drop {: p:^ :}
   p FFI:>CELL N>INSTANCE {: o:^ :}
   vtbl FFI:>CELL o INSTANCE-VTABLE !
   1 o INSTANCE-REFS !
   k o INSTANCE-COUNT !
   iids p INSTANCE-BYTES + k IID-BYTES * BYTE-COPY
   a p FFI:>CELL N>UNKNOWN OWN ;

\ The data cell of the object whose `this` a callback receives.
: OBJECT-DATA ( n -- ^n ) N>INSTANCE INSTANCE-DATA ;

;package
