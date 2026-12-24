\ heap.f - the heap: libc's calloc, realloc and free, the engine's primitives,
\ as an allocator, so a container made with ALLOCATOR runs on the system
\ allocator. Wasm and Windows have no libc: there the core's BLOCK-HEAP does.
\ STORAGE CLASS. PROCESS-WIDE: two records, ALLOCATOR's and WIPING's over it,
\ filled at load and only read after, so tasks share them; CALLER-OWNED: the
\ caller frees each block it takes.

require src/lib/error.f
require src/lib/span.f
require src/lib/allocator.f
HB-TARGET-WASM? HB-TARGET-WINDOWS? or [if] require src/core/block-heap.f [then]

package HEAP
private

HB-TARGET-LINUX? HB-TARGET-MACOS? HB-TARGET-IOS? or or [if]
: ALLOC-BYTES ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   1 len calloc MATCH nullable
      none OF len s" a heap block" REJECTION:MAP-PASS ENDOF
      some OF ENDOF
   ;MATCH ;


\ A failed realloc leaves the block as it was.
: RESIZE-BYTES ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ block:^ old:n new:n :}
   block new realloc MATCH nullable
      none OF new s" a heap block" REJECTION:MAP-PASS ENDOF
      some OF ENDOF
   ;MATCH {: moved:^ :}
   new old > if 0 moved old + new old - SPAN:MAKE SPAN:FILL then
   moved ;


: FREE-BYTES ( ^u8 ^u8 -- ) {: st:^ p:^ :} p free ;
[then]

HB-TARGET-WASM? HB-TARGET-WINDOWS? or [if]
: ALLOC-BYTES ( ^u8 n -- ^u8 ) {: st:^ len:n :} len BLOCK-HEAP:TAKE ;


\ A block that cannot grow where it lies moves; a rejected take leaves it as it
\ was.
: RESIZE-BYTES ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ p:^ old:n new:n :}
   p old new BLOCK-HEAP:REFIT if p exit then
   new BLOCK-HEAP:TAKE {: moved:^ :}
   p moved old new min BYTE-COPY
   p BLOCK-HEAP:FREE
   moved ;


: FREE-BYTES ( ^u8 ^u8 -- ) {: st:^ p:^ :} p BLOCK-HEAP:FREE ;
[then]

TYPED-VARIABLE RECORD ALLOC:allocator
TYPED-VARIABLE WIPED ALLOC:allocator

: FILL ( -- )
   RECORD BYTE-VIEW [: ALLOC-BYTES ;] [: RESIZE-BYTES ;] [: FREE-BYTES ;]
   RECORD ALLOC:INIT
   RECORD WIPED ALLOC:WIPING ;

FILL

public

: ALLOCATOR ( -- ^ALLOC:allocator ) RECORD ;

\ The heap under ALLOC:WIPING, for bytes no freed block may keep a copy of.
: WIPING ( -- ^ALLOC:allocator ) WIPED ;

seal-package
;package
