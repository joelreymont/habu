\ heap.f - the heap: the running region's BLOCK-HEAP as an allocator, so what a
\ task took and freed goes back to the system when it ends, on Linux a large
\ block as it is freed, but for the 1 MiB regions that hold a block it left
\ another task, of which Linux gets back the free pages. On macOS it is libc's
\ calloc, realloc and free, the engine's primitives.
\ STORAGE CLASS. PROCESS-WIDE: two records, ALLOCATOR's and WIPING's over it,
\ filled at load and only read after, so tasks share them; CALLER-OWNED: the
\ caller frees each block it takes.

require src/lib/error.f
require src/lib/span.f
require src/lib/allocator.f
HB-TARGET-MACOS? 0= [if] require src/core/block-heap.f [then]

package HEAP
private

HB-TARGET-MACOS? [if]
: ALLOC-BYTES ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   1 len calloc MATCH nullable
      none OF len s" a heap block" REJECTION:MAP-PASS ENDOF
      some OF ENDOF
   ;MATCH ;


\ A failed realloc leaves the block as it was; the bytes it adds may be dirty.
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

HB-TARGET-MACOS? 0= [if]
EXPORT BLOCK-HEAP:RESIZE

: ALLOC-BYTES ( ^u8 n -- ^u8 ) {: st:^ len:n :} len BLOCK-HEAP:TAKE ;


: RESIZE-BYTES ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ p:^ old:n new:n :} p old new RESIZE ;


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
