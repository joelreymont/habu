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

HB-TARGET-LINUX? HB-TARGET-MACOS? or [if]
: ALLOC-BYTES ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   1 len calloc MATCH nullable
      none OF len s" a heap block" REJECTION:MAP-PASS ENDOF
      some OF ENDOF
   ;MATCH ;


[then]

HB-TARGET-LINUX? [if]
EXPORT BOOT:page-bytes
4 constant MADV-DONTNEED    \ Linux's, include/uapi/asm-generic/mman-common.h
64 constant ASK-PAGES       \ the most pages one HEAP mincore call answers

\ glibc's mmap threshold: glibc maps a block this long on its own, so a tail
\ this long may be fresh pages.
128 1024 * constant MADVISE-MIN


: ZERO ( ^u8 n -- ) {: p:^ len:n :} 0 p len SPAN:MAKE SPAN:FILL ;


\ Drops len bytes of whole pages at p, none resident, so each reads zero; a
\ failed madvise leaves them to the fill.
: DROP-PAGES ( ^u8 n -- )
   {: p:^ len:n :}
   p len MADV-DONTNEED madvise 0<> if p len ZERO then ;


\ Whether bits, mincore's answer, has page i resident.
: RESIDENT? ( n n -- bool ) rshift 1 and 0<> ;


\ The page past the run from page i, below count, of pages resident as i is.
: RUN-END ( n n n -- n )
   {: bits:n i:n count:n :}
   bits i rshift  bits i RESIDENT? if invert then
   trailing-zeros i +  count min ;


\ Zeroes the run of pages from page i of the count at p, by bits, and answers
\ the page past it.
: ZERO-RUN ( n ^u8 n n n -- n )
   {: i:n p:^ bits:n count:n page:n :}
   bits i count RUN-END {: end:n :}
   p i page * +  end i - page *
   bits i RESIDENT? if ZERO else DROP-PAGES then  end ;


\ Zeroes p's whole pages from offset at, at most ASK-PAGES before hi, as one
\ mincore call decides (a failed one fills them), answering the offset past.
: ZERO-ASK ( n ^u8 n n -- n )
   {: at:n p:^ hi:n page:n :}
   hi at - page / ASK-PAGES min {: count:n :}
   p at + {: q:^ :}
   q count page * mincore {: bits:n :}
   0 begin dup count < while q bits count page ZERO-RUN repeat drop
   at count page * + ;


: ZERO-PAGES ( ^u8 n n n -- )
   {: p:^ lo:n hi:n page:n :}
   lo begin dup hi < while p hi page ZERO-ASK repeat drop ;


\ Zeroes p's bytes old..new-1, which realloc may leave dirty; of a tail of
\ MADVISE-MIN or more, whole pages not resident are dropped, the rest filled.
: ZERO-GROWN ( ^u8 n n -- ) {: p:^ old:n new:n :}
   new old - MADVISE-MIN < if 0 p old + new old - SPAN:MAKE SPAN:FILL exit then
   page-bytes {: page:n :}
   p PTR>N {: at:n :}
   at old + page 1 - + page negate and at -  new min {: lo:n :}
   at new + page negate and at -  lo max {: hi:n :}
   p old + lo old - ZERO
   p lo hi page ZERO-PAGES
   p hi + new hi - ZERO ;
[then]

HB-TARGET-MACOS? [if]
: ZERO-GROWN ( ^u8 n n -- ) {: p:^ old:n new:n :}
   0 p old + new old - SPAN:MAKE SPAN:FILL ;
[then]

HB-TARGET-LINUX? HB-TARGET-MACOS? or [if]
\ A failed realloc leaves the block as it was.
: RESIZE-BYTES ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ block:^ old:n new:n :}
   block new realloc MATCH nullable
      none OF new s" a heap block" REJECTION:MAP-PASS ENDOF
      some OF ENDOF
   ;MATCH {: moved:^ :}
   new old > if moved old new ZERO-GROWN then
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
