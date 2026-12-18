\ PROVIDED-XT:MEMORY-CELL: each mapping and heap primitive, called with the
\ cell set, calls the cell's word once when it succeeds, with its kind,
\ arguments and answer, a return address inside the word that called it and
\ that word's frame, and never when it fails; so does block-note, which a pool
\ block's take calls with its bytes and its give with 0. Only engine code sets
\ the cell, so the test stores its counting word there through a private cast,
\ and clears it in the word that set it, before any other call can be counted.
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/allocator.f
require src/lib/heap.f

package MEMORY-HOOK-TEST
private

CAST: HOOK>N ( [ n n n n n n n n n n -- ] -- n )
CAST: >CELL ( n -- ^n )
CAST: >PTR ( n -- ^u8 )

variable CALLS  variable KIND  variable ARG0  variable ARG1  variable ARG2
variable ANSWER  variable RET  variable AT-FP

\ The return address fp leads to, read while the caller's frame lives: fp is
\ the calling word's frame record, whose return address is into that word's
\ caller.
: FP-RET ( n -- n ) 1 cells + >CELL @ ;

\ ( kind a0 a1 a2 a3 a4 a5 answer ret fp -- )
: HOOK ( n n n n n n n n n n -- )
   FP-RET AT-FP !  RET !  ANSWER !  drop drop drop  ARG2 !  ARG1 !  ARG0 !  KIND !
   1 CALLS +! ;

: CELL-AT ( -- ^n ) DATA-VA PROVIDED-XT:MEMORY-CELL + >CELL ;
: ARM ( -- ) 0 CALLS !  0 RET !  ['] HOOK HOOK>N CELL-AT ! ;
: DISARM ( -- ) 0 CELL-AT ! ;

: >N ( ^u8 -- n ) NULL-PTR - ;

\ Each caller arms the cell, makes one call and clears it. The heap's calls
\ are made by the heap's own words, inside ALLOC's.
: MAP-ANON-CALLER ( -- ^u8 n ) ARM  4096 map-anon  DISARM ;
: MMAP-CALLER ( -- n )
   ARM  0 4096 MEM-PROT-RW MEM-MAP-PRIVATE-ANON MEM-ANON-FD MEM-OFF-ZERO mmap
   DISARM ;
: MREMAP-CALLER ( ^u8 -- ^u8 n ) ARM  4096 8192 mremap  DISARM ;
: MUNMAP-CALLER ( ^u8 -- n ) ARM  8192 munmap  DISARM ;
: CALLOC-CALLER ( -- ^u8 n ) ARM  HEAP:ALLOCATOR 40 ALLOC:BYTES  DISARM ;
: REALLOC-CALLER ( ^u8 -- ^u8 n )
   ARM  HEAP:ALLOCATOR swap 40 4000 ALLOC:RESIZE  DISARM ;
: FREE-CALLER ( ^u8 -- ) ARM  HEAP:ALLOCATOR swap ALLOC:FREE  DISARM ;
: TAKE-CALLER ( -- ^u8 ) ARM  100 ARENA-ALLOC-BYTES  DISARM ;
: GIVE-CALLER ( ^u8 -- ) ARM  100 ARENA-UNMAP  DISARM ;

\ Each fails, so calls nothing. A heap that gets 0 from calloc or realloc
\ throws E-MEM-MAP.
$4000000000000000 constant HUGE
: MAP-ANON-0-CALLER ( -- ^u8 n ) ARM  0 map-anon  DISARM ;
: MUNMAP-1-CALLER ( -- n ) ARM  1 >PTR 4096 munmap  DISARM ;
: MREMAP-0-CALLER ( ^u8 -- ^u8 n ) ARM  4096 0 mremap  DISARM ;
: CALLOC-HUGE-CALLER ( -- n )
   ARM  [: HEAP:ALLOCATOR HUGE ALLOC:BYTES drop drop ;] catch  DISARM ;
: REALLOC-HUGE-CALLER ( ^u8 -- n ) {: g:^ :}
   ARM  [: HEAP:ALLOCATOR g 40 HUGE ALLOC:RESIZE drop drop ;] catch  DISARM ;

\ Whether record i's code holds pc.
: HOLDS? ( n n -- bool ) {: pc:n i:n :}
   i XREF-REC {: rec:^ :}
   rec XREF-START {: st:n :}
   rec XREF-CODE-BYTES 0 >  st pc <= and  pc st rec XREF-CODE-BYTES + < and ;

\ The name of the word whose code holds pc, the latest when two do.
: OWNER$ ( n -- str ) {: pc:n :}
   s" " ndict@ 0 ?do
      pc i HOLDS? if drop i XREF-REC XREF-NAME$ then
   loop ;

\ One call of kind k, its first three arguments and its answer, made from
\ the word named name.
: SEEN ( n n n n n str -- ) {: k:n a0:n a1:n a2:n ans:n name:str :}
   name T-LABEL
   CALLS @ 1 T=  KIND @ k T=
   ARG0 @ a0 T=  ARG1 @ a1 T=  ARG2 @ a2 T=  ANSWER @ ans T=
   RET @ OWNER$ name T$= ;

: NONE ( str -- ) T-LABEL  CALLS @ 0 T= ;

: FP-SEEN ( -- ) s" fp" T-LABEL  AT-FP @ OWNER$ s" RUN" T$= ;

: HEAP-CASES ( -- )
   CALLOC-CALLER 40 T= {: c:^ :}
   PROVIDED-XT:MEM-CALLOC 1 40 0 c >N s" ALLOC-BYTES" SEEN
   c REALLOC-CALLER 4000 T= {: g:^ :}
   PROVIDED-XT:MEM-REALLOC c >N 4000 0 g >N s" RESIZE-BYTES" SEEN
   g FREE-CALLER
   PROVIDED-XT:MEM-FREE g >N 0 0 0 s" FREE-BYTES" SEEN ;

\ A block of 100 bytes, in the pool's of 128, given back first, so the armed
\ take reuses it and maps no chunk.
: POOL-CASES ( -- )
   100 ARENA-ALLOC-BYTES 100 ARENA-UNMAP
   TAKE-CALLER {: b:^ :}
   PROVIDED-XT:MEM-BLOCK b >N 128 0 0 s" POOL-TAKE" SEEN
   b GIVE-CALLER
   PROVIDED-XT:MEM-BLOCK b >N 0 0 0 s" POOL-GIVE" SEEN ;

: FAILED ( -- )
   MAP-ANON-0-CALLER 0 T<> drop  s" map-anon of 0 bytes" NONE
   MUNMAP-1-CALLER -1 T=  s" munmap answering -1" NONE
   4096 map-anon 0 T= {: a:^ :}
   a MREMAP-0-CALLER -1 T= drop  s" mremap to 0 bytes" NONE
   a 4096 munmap 0 T=
   CALLOC-HUGE-CALLER E-MEM-MAP T=  s" calloc answering 0" NONE
   HEAP:ALLOCATOR 40 ALLOC:BYTES 40 T= {: g:^ :}
   g REALLOC-HUGE-CALLER E-MEM-MAP T=  s" realloc answering 0" NONE
   g HEAP:ALLOCATOR swap ALLOC:FREE ;

: RUN ( -- )
   T-RESET
   MAP-ANON-CALLER 0 T= {: a:^ :}
   PROVIDED-XT:MEM-MAP-ANON 4096 0 0 a >N s" MAP-ANON-CALLER" SEEN  FP-SEEN
   a 4096 munmap 0 T=
   MMAP-CALLER {: m:n :}
   PROVIDED-XT:MEM-MMAP 0 4096 MEM-PROT-RW m s" MMAP-CALLER" SEEN
   m >PTR MREMAP-CALLER 0 T= {: r:^ :}
   PROVIDED-XT:MEM-MREMAP m 4096 8192 r >N s" MREMAP-CALLER" SEEN
   r MUNMAP-CALLER 0 T=
   PROVIDED-XT:MEM-MUNMAP r >N 8192 0 0 s" MUNMAP-CALLER" SEEN
   HEAP-CASES
   POOL-CASES
   FAILED
   T-REPORT ;

RUN
;package
