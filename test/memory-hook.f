\ PROVIDED-XT:MEMORY-CELL: a mapping or heap primitive, called with the cell
\ set, calls the cell's word when it succeeds and never when it fails;
\ test/memory-profile.f checks what a successful call records. Only engine
\ code sets the cell, so the test stores its counting word there through a
\ private cast, and clears it in the word that set it, before any other call
\ can be counted.
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/allocator.f
require src/lib/heap.f

package MEMORY-HOOK-TEST
private

CAST: HOOK>N ( [ n n n n n n n n n n -- ] -- n )
CAST: >CELL ( n -- ^n )
CAST: >PTR ( n -- ^u8 )

variable CALLS

\ ( kind a0 a1 a2 a3 a4 a5 answer ret fp -- )
: HOOK ( n n n n n n n n n n -- )
   drop drop drop drop drop drop drop drop drop drop  1 CALLS +! ;

: CELL-AT ( -- ^n ) DATA-VA PROVIDED-XT:MEMORY-CELL + >CELL ;
: ARM ( -- ) 0 CALLS !  ['] HOOK HOOK>N CELL-AT ! ;
: DISARM ( -- ) 0 CELL-AT ! ;

\ It succeeds, so calls the word once: the cell ARM sets is the one the
\ primitives call.
: MAP-ANON-CALLER ( -- ^u8 n ) ARM  4096 map-anon  DISARM ;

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

: NONE ( str -- ) T-LABEL  CALLS @ 0 T= ;

: FAILED ( -- )
   s" map-anon of 4096 bytes" T-LABEL  MAP-ANON-CALLER 0 T= {: m:^ :}  CALLS @ 1 T=
   m 4096 munmap 0 T=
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
   FAILED
   T-REPORT ;

RUN
;package
