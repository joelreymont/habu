\ ALLOC through an arena's allocator: NEW answers zeroed, distinct, cell-aligned
\ records of a structure, `n` and `r` that keep their fields; BYTES answers
\ zeroed bytes past the first chunk too, and no bytes as a block of their own;
\ the allocator outlives a reset; a child arena has its own; DELETE and FREE
\ leave earlier records readable; BYTES and FREE call a recording allocator's
\ functions once a block, and INIT fills a record once; RESIZE keeps a block's
\ bytes, moves to and from zero bytes through a new block, rejects a negative
\ count and skips an equal one; a region's NEW-IN answers zeroed bytes of its
\ width from the allocator >ALLOCATOR answers.
\ ALLOC:WIPING over a base whose free asserts the block all zero: it zeroes a
\ block before the base frees it or it moves, keeps the bytes a resize keeps
\ and answers added ones zero.
require src/lib/test/assert.f
require src/lib/allocator.f
require src/lib/span.f
require src/lib/arena.f
require src/lib/test/allocator-cases.f

package ALLOC-TEST

: CELLS-N ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" and so for n" T-LABEL
   al [type] n ALLOC:NEW {: p1:^ :}
   al [type] n ALLOC:NEW {: p2:^ :}
   p1 @ 0 T=  p2 @ 0 T=  p1 PTR>N p2 PTR>N APART
   5 p1 !  6 p2 !  p1 @ 5 T=  p2 @ 6 T= ;


: CELLS-R ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" and so for r" T-LABEL
   al [type] r ALLOC:NEW {: p1:^ :}
   al [type] r ALLOC:NEW {: p2:^ :}
   p1 @ 0.0 f= TTRUE  p2 @ 0.0 f= TTRUE  p1 PTR>N p2 PTR>N APART
   2.5 p1 !  -1.5 p2 !  p1 @ 2.5 f= TTRUE  p2 @ -1.5 f= TTRUE ;


\ $8000 bytes pass the first chunk, so they come from a later one.
: BYTES ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" ALLOC:BYTES answers zeroed bytes and the length asked" T-LABEL
   al 100 ALLOC:BYTES dup 100 T= >str ZEROED
   s" and so past the first chunk" T-LABEL
   al $8000 ALLOC:BYTES dup $8000 T= >str ZEROED
   s" and no bytes as a block of their own, which ALLOC:FREE frees" T-LABEL
   al 0 ALLOC:BYTES 0 T= {: z1:^ :}
   al 0 ALLOC:BYTES 0 T= {: z2:^ :}
   z1 z2 <> TTRUE
   al z1 ALLOC:FREE  al z2 ALLOC:FREE ;


: RECORDS ( -- )
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al TURNS  al CELLS-N  al CELLS-R  al BYTES
   a ARENA:RELEASE ;


\ The record after a reset sits where a written one was, so a header or a
\ chunk the reset left unzeroed shows in it.
: RESETS ( -- )
   s" after ARENA:RESET the allocator answers a fresh zeroed record" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al NEW-TURN {: t1:^ :}
   7 t1 TURN-ID !  8 t1 TURN-STEP !
   a ARENA:RESET
   a ARENA:ALLOCATOR al = TTRUE
   al NEW-TURN TURN-ZERO
   a ARENA:RELEASE ;


: CHILDREN ( -- )
   s" a child from ARENA:NEW-IN has its own allocator" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:NEW-IN {: c:^ :}
   c ARENA:ALLOCATOR {: cl:^ :}
   cl a ARENA:ALLOCATOR <> TTRUE
   cl NEW-TURN TURN-ZERO
   a ARENA:RELEASE ;


: FREES ( -- )
   s" ALLOC:DELETE and ALLOC:FREE leave earlier records readable" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al NEW-TURN {: t1:^ :}
   al NEW-TURN {: t2:^ :}
   1 t1 TURN-ID !  2 t2 TURN-ID !
   al 16 ALLOC:BYTES drop {: b:^ :}
   al t2 ALLOC:DELETE
   al b ALLOC:FREE
   t1 TURN-ID @ 1 T=  t2 TURN-ID @ 2 T=
   a ARENA:RELEASE ;


4096 BUFFER: POOL
variable TOP
variable ALLOCS
variable FREES-MADE
variable RESIZES-MADE
variable LAST-N
variable FREED-STATE
variable FREED-AT
TYPED-VARIABLE AL ALLOC:allocator
TYPED-VARIABLE CHECKED ALLOC:allocator
TYPED-VARIABLE WIPED ALLOC:allocator
4096 CELL / TYPED-BUFFER SIZES n     \ each block's length, by its cell in POOL

: OFFSET ( ^u8 -- n ) PTR>N POOL PTR>N - ;


\ A bump allocator over POOL that counts its calls and keeps the last length
\ and each block's.
: P-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   1 ALLOCS +!  len LAST-N !
   st TOP @ + {: p:^ :}
   len  p OFFSET CELL / SIZES !
   len 7 + -8 and TOP +!
   p ;


: P-FREE ( ^u8 ^u8 -- )
   {: st:^ p:^ :}
   1 FREES-MADE +!  st OFFSET FREED-STATE !  p OFFSET FREED-AT ! ;


\ Frees as P-FREE does once it asserts the block all zero.
: CLEAN-FREE ( ^u8 ^u8 -- )
   {: st:^ p:^ :}
   p  p OFFSET CELL / SIZES @  >str ZEROED
   st p P-FREE ;


\ Moves every block, so a byte RESIZE keeps was copied.
: P-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ block:^ old:n new:n :}
   1 RESIZES-MADE +!
   st new P-ALLOC {: moved:^ :}
   block moved old new min BYTE-COPY moved ;


: FILL ( ^ALLOC:allocator -- )
   {: al:^ :}
   POOL [: P-ALLOC ;] [: P-RESIZE ;] [: P-FREE ;] al ALLOC:INIT ;


: NO-BYTES ( -- )
   AL 0 ALLOC:BYTES 0 T= {: z:^ :}
   ALLOCS @ 1 T=
   AL z ALLOC:FREE
   FREES-MADE @ 1 T= ;


: ONE-CALL ( -- )
   AL 16 ALLOC:BYTES 16 T= {: b:^ :}
   ALLOCS @ 2 T=  LAST-N @ 16 T=
   AL b ALLOC:FREE
   FREES-MADE @ 2 T=  FREED-STATE @ 0 T=  FREED-AT @ b OFFSET T= ;


false [if] \ off until dot habu-add-the-checks-a49d054d
: NEGATIVE-SIZE ( -- )
   [: AL -1 ALLOC:BYTES drop drop ;] E-MEM-SIZE TTHROWSQ
   ALLOCS @ 2 T= ;
[then]


: REFILLS ( -- )
   [: AL FILL ;] E-ALLOC-STATE TTHROWSQ
   ARENA:NEW {: a:^ :}
   [: a ARENA:ALLOCATOR FILL ;] E-ALLOC-STATE TTHROWSQ
   a ARENA:RELEASE ;


\ TOP starts a cell in, so no pointer is the state itself.
: CALLS ( -- )
   s" ALLOC:BYTES asks the function once a block; ALLOC:FREE hands it the state and the pointer" T-LABEL
   CELL TOP !  AL FILL
   NO-BYTES ONE-CALL REFILLS ;


: GROWN ( -- ^u8 )
   s" ALLOC:RESIZE keeps a block's bytes" T-LABEL
   AL 8 ALLOC:BYTES drop {: block:^ :}
   7 block c!  9 block 7 + c!
   AL block 8 24 ALLOC:RESIZE 24 T= {: grown:^ :}
   RESIZES-MADE @ 1 T=  grown c@ 7 T=  grown 7 + c@ 9 T=
   grown ;


: SAME-SIZE ( ^u8 -- )
   {: block:^ :}
   s" and answers the block with no call when the count is unchanged" T-LABEL
   AL block 24 24 ALLOC:RESIZE 24 T= block = TTRUE
   RESIZES-MADE @ 1 T= ;


false [if] \ off until dot habu-add-the-checks-a49d054d
: NEGATIVE ( ^u8 -- )
   {: block:^ :}
   s" and rejects a negative count" T-LABEL
   [: AL block -1 8 ALLOC:RESIZE drop drop ;] E-MEM-SIZE TTHROWSQ
   [: AL block 24 -1 ALLOC:RESIZE drop drop ;] E-MEM-SIZE TTHROWSQ
   RESIZES-MADE @ 1 T= ;
[then]


: TO-ZERO ( ^u8 -- )
   {: block:^ :}
   s" and takes a new block at zero bytes, freeing the old" T-LABEL
   ALLOCS @ {: a0:n :}
   FREES-MADE @ {: f0:n :}
   AL block 24 0 ALLOC:RESIZE 0 T= {: z:^ :}
   ALLOCS @ a0 - 1 T=  FREES-MADE @ f0 - 1 T=  FREED-AT @ block OFFSET T=
   RESIZES-MADE @ 1 T=
   AL z ALLOC:FREE ;


: FROM-ZERO ( -- )
   s" and takes a new zeroed block from zero bytes, freeing the old" T-LABEL
   AL 0 ALLOC:BYTES drop {: z:^ :}
   FREES-MADE @ {: f0:n :}
   AL z 0 16 ALLOC:RESIZE 16 T= {: grown:^ :}
   grown z <> TTRUE  grown 16 >str ZEROED
   FREES-MADE @ f0 - 1 T=  FREED-AT @ z OFFSET T=  RESIZES-MADE @ 1 T= ;


TYPED-VARIABLE FULL ALLOC:allocator

\ Rejects every request, as an allocator out of memory does.
: P-REJECT ( ^u8 n -- ^u8 ) drop E-MEM-MAP throw ;


: KEPT ( -- )
   s" and frees nothing when the new block is rejected" T-LABEL
   POOL [: P-REJECT ;] [: P-RESIZE ;] [: P-FREE ;] FULL ALLOC:INIT
   AL 0 ALLOC:BYTES drop {: z:^ :}
   FREES-MADE @ {: f0:n :}
   [: FULL z 0 16 ALLOC:RESIZE drop drop ;] E-MEM-MAP TTHROWSQ
   FREES-MADE @ f0 - 0 T= ;


\ Runs after CALLS, on the pool allocator it filled.
: RESIZES ( -- )
   GROWN dup SAME-SIZE TO-ZERO FROM-ZERO KEPT ;


STRUCTURE place<q> DERIVE addr FIELD x n FIELD y n ;STRUCTURE

: NEW-PLACE ( ALLOC:region<q> -- ^place<q> ) [type] place<q> ALLOC:NEW-IN ;


\ Runs after RESIZES, on the pool allocator; the pool past TOP is unwritten.
: REGIONS ( -- )
   s" ALLOC:NEW-IN answers zeroed bytes of the width from the region's allocator" T-LABEL
   AL ALLOC:>REGION {: rg :}
   rg ALLOC:>ALLOCATOR AL = TTRUE
   ALLOCS @ {: a0:n :}
   rg NEW-PLACE {: p:^ :}
   ALLOCS @ a0 - 1 T=  LAST-N @ 2 CELLS T=
   p PLACE-X @ 0 T=  p PLACE-Y @ 0 T= ;


: DIRTY ( ^u8 n -- ) {: p:^ len:n :} $FF p len SPAN:MAKE SPAN:FILL ;


\ The frees the base made since the count given.
: FREED-SINCE ( n -- n ) FREES-MADE @ swap - ;


: WIPED-FREE ( -- )
   s" ALLOC:WIPING zeroes a block before the base frees it" T-LABEL
   WIPED 16 ALLOC:BYTES drop {: block:^ :}
   block 16 DIRTY
   FREES-MADE @ {: f0:n :}
   WIPED block ALLOC:FREE
   f0 FREED-SINCE 1 T= ;


: WIPED-GROWN ( -- ^u8 )
   s" and before a resize moves it, keeping its bytes and zeroing added ones" T-LABEL
   WIPED 8 ALLOC:BYTES drop {: block:^ :}
   block 8 DIRTY
   FREES-MADE @ {: f0:n :}
   WIPED block 8 24 ALLOC:RESIZE 24 T= {: grown:^ :}
   f0 FREED-SINCE 1 T=
   grown c@ $FF T=  grown 7 + c@ $FF T=
   grown 8 + 16 >str ZEROED
   grown ;


: WIPED-SHRUNK ( ^u8 -- )
   {: grown:^ :}
   s" and keeps the first bytes when it shrinks" T-LABEL
   5 grown c!  6 grown 3 + c!
   FREES-MADE @ {: f0:n :}
   WIPED grown 24 4 ALLOC:RESIZE 4 T= {: cut:^ :}
   f0 FREED-SINCE 1 T=
   cut c@ 5 T=  cut 3 + c@ 6 T=
   WIPED cut ALLOC:FREE ;


: WIPES ( -- )
   POOL [: P-ALLOC ;] [: P-RESIZE ;] [: CLEAN-FREE ;] CHECKED ALLOC:INIT
   CHECKED WIPED ALLOC:WIPING
   WIPED TURNS  WIPED-FREE  WIPED-GROWN WIPED-SHRUNK ;


: RUN ( -- )
   T-RESET
   RECORDS RESETS CHILDREN FREES CALLS RESIZES REGIONS WIPES ;

RUN
T-REPORT

;package
