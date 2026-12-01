\ block-heap.f - the core's heap of blocks: a two-level segregated-fit heap
\ (TLSF) over regions from map-anon, one for every target.
\
\ A block is a 16-byte header, the block before it in its region and its
\ payload size with FREE-BIT, then its payload, 16-aligned; a free block's
\ payload holds its free-list links. A region is one block when mapped and
\ ends in a header of size 0, which no block has, so no merge crosses it. A
\ freed block merges with a free neighbour on each side; a region that is one
\ free block again is unmapped, but for one of REGION-BYTES the lists keep, so
\ a take and free on an empty heap do not map and unmap a region each time.
\ Free blocks are listed by class, 16 to each power of two. A request, rounded
\ up to 16 bytes, takes the first block on the lowest list whose every block
\ holds it, and gives back what it does not use when that is at least
\ MIN-BLOCK. A region is REGION-BYTES, or as many 64 KiB pages as a larger
\ request takes.
\ STORAGE CLASS. PROCESS-WIDE: one spin lock guards the lists, and a region is
\ mapped and unmapped outside it; the lists and the lock are scratch, so a save
\ holds an empty heap. CALLER-OWNED: the caller frees each block it takes.

package BLOCK-HEAP
private

\ prev is the block before it, NULL for the first; size its payload bytes,
\ FREE-BIT or'ed in; next-free and prev-free its links, in the payload.
STRUCTURE block DERIVE addr
   FIELD prev ^block
   FIELD size n
   FIELD next-free ^block
   FIELD prev-free ^block
;STRUCTURE

CAST: >BLOCK ( ^u8 -- ^block )
CAST: BLOCK> ( ^block -- ^u8 )

16 constant HEAD                    \ the header: prev and size
16 constant GRAIN                   \ payload alignment and size step
1 constant FREE-BIT
HEAD GRAIN + constant MIN-BLOCK     \ the least block a split leaves
$FFFF constant PAGE-MASK            \ a region is whole 64 KiB pages
\ 1 MiB: test/wasm/heap-test.f's churn grew Wasm memory least with it,
\ 99.6 MB against 107.0 MB at 64 KiB and 109.1 MB at 8 MiB; its REGION copies it
$100000 constant REGION-BYTES
\ A larger request than MOST is rejected: past Wasm's memory32, or a 64-bit
\ host's user address space.
HB-TARGET-WASM? [if] 32 constant MOST-BITS [then]
HB-TARGET-WASM? 0= [if] 47 constant MOST-BITS [then]
1 MOST-BITS lshift constant MOST

4 constant SL-BITS                  \ 16 classes per power of two
1 SL-BITS lshift constant SL-COUNT
SL-COUNT GRAIN * constant SMALL     \ below it, classes are GRAIN apart
MOST-BITS 6 - constant FL-COUNT     \ classes up to MOST rounded up

FL-COUNT SL-COUNT * TYPED-BUFFER HEADS ^block SCRATCH-ONLY
FL-COUNT TYPED-BUFFER SL-MAPS n SCRATCH-ONLY   \ per first level, the lists not empty
TYPED-VARIABLE FL-MAP n SCRATCH-ONLY            \ the first levels not empty
TYPED-VARIABLE KEPT ^block SCRATCH-ONLY         \ the empty region the lists keep, or NULL
SCRATCH-VARIABLE MUTEX

: LOCK ( -- ) begin 0 1 MUTEX atomic-cas 0= until ;
: UNLOCK ( -- ) 0 MUTEX atomic! ;


: YES ( -- bool ) 0 0= ;
: NO ( -- bool ) 0 0= 0= ;

: LOG2 ( n -- n ) 0 swap begin 1 rshift dup 0 <> while swap 1+ swap repeat drop ;

\ The lowest set bit of a nonzero n.
: LOWEST ( n -- n ) 0 begin 2dup rshift 1 and 0= while 1+ repeat nip ;

: SIZE-OF ( ^block -- n ) BLOCK-SIZE @ GRAIN negate and ;
: FREE? ( ^block -- bool ) BLOCK-SIZE @ FREE-BIT and 0 <> ;
: PAYLOAD ( ^block -- ^u8 ) BLOCK> HEAD + ;
: OWNER ( ^u8 -- ^block ) HEAD - >BLOCK ;
: NEXT ( ^block -- ^block ) dup PAYLOAD swap SIZE-OF + >BLOCK ;
: END? ( ^block -- bool ) BLOCK-SIZE @ 0= ;

: ROUND ( n -- n ) GRAIN 1- + GRAIN negate and GRAIN max ;


\ The class of a size: its first level and its list's index.
: CLASS ( n -- n n )
   {: len:n :}
   len SMALL < if 0 len GRAIN / exit then
   len LOG2 {: f:n :}
   f SL-BITS 3 + - {: fl:n :}
   fl  fl SL-COUNT *  len f SL-BITS - rshift SL-COUNT - + ;


\ A size moved into the lowest class whose least size is at least it, so
\ every block of that class or above holds it.
: CLASS-UP ( n -- n )
   {: len:n :}
   len SMALL < if len exit then
   len  1 len LOG2 SL-BITS - lshift 1- + ;


: INSERT ( ^block -- )
   {: b:^ :}
   b SIZE-OF CLASS {: fl:n idx:n :}
   idx HEADS @ {: head:^ :}
   head b BLOCK-NEXT-FREE !
   NULL-PTR b BLOCK-PREV-FREE !
   head NULL-PTR <> if b head BLOCK-PREV-FREE ! then
   b idx HEADS !
   fl SL-MAPS @  1 idx fl SL-COUNT * - lshift or  fl SL-MAPS !
   FL-MAP @  1 fl lshift or  FL-MAP ! ;


: REMOVE ( ^block -- )
   {: b:^ :}
   b KEPT @ = if NULL-PTR KEPT ! then
   b SIZE-OF CLASS {: fl:n idx:n :}
   b BLOCK-NEXT-FREE @ {: next:^ :}
   b BLOCK-PREV-FREE @ {: prev:^ :}
   next NULL-PTR <> if prev next BLOCK-PREV-FREE ! then
   prev NULL-PTR <> if next prev BLOCK-NEXT-FREE ! exit then
   next idx HEADS !
   next NULL-PTR <> if exit then
   fl SL-MAPS @  1 idx fl SL-COUNT * - lshift invert and  dup fl SL-MAPS !
   0= if FL-MAP @  1 fl lshift invert and  FL-MAP ! then ;


\ The first block on the lists from the size's own class up when the size sits
\ on a class boundary, else from the next class up; NULL when none.
: FIND ( n -- ^block )
   CLASS-UP CLASS {: fl:n idx:n :}
   fl SL-MAPS @  -1 idx fl SL-COUNT * - lshift and {: here:n :}
   here 0 <> if fl SL-COUNT * here LOWEST + HEADS @ exit then
   FL-MAP @  -1 fl 1+ lshift and {: above:n :}
   above 0= if NULL-PTR exit then
   above LOWEST {: up:n :}
   up SL-COUNT *  up SL-MAPS @ LOWEST + HEADS @ ;


: REGION-OF ( ^block -- n ) SIZE-OF HEAD 2 * + ;


\ A region holding a size, as one used block before its end header; mapped
\ outside the lock, so a rejected map throws with the lock free.
: MAP-REGION ( n -- ^block )
   {: len:n :}
   len HEAD 2 * + PAGE-MASK + PAGE-MASK invert and  REGION-BYTES max {: bytes:n :}
   bytes map-anon 0< if
      drop bytes s" a heap block" REJECTION:MAP-PASS
   then >BLOCK {: b:^ :}
   NULL-PTR b BLOCK-PREV !
   bytes HEAD 2 * - b BLOCK-SIZE !
   b NEXT {: end:^ :}
   b end BLOCK-PREV !
   0 end BLOCK-SIZE !
   b ;


\ A region that is one free block again, unmapped outside the lock.
: UNMAP-REGION ( ^block -- )
   {: b:^ :}
   b BLOCK>  b REGION-OF  munmap 0< if
      s" block heap: unmapping this process's own mapping failed"
      EXIT-STATUS:SYSTEM die
   then ;


\ Marks a block free and merges it with each free neighbour; answers the
\ merged block, on no list.
: MERGE ( ^block -- ^block )
   {: b:^ :}
   b NEXT {: next:^ :}
   next FREE? if
      next REMOVE
      b SIZE-OF HEAD + next SIZE-OF + b BLOCK-SIZE !
      b b NEXT BLOCK-PREV !
   then
   b BLOCK-PREV @ {: prev:^ :}
   prev NULL-PTR <> if prev FREE? if
      prev REMOVE
      prev SIZE-OF HEAD + b SIZE-OF + prev BLOCK-SIZE !
      prev prev NEXT BLOCK-PREV !
      prev SIZE-OF FREE-BIT or prev BLOCK-SIZE !
      prev exit
   then then
   b SIZE-OF FREE-BIT or b BLOCK-SIZE !
   b ;


\ Cuts a used block to a size, listing a remainder of at least MIN-BLOCK; the
\ remainder follows the block, so it is never a whole region.
: TRIM ( ^block n -- )
   {: b:^ len:n :}
   b SIZE-OF len - {: spare:n :}
   spare MIN-BLOCK < if exit then
   b PAYLOAD len + >BLOCK {: rest:^ :}
   b rest BLOCK-PREV !
   spare HEAD - rest BLOCK-SIZE !
   len b BLOCK-SIZE !
   rest rest NEXT BLOCK-PREV !
   rest MERGE INSERT ;


: CHECK ( n -- ) {: len:n :}
   len MOST > if len s" a heap block" REJECTION:MAP-PASS then ;


\ Whether a free block is the whole region the lists keep: the first region of
\ REGION-BYTES emptied while none is kept.
: KEEP? ( ^block -- bool )
   {: b:^ :}
   b REGION-OF REGION-BYTES =  KEPT @ NULL-PTR =  and
   dup if b KEPT ! then ;

public

\ A block of n bytes, zeroed: a block from the lists is cleared, one from a
\ fresh region reads zero already.
: TAKE ( n -- ^u8 )
   {: len:n :}
   len CHECK
   len ROUND {: want:n :}
   LOCK
   want FIND {: found:^ :}
   found NULL-PTR <> if
      found REMOVE
      found SIZE-OF found BLOCK-SIZE !
      found want TRIM
      UNLOCK
      found PAYLOAD {: p:^ :}
      p len >span ARENA-ZERO
      p exit
   then
   UNLOCK
   want MAP-REGION {: b:^ :}
   LOCK  b want TRIM  UNLOCK
   b PAYLOAD ;


\ Whether p's block, holding old bytes, now holds new where it lies, the added
\ bytes zeroed; false leaves it as it was.
: REFIT ( ^u8 n n -- bool )
   {: p:^ old:n new:n :}
   new MOST > if NO exit then
   p OWNER {: b:^ :}
   new ROUND {: want:n :}
   LOCK
   b NEXT {: next:^ :}
   want b SIZE-OF > next FREE? and if
      b SIZE-OF HEAD + next SIZE-OF + want >= if
         next REMOVE
         b SIZE-OF HEAD + next SIZE-OF + b BLOCK-SIZE !
         b b NEXT BLOCK-PREV !
      then
   then
   want b SIZE-OF > if UNLOCK NO exit then
   b want TRIM
   UNLOCK
   new old > if p old + new old - >span ARENA-ZERO then
   YES ;


: FREE ( ^u8 -- )
   OWNER {: u:^ :}
   LOCK
   u MERGE {: b:^ :}
   b BLOCK-PREV @ NULL-PTR =  b NEXT END?  and if
      b KEEP? 0= if UNLOCK b UNMAP-REGION exit then
   then
   b INSERT
   UNLOCK ;


\ Runs a fork with the lock held: a child forked mid-change could neither wait
\ for that task nor resume it. Parent and child each unlock their own copy.
: ACROSS-FORK ( [ -- n ] -- n )
   LOCK [: UNLOCK ;] finally ;

seal-package
;package
