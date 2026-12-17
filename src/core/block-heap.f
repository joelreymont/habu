\ block-heap.f - the core's heap of blocks: a two-level segregated-fit heap
\ (TLSF) over regions from map-anon, one for every target.
\
\ A block is a 16-byte header, the block before it in its region and its
\ payload size with FREE-BIT, then its payload, 16-aligned; a free block's
\ payload holds its free-list links. A region is one block when mapped and
\ ends in a header of size 0, which no block has, so no merge crosses it. A
\ freed block merges with a free neighbour on each side; a region that is one
\ free block again is unmapped, but for one a held heap's lists keep, so a take
\ and free on an empty heap do not map and unmap a region each time.
\ Free blocks are listed by class, 16 to each power of two. A request, rounded
\ up to 16 bytes, takes the first block on the lowest list whose every block
\ holds it, and gives back what it does not use when that is at least
\ MIN-BLOCK. A region is REGION-BYTES; a request over LARGE is a mapping of its
\ own, in no heap.
\
\ Each DATA region, main's and each task's, takes from a heap of its own: a
\ record of lists, which the region's own cell names from its first take.
\ Records are numbered from 1, in chunks never unmapped: chunk k holds 32 << k
\ records, as many as all the chunks before it and 32 more, and directory
\ cell k holds its address. Index n is in chunk k, the bit length of
\ (n >> 5) + 1 less one, at n less the (2^k - 1) << 5 records of the chunks
\ before. Index 0's place holds the table header. A take claims a record from
\ the free stack of released ones, else takes the first index never taken,
\ its chunk linked first, so every index below it is mapped. RELEASE pushes
\ the record with its lists, for the next claimer. A block's size cell
\ carries its heap's index above INDEX-SHIFT, every block of a region the
\ index of the heap that mapped it.
\
\ Only a heap's holder touches its lists. A record's CLAIM is UNHELD or HELD,
\ and its REMOTE is the head of a stack of blocks other regions freed, linked
\ through each payload's first cell; the machine is spec/BlockHeap.tla, whose
\ FREE is UNHELD here. Claim: atomic-cas of CLAIM from UNHELD to HELD. Push,
\ a free of a block of a heap the region does not own: atomic-cas of REMOTE's
\ head to the block, retried until it wins. Drain, by the holder: atomic-cas
\ of the head to 0, then the chain it took freed onto the lists. Unclaim:
\ atomic! of UNHELD. Let go, by the holder: Drain, unmap the kept region and
\ Unclaim. Settle, after a Push or a Let go: while an atomic@ of REMOTE finds
\ blocks and a Claim wins, Let go, so no unheld heap keeps blocks on REMOTE or
\ an empty region. A region drains its own heap when FIND misses.
\ The free stack's head is a count from bit 32 over the top index; every pop
\ and push adds one to the count, so a pop's atomic-cas fails when any pop or
\ push won since it read the head, short of 2^32 of them, the one case in
\ which its plain load of the top's link may be stale. A claim sets aside
\ each record it pops that a settler holds, chained through link, and pushes
\ them back before it answers.
\ STORAGE CLASS. PROCESS-WIDE: each heap has one holder at a time, its region
\ or a thread settling it, and no lock; a region takes, frees and refits its
\ own blocks with plain loads and stores. The table's cell is a header cell of
\ main's region, 0 in a built image as the own cell is, so a save holds no
\ heap. A build runs this file over the running engine's cells: a table or
\ record of another layout takes another table cell and own cell. A fork
\ child has only the forking thread: a heap another thread held stays HELD,
\ one on the free stack set aside by every claim, and blocks of it the child
\ frees stay on its REMOTE; a record another thread had popped, set aside or
\ was releasing at the fork is lost in the child only.
\ CALLER-OWNED: the caller frees each block it takes.

package BLOCK-HEAP
private
EXPORT BOOT:data-base
EXPORT BOOT:MAIN-REGION

\ prev: the block before, none for the first; size: payload bytes, FREE-BIT
\ and the heap's index or'ed in; next-free, prev-free: links in the payload.
STRUCTURE block DERIVE addr
   FIELD prev nullable<block>
   FIELD size n
   FIELD next-free nullable<block>
   FIELD prev-free nullable<block>
;STRUCTURE

CAST: >BLOCK ( ^u8 -- ^block )
CAST: BLOCK> ( ^block -- ^u8 )

16 constant HEAD                    \ the header: prev and size
16 constant GRAIN                   \ payload alignment and size step
1 constant FREE-BIT
2 constant MAPPED-BIT
HEAD GRAIN + constant MIN-BLOCK     \ the least block a split leaves
$FFFF constant PAGE-MASK            \ a mapped block is whole 64 KiB pages
\ 1 MiB: test/wasm/heap-test.f's churn grew Wasm memory least with it,
\ 99.6 MB against 107.0 MB at 64 KiB and 109.1 MB at 8 MiB; its REGION copies it
20 constant REGION-BITS
1 REGION-BITS lshift constant REGION-BYTES
\ A larger request than MOST is rejected: past Wasm's memory32, or a 64-bit
\ host's user address space.
HB-TARGET-WASM? [if] 32 constant MOST-BITS [then]
HB-TARGET-WASM? 0= [if] 47 constant MOST-BITS [then]
1 MOST-BITS lshift constant MOST

4 constant SL-BITS                  \ 16 classes per power of two
1 SL-BITS lshift constant SL-COUNT
SL-COUNT GRAIN * constant SMALL     \ below it, classes are GRAIN apart
REGION-BITS 7 - constant FL-COUNT   \ classes up to a region's one block
\ The most a heap block takes, the least size of a region's top class: a
\ larger one's class rounded up is past FL-COUNT's levels.
REGION-BYTES  REGION-BYTES SL-BITS 1+ rshift  - constant LARGE

\ A heap block's size cell holds its heap's index from INDEX-SHIFT up, above
\ every size a region holds; a mapped block's holds its size alone.
REGION-BITS constant INDEX-SHIFT
-1 INDEX-SHIFT lshift constant INDEX-MASK
INDEX-MASK GRAIN 1- or invert constant SIZE-MASK

FL-COUNT SL-COUNT * cells constant HEADS-BYTES
FL-COUNT cells constant MAPS-BYTES
128 constant LINE                   \ a cache line on Apple's cores, two on others
LINE 3 cells - constant LINE-REST
LINE 1 cells - constant FREE-REST
LINE 3 cells +  MAPS-BYTES +  HEADS-BYTES +
   LINE 1- +  LINE negate and  constant RECORD-BYTES   \ whole lines
5 constant FIRST-SHIFT              \ chunk 0 holds 32 records
\ The top index of the free stack's head and the most index; the count is above.
$FFFFFFFF constant TOP-MASK
\ A cell for each of 28 chunks: TOP-MASK's chunk is 27.
28 cells constant DIR-BYTES

0 constant UNHELD
1 constant HELD

\ sl-maps is per first level the lists not empty, fl-map the first levels not
\ empty, kept the empty region the lists keep or none.
STRUCTURE heap DERIVE addr
   FIELD claim n
   FIELD remote nullable<block>
   FIELD link n                     \ the record below, on the free stack or aside
   BUFFER line LINE-REST            \ ends line 0, all that other threads touch
   FIELD index n
   FIELD fl-map n
   FIELD kept nullable<block>
   BUFFER sl-maps MAPS-BYTES
   BUFFER heads HEADS-BYTES
;STRUCTURE

\ free: the free stack's head, alone on its line as every claim and release
\ writes it; unused: the first index never taken; dir: chunk k's address or 0.
STRUCTURE header DERIVE addr
   FIELD free n
   BUFFER free-line FREE-REST
   FIELD unused n
   BUFFER dir DIR-BYTES
;STRUCTURE

CAST: >HEAP ( n -- ^heap )
CAST: >HEADER ( ^u8 -- ^header )
CAST: >LINKS ( ^u8 -- ^nullable<block> )
CAST: >BAND ( ^u8 -- ^nullable<heap> )
CAST: >TABLE ( ^u8 -- ^nullable<header> )

: TABLE ( -- ^nullable<header> ) MAIN-REGION BLOCK-HEAP-ABI:RECORDS-CELL + >TABLE ;


\ The highest set bit of a nonzero n.
: LOG2 ( n -- n ) leading-zeros 63 swap - ;

: SIZE-OF ( ^block -- n ) BLOCK-SIZE @ SIZE-MASK and ;
: FREE? ( ^block -- bool ) BLOCK-SIZE @ FREE-BIT and 0 <> ;
: PAYLOAD ( ^block -- ^u8 ) BLOCK> HEAD + ;
: OWNER ( ^u8 -- ^block ) HEAD - >BLOCK ;
: NEXT ( ^block -- ^block ) dup PAYLOAD swap SIZE-OF + >BLOCK ;
: END? ( ^block -- bool ) BLOCK-SIZE @ 0= ;
: TAG ( ^block -- n ) BLOCK-SIZE @ INDEX-MASK and ;
: MAPPED? ( ^block -- bool ) BLOCK-SIZE @ MAPPED-BIT and 0 <> ;
: MAPPED-SIZE ( ^block -- n ) BLOCK-SIZE @ GRAIN 1- invert and ;

\ Stores a size, FREE-BIT or'ed in or not, keeping the block's index.
: SIZE! ( n ^block -- )
   {: v:n b:^ :}
   b TAG v or b BLOCK-SIZE ! ;

: ROUND ( n -- n ) GRAIN 1- + GRAIN negate and GRAIN max ;

: HEADS ( ^heap n -- ^nullable<block> )
   cells swap HEAP-HEADS span> drop + >LINKS ;

: SL-MAPS ( ^heap n -- ^n )
   cells swap HEAP-SL-MAPS span> drop + cell-view ;

: INDEX-OF ( ^block -- n ) BLOCK-SIZE @ INDEX-SHIFT rshift ;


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


: INSERT ( ^heap ^block -- )
   {: h:^ b:^ :}
   b SIZE-OF CLASS {: fl:n idx:n :}
   h idx HEADS {: cell:^ :}
   b NULLABLE:SOME {: it :}
   cell @ {: head :}
   head b BLOCK-NEXT-FREE !
   NULLABLE:NONE b BLOCK-PREV-FREE !
   head MATCH nullable
      none OF ENDOF
      some OF it swap BLOCK-PREV-FREE ! ENDOF
   ;MATCH
   it cell !
   h fl SL-MAPS {: map:^ :}
   map @  1 idx fl SL-COUNT * - lshift or  map !
   h HEAP-FL-MAP @  1 fl lshift or  h HEAP-FL-MAP ! ;


: REMOVE ( ^heap ^block -- )
   {: h:^ b:^ :}
   b NULLABLE:SOME h HEAP-KEPT @ = if NULLABLE:NONE h HEAP-KEPT ! then
   b SIZE-OF CLASS {: fl:n idx:n :}
   b BLOCK-NEXT-FREE @ {: next :}
   b BLOCK-PREV-FREE @ {: prev :}
   next MATCH nullable
      none OF ENDOF
      some OF prev swap BLOCK-PREV-FREE ! ENDOF
   ;MATCH
   prev MATCH nullable
      none OF ENDOF
      some OF next swap BLOCK-NEXT-FREE ! exit ENDOF
   ;MATCH
   next h idx HEADS !
   next MATCH nullable
      none OF ENDOF
      some OF drop exit ENDOF
   ;MATCH
   h fl SL-MAPS {: map:^ :}
   map @  1 idx fl SL-COUNT * - lshift invert and  dup map !
   0= if h HEAP-FL-MAP @  1 fl lshift invert and  h HEAP-FL-MAP ! then ;


\ The first block on the lists from the size's own class up when the size sits
\ on a class boundary, else from the next class up; none when no list has one.
: FIND ( ^heap n -- nullable<block> )
   {: h:^ len:n :}
   len CLASS-UP CLASS {: fl:n idx:n :}
   h fl SL-MAPS @  -1 idx fl SL-COUNT * - lshift and {: here:n :}
   here 0 <> if
      h  fl SL-COUNT * here trailing-zeros +  HEADS @ exit
   then
   h HEAP-FL-MAP @  -1 fl 1+ lshift and {: above:n :}
   above 0= if NULLABLE:NONE exit then
   above trailing-zeros {: up:n :}
   h  up SL-COUNT *  h up SL-MAPS @ trailing-zeros +  HEADS @ ;


: UNMAP ( ^u8 n -- )
   munmap 0< if
      s" block heap: unmapping this process's own mapping failed"
      EXIT-STATUS:SYSTEM die
   then ;


\ A region of a heap, as one used block before its end header.
: MAP-REGION ( ^heap -- ^block )
   {: h:^ :}
   REGION-BYTES map-anon 0< if
      drop REGION-BYTES s" a heap block" REJECTION:MAP-PASS
   then >BLOCK {: b:^ :}
   NULLABLE:NONE b BLOCK-PREV !
   REGION-BYTES HEAD 2 * -  h HEAP-INDEX @ INDEX-SHIFT lshift or  b BLOCK-SIZE !
   b NEXT {: end:^ :}
   b NULLABLE:SOME end BLOCK-PREV !
   0 end BLOCK-SIZE !
   b ;

\ The bytes of the mapping that holds a block of a size.
: MAPPING ( n -- n ) HEAD + PAGE-MASK + PAGE-MASK invert and ;

\ A block in a mapping of its own; it reads zero.
: MAP-BLOCK ( n -- ^u8 )
   MAPPING {: bytes:n :}
   bytes map-anon 0< if
      drop bytes s" a heap block" REJECTION:MAP-PASS
   then >BLOCK {: b:^ :}
   bytes HEAD -  MAPPED-BIT or  b BLOCK-SIZE !
   b PAYLOAD ;


\ A region that is one free block again.
: UNMAP-REGION ( ^block -- )
   {: b:^ :}
   b BLOCK> REGION-BYTES UNMAP ;


\ Marks a block free and merges it with each free neighbour; answers the
\ merged block, on no list.
: MERGE ( ^heap ^block -- ^block )
   {: h:^ b:^ :}
   b NEXT {: next:^ :}
   next FREE? if
      h next REMOVE
      b SIZE-OF HEAD + next SIZE-OF + b SIZE!
      b NULLABLE:SOME b NEXT BLOCK-PREV !
   then
   b BLOCK-PREV @ MATCH nullable
      none OF ENDOF
      some OF {: prev:^ :} prev FREE? if
         h prev REMOVE
         prev SIZE-OF HEAD + b SIZE-OF + prev SIZE!
         prev NULLABLE:SOME prev NEXT BLOCK-PREV !
         prev SIZE-OF FREE-BIT or prev SIZE!
         prev exit
      then ENDOF
   ;MATCH
   b SIZE-OF FREE-BIT or b SIZE!
   b ;


\ Cuts a used block to a size, listing a remainder of at least MIN-BLOCK; the
\ remainder follows the block, so it is never a whole region.
: TRIM ( ^heap ^block n -- )
   {: h:^ b:^ len:n :}
   b SIZE-OF len - {: spare:n :}
   spare MIN-BLOCK < if exit then
   b PAYLOAD len + >BLOCK {: rest:^ :}
   b NULLABLE:SOME rest BLOCK-PREV !
   spare HEAD -  b TAG or  rest BLOCK-SIZE !
   len b SIZE!
   rest NULLABLE:SOME rest NEXT BLOCK-PREV !
   h  h rest MERGE  INSERT ;


: CHECK ( n -- ) {: len:n :}
   len MOST > if len s" a heap block" REJECTION:MAP-PASS then ;


\ Whether a free block is the whole region its heap's lists keep: the first
\ region emptied while none is kept.
: KEEP? ( ^heap ^block -- bool )
   {: h:^ b:^ :}
   h HEAP-KEPT @ MATCH nullable
      none OF b NULLABLE:SOME h HEAP-KEPT ! true ENDOF
      some OF drop false ENDOF
   ;MATCH ;


\ The chunk of index n.
: CHUNK-OF ( n -- n ) FIRST-SHIFT rshift 1+ LOG2 ;

\ The index of chunk k's first record.
: CHUNK-BASE ( n -- n ) 1 swap lshift 1- FIRST-SHIFT lshift ;

: CHUNK-BYTES ( n -- n ) 1 FIRST-SHIFT lshift swap lshift RECORD-BYTES * ;

\ Chunk k, mapped; a fresh mapping reads zero.
: MAP-CHUNK ( n -- ^u8 )
   CHUNK-BYTES {: bytes:n :}
   bytes map-anon 0< if
      drop bytes s" a heap record" REJECTION:MAP-PASS
   then ;

: DIR ( ^header n -- ^n ) cells swap HEADER-DIR span> drop + cell-view ;

\ The table, mapped with chunk 0 by the first take; a racing loser unmaps its
\ own.
: TABLE@ ( -- ^header )
   TABLE {: cell:^ :}
   cell atomic@ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   0 MAP-CHUNK {: bytes:^ :}
   bytes >HEADER {: mine:^ :}
   bytes NULL-PTR -  mine 0 DIR !
   1 mine HEADER-UNUSED !
   NULLABLE:NONE  mine NULLABLE:SOME  cell atomic-cas MATCH nullable
      none OF mine ENDOF
      some OF bytes 0 CHUNK-BYTES UNMAP ENDOF
   ;MATCH ;

\ The record of index n, of a linked chunk.
: RECORD ( n -- ^heap )
   {: n:n :}
   n CHUNK-OF {: k:n :}
   TABLE@ k DIR atomic@  n k CHUNK-BASE - RECORD-BYTES *  +  >HEAP ;

: HEAP-OF ( ^block -- ^heap ) INDEX-OF RECORD ;

\ Links chunk k when its directory cell holds none; a loser of the atomic-cas
\ unmaps its own.
: CHUNK-LINK ( n -- )
   {: k:n :}
   TABLE@ k DIR {: slot:^ :}
   slot atomic@ 0<> if exit then
   k MAP-CHUNK {: bytes:^ :}
   0  bytes NULL-PTR -  slot atomic-cas 0<> if bytes k CHUNK-BYTES UNMAP then ;


\ The head after h with top as its top, its count one more.
: NEXT-HEAD ( n n -- n ) {: h:n top:n :}
   h TOP-MASK invert and  TOP-MASK 1+ +  top or ;

\ One pop from head h: the top index, 0 for an empty stack, and false when
\ another pop or push changed the head first.
: POP-FROM ( ^n n -- n bool ) {: head:^ h:n :}
   h TOP-MASK and {: top:n :}
   top 0= if 0 true exit then
   top RECORD HEAP-LINK @ {: below:n :}
   h  h below NEXT-HEAD  head atomic-cas h =
   top swap ;

: FREE-POP ( -- n )
   TABLE@ HEADER-FREE {: head:^ :}
   begin head head atomic@ POP-FROM 0= while drop repeat ;

\ One push of index n onto head h; false when it lost.
: PUSH-ONTO ( ^n n n -- bool ) {: head:^ n:n h:n :}
   h TOP-MASK and  n RECORD HEAP-LINK !
   h  h n NEXT-HEAD  head atomic-cas h = ;

: FREE-PUSH ( n -- ) {: n:n :}
   TABLE@ HEADER-FREE {: head:^ :}
   begin head n head atomic@ PUSH-ONTO until ;


\ Whether the claim moved a record from UNHELD to HELD. A held record is only
\ read: a failing atomic-cas would take its line exclusive from the holder.
: CLAIM? ( ^heap -- bool )
   HEAP-CLAIM {: cell:^ :}
   cell atomic@ UNHELD <> if false exit then
   UNHELD HELD cell atomic-cas UNHELD = ;

\ Index i, its chunk linked first, taken unless another claim took it.
: FRESH-AT ( ^n n -- bool ) {: cell:^ i:n :}
   i TOP-MASK > if RECORD-BYTES s" a heap record" REJECTION:MAP-PASS then
   i CHUNK-OF CHUNK-LINK
   i i 1+ cell atomic-cas i = ;

\ The first index never taken, held. Its index and HELD are plain stores: no
\ other thread reaches the record before its holder hands out a block of it.
: FRESH ( -- ^heap )
   TABLE@ HEADER-UNUSED {: cell:^ :}
   begin cell atomic@ dup cell swap FRESH-AT 0= while drop repeat
   {: n:n :}
   n RECORD {: h:^ :}
   n h HEAP-INDEX !
   HELD h HEAP-CLAIM !
   h ;

\ Pushes back each record of an aside list, newest first, reading its link
\ before the push rewrites it.
: PUSH-BACK ( n -- )
   begin dup 0<> while
      dup RECORD HEAP-LINK @  swap FREE-PUSH
   repeat drop ;

\ A popped record a settler holds put on the aside list, which it now heads.
: ASIDE ( n n ^heap -- n ) rot swap HEAP-LINK ! ;

\ A held record: one popped from the free stack and claimed, else a fresh one.
: CLAIM ( -- ^heap )
   0
   begin FREE-POP dup 0<> while
      dup RECORD dup CLAIM? if nip swap PUSH-BACK exit then
      ASIDE
   repeat
   drop PUSH-BACK FRESH ;

: BAND ( ^u8 -- ^nullable<heap> ) BLOCK-HEAP-ABI:HEAP-OFF + >BAND ;

\ The running region's heap, claimed by its first take.
: OWN ( -- ^heap )
   data-base BYTE-VIEW BAND {: cell:^ :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   CLAIM dup NULLABLE:SOME cell ! ;

\ The running region's heap, none before its first take.
: OWN@ ( -- nullable<heap> ) data-base BYTE-VIEW BAND @ ;

: MINE? ( ^heap ^block -- bool )
   {: h:^ b:^ :}
   h HEAP-INDEX @  b INDEX-OF = ;

: UNCLAIM ( ^heap -- ) UNHELD swap HEAP-CLAIM atomic! ;

\ A free by the heap's holder: onto its lists, or a region that is one free
\ block again unmapped unless the lists keep it.
: PUT ( ^heap ^block -- )
   {: h:^ u:^ :}
   h u MERGE {: b:^ :}
   b BLOCK-PREV @ MATCH nullable
      none OF
         b NEXT END? if h b KEEP? 0= if b UNMAP-REGION exit then then
      ENDOF
      some OF drop ENDOF
   ;MATCH
   h b INSERT ;

\ Each block of a chain taken off REMOTE, put by the holder; a block's link is
\ read before PUT reuses its payload.
: PUT-CHAIN ( ^heap nullable<block> -- )
   {: h:^ chain :}
   chain begin MATCH nullable
      none OF exit ENDOF
      some OF dup BLOCK-NEXT-FREE @  h rot PUT ENDOF
   ;MATCH again ;

: DRAIN ( ^heap -- )
   {: h:^ :}
   h HEAP-REMOTE {: cell:^ :}
   cell atomic@
   begin dup MATCH nullable
      none OF drop exit ENDOF
      some OF drop ENDOF
   ;MATCH
      dup NULLABLE:NONE cell atomic-cas  tuck =
   until h swap PUT-CHAIN ;

: PUSH ( ^heap ^block -- )
   {: h:^ b:^ :}
   h HEAP-REMOTE {: cell:^ :}
   cell atomic@
   b NULLABLE:SOME {: it :}
   begin dup b BLOCK-NEXT-FREE !  dup it cell atomic-cas  tuck <> while repeat
   drop ;

: LET-GO ( ^heap -- )
   {: h:^ :}
   h DRAIN
   h HEAP-KEPT @ MATCH nullable
      none OF ENDOF
      some OF dup h swap REMOVE  UNMAP-REGION ENDOF
   ;MATCH
   h UNCLAIM ;

: SETTLE ( ^heap -- )
   {: h:^ :}
   begin
      h HEAP-REMOTE atomic@ MATCH nullable
         none OF exit ENDOF
         some OF drop ENDOF
      ;MATCH
      h CLAIM? 0= if exit then
      h LET-GO
   again ;

\ The first block holding a size, REMOTE drained into the lists when they
\ have none; none when neither has one.
: SEARCH ( ^heap n -- nullable<block> )
   {: h:^ len:n :}
   h len FIND dup MATCH nullable
      none OF ENDOF
      some OF drop exit ENDOF
   ;MATCH drop
   h DRAIN
   h len FIND ;

\ Grows a block of the heap into a free next block when the two hold a size.
: ABSORB ( ^heap ^block n -- )
   {: h:^ b:^ want:n :}
   b NEXT {: next:^ :}
   want b SIZE-OF > next FREE? and if
      b SIZE-OF HEAD + next SIZE-OF + want >= if
         h next REMOVE
         b SIZE-OF HEAD + next SIZE-OF + b SIZE!
         b NULLABLE:SOME b NEXT BLOCK-PREV !
      then
   then ;

public

\ A block of n bytes, zeroed: a block from the lists is cleared, one from a
\ fresh mapping reads zero already.
: TAKE ( n -- ^u8 )
   {: len:n :}
   len CHECK
   len ROUND {: want:n :}
   want LARGE > if want MAP-BLOCK exit then
   OWN {: h:^ :}
   h want SEARCH MATCH nullable
      none OF ENDOF
      some OF {: found:^ :}
         h found REMOVE
         found SIZE-OF found SIZE!
         h found want TRIM
         found PAYLOAD {: p:^ :}
         p len >span ARENA-ZERO
         p exit
      ENDOF
   ;MATCH
   h MAP-REGION {: b:^ :}
   h b want TRIM
   b PAYLOAD ;


\ Whether p's block, of old bytes, holds new where it lies, the added bytes
\ zeroed; a mapped block holds only a size that maps as many pages.
: REFIT ( ^u8 n n -- bool )
   {: p:^ old:n new:n :}
   new MOST > if false exit then
   p OWNER {: b:^ :}
   new ROUND {: want:n :}
   b MAPPED? if
      want MAPPING  b MAPPED-SIZE HEAD +  <> if false exit then
   else
      OWN@ MATCH nullable
         none OF ENDOF
         some OF {: h:^ :}
            h b MINE? if h b want ABSORB  h b want TRIM then
         ENDOF
      ;MATCH
      want b SIZE-OF > if false exit then
   then
   new old > if p old + new old - >span ARENA-ZERO then
   true ;


\ A mapped block is unmapped; a block of the running region's heap is put;
\ another heap's is pushed on that heap's REMOTE, which is then settled.
: FREE ( ^u8 -- )
   OWNER {: b:^ :}
   b MAPPED? if b BLOCK>  b MAPPED-SIZE HEAD +  UNMAP exit then
   OWN@ MATCH nullable
      none OF ENDOF
      some OF dup b MINE? if b PUT exit then drop ENDOF
   ;MATCH
   b HEAP-OF dup b PUSH  SETTLE ;


\ Lets go of the heap of the region at the base, if it has one, settles it
\ and pushes it on the free stack for the next claimer.
: RELEASE ( ^u8 -- )
   BAND {: cell:^ :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF
         NULLABLE:NONE cell !
         dup LET-GO  dup SETTLE  HEAP-INDEX @ FREE-PUSH
      ENDOF
   ;MATCH ;

seal-package
;package
