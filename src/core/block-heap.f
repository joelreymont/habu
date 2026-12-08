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
\
\ Each DATA region, main's and each task's, takes from a heap of its own: a
\ record of lists in a 64 KiB mapping of its own, never unmapped, which the
\ region's band cell names from its first take. The take claims an unheld
\ record from a table of SLOTS records, else maps one into the next empty
\ slot; RELEASE gives it up with its lists, for the next claimer. A block's
\ size cell carries its heap's index in the table above INDEX-SHIFT, every
\ block of a region the index of the heap that mapped it.
\
\ Only a heap's holder touches its lists. A record's CLAIM is UNHELD or HELD,
\ and its REMOTE is the head of a stack of blocks other regions freed, linked
\ through each payload's first cell; the machine is spec/BlockHeap.tla, whose
\ FREE is UNHELD here. Claim: atomic-cas of CLAIM from UNHELD to HELD. Push,
\ a free of a block of a heap the region does not own: atomic-cas of REMOTE's
\ head to the block, retried until it wins. Drain, by the holder: atomic-cas
\ of the head to 0, then the chain it took freed onto the lists. Unclaim:
\ atomic! of UNHELD. Settle, after a Push or an Unclaim: while an atomic@ of
\ REMOTE finds blocks and a Claim wins, Drain, unmap the kept region and
\ Unclaim, so no unheld heap keeps blocks on REMOTE or an empty region. A region
\ drains its own heap when FIND misses.
\ STORAGE CLASS. PROCESS-WIDE: each heap has one holder at a time, its region
\ or a thread settling it, and no lock; a region takes, frees and refits its
\ own blocks with plain loads and stores. The table's cell is a header cell of
\ main's region, 0 in a built image as the band cell is, so a save holds no
\ heap. A build's in-process copy of this file shares the table and the
\ records with the engine running it, so their layouts change only through a
\ staged landing. A fork child has only the forking thread: a heap another
\ region held stays HELD, and blocks of it the child frees stay on its REMOTE.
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

\ A size cell's bits from INDEX-SHIFT up hold its heap's index, above every
\ size MOST admits.
48 constant INDEX-SHIFT
1 64 INDEX-SHIFT - lshift constant SLOTS
SLOTS 1- INDEX-SHIFT lshift constant INDEX-MASK
INDEX-MASK GRAIN 1- or invert constant SIZE-MASK

FL-COUNT SL-COUNT * cells constant HEADS-BYTES
FL-COUNT cells constant MAPS-BYTES
$10000 constant RECORD-BYTES
SLOTS cells constant TABLE-BYTES

0 constant UNHELD
1 constant HELD

\ sl-maps is per first level the lists not empty, fl-map the first levels not
\ empty, kept the empty region the lists keep or none.
STRUCTURE heap DERIVE addr
   FIELD fl-map n
   FIELD kept nullable<block>
   FIELD index n
   FIELD claim n
   BUFFER heads HEADS-BYTES
   BUFFER sl-maps MAPS-BYTES
   FIELD remote nullable<block>
;STRUCTURE

CAST: >HEAP ( ^u8 -- ^heap )
CAST: >LINKS ( ^u8 -- ^nullable<block> )
CAST: >SLOTS ( ^u8 -- ^nullable<heap> )
CAST: >BAND ( ^u8 -- ^nullable<heap> )
CAST: >TABLE ( ^u8 -- ^nullable<nullable<heap>> )

: TABLE ( -- ^nullable<nullable<heap>> ) MAIN-REGION BLOCK-HEAP-ABI:TABLE-CELL + >TABLE ;


\ The highest set bit of a nonzero n.
: LOG2 ( n -- n ) leading-zeros 63 swap - ;

: SIZE-OF ( ^block -- n ) BLOCK-SIZE @ SIZE-MASK and ;
: FREE? ( ^block -- bool ) BLOCK-SIZE @ FREE-BIT and 0 <> ;
: PAYLOAD ( ^block -- ^u8 ) BLOCK> HEAD + ;
: OWNER ( ^u8 -- ^block ) HEAD - >BLOCK ;
: NEXT ( ^block -- ^block ) dup PAYLOAD swap SIZE-OF + >BLOCK ;
: END? ( ^block -- bool ) BLOCK-SIZE @ 0= ;
: TAG ( ^block -- n ) BLOCK-SIZE @ INDEX-MASK and ;

\ Stores a size, FREE-BIT or'ed in or not, keeping the block's index.
: SIZE! ( n ^block -- )
   {: v:n b:^ :}
   b TAG v or b BLOCK-SIZE ! ;

: ROUND ( n -- n ) GRAIN 1- + GRAIN negate and GRAIN max ;

: SLOT ( ^nullable<heap> n -- ^nullable<heap> ) record-at ;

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


: REGION-OF ( ^block -- n ) SIZE-OF HEAD 2 * + ;


: UNMAP ( ^u8 n -- )
   munmap 0< if
      s" block heap: unmapping this process's own mapping failed"
      EXIT-STATUS:SYSTEM die
   then ;


\ A region of a heap holding a size, as one used block before its end header.
: MAP-REGION ( ^heap n -- ^block )
   {: h:^ len:n :}
   len HEAD 2 * + PAGE-MASK + PAGE-MASK invert and  REGION-BYTES max {: bytes:n :}
   bytes map-anon 0< if
      drop bytes s" a heap block" REJECTION:MAP-PASS
   then >BLOCK {: b:^ :}
   NULLABLE:NONE b BLOCK-PREV !
   bytes HEAD 2 * -  h HEAP-INDEX @ INDEX-SHIFT lshift or  b BLOCK-SIZE !
   b NEXT {: end:^ :}
   b NULLABLE:SOME end BLOCK-PREV !
   0 end BLOCK-SIZE !
   b ;


\ A region that is one free block again.
: UNMAP-REGION ( ^block -- )
   {: b:^ :}
   b BLOCK>  b REGION-OF  UNMAP ;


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
\ region of REGION-BYTES emptied while none is kept.
: KEEP? ( ^heap ^block -- bool )
   {: h:^ b:^ :}
   b REGION-OF REGION-BYTES <> if false exit then
   h HEAP-KEPT @ MATCH nullable
      none OF b NULLABLE:SOME h HEAP-KEPT ! true ENDOF
      some OF drop false ENDOF
   ;MATCH ;


\ The table, mapped by the first take; a racing loser unmaps its own.
: TABLE@ ( -- ^nullable<heap> )
   TABLE {: cell:^ :}
   cell atomic@ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   TABLE-BYTES map-anon 0< if
      drop TABLE-BYTES s" a heap table" REJECTION:MAP-PASS
   then >SLOTS {: mine:^ :}
   NULLABLE:NONE  mine NULLABLE:SOME  cell atomic-cas MATCH nullable
      none OF mine ENDOF
      some OF mine byte-view TABLE-BYTES UNMAP ENDOF
   ;MATCH ;

: HEAP-OF ( ^block -- nullable<heap> ) TABLE@  swap INDEX-OF  SLOT @ ;


\ Whether the claim moved a record from UNHELD to HELD. A held record is only
\ read: a failing atomic-cas would take its line exclusive from the holder.
: CLAIM? ( ^heap -- bool )
   HEAP-CLAIM {: cell:^ :}
   cell atomic@ UNHELD <> if false exit then
   UNHELD HELD cell atomic-cas UNHELD = ;

\ A record the scan claimed, else none and the first empty slot: records are
\ published in slot order, so the held slots are a prefix.
: SCAN ( ^nullable<heap> -- nullable<heap> n )
   {: t:^ :}
   SLOTS 0 ?do
      t i SLOT atomic@
      dup MATCH nullable
         none OF i unloop exit ENDOF
         some OF CLAIM? if i unloop exit then ENDOF
      ;MATCH
      drop
   loop
   NULLABLE:NONE SLOTS ;

\ Whether a held record went into the first empty slot from one on; its
\ index is the slot.
: PUBLISH ( ^nullable<heap> ^heap n -- bool )
   {: t:^ h:^ from:n :}
   SLOTS from ?do
      i h HEAP-INDEX !
      NULLABLE:NONE h NULLABLE:SOME t i SLOT atomic-cas NULLABLE:NONE = if
         true unloop exit
      then
   loop
   false ;

\ A held record.
: NEW-RECORD ( -- ^heap )
   RECORD-BYTES map-anon 0< if
      drop RECORD-BYTES s" a heap record" REJECTION:MAP-PASS
   then >HEAP {: h:^ :}
   HELD h HEAP-CLAIM !
   h ;

\ A record for a take of n bytes: an unheld one claimed, else a new one;
\ with every slot held, rejected as a failed mapping is.
: CLAIM ( n -- ^heap )
   {: len:n :}
   TABLE@ {: t:^ :}
   t SCAN {: found from:n :}
   found MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   from SLOTS < if
      NEW-RECORD {: h:^ :}
      t h from PUBLISH if h exit then
      h byte-view RECORD-BYTES UNMAP
   then
   len s" a heap block" REJECTION:MAP-PASS ;

: BAND ( ^u8 -- ^nullable<heap> ) BLOCK-HEAP-ABI:HEAP-OFF + >BAND ;

\ The running region's heap, claimed by its first take of n bytes.
: OWN ( n -- ^heap )
   {: len:n :}
   data-base BYTE-VIEW BAND {: cell:^ :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   len CLAIM dup NULLABLE:SOME cell ! ;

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
\ fresh region reads zero already.
: TAKE ( n -- ^u8 )
   {: len:n :}
   len CHECK
   len ROUND {: want:n :}
   len OWN {: h:^ :}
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
   h want MAP-REGION {: b:^ :}
   h b want TRIM
   b PAYLOAD ;


\ Whether p's block, holding old bytes, now holds new where it lies, the added
\ bytes zeroed; false leaves it as it was. Another heap's block is not resized.
: REFIT ( ^u8 n n -- bool )
   {: p:^ old:n new:n :}
   new MOST > if false exit then
   p OWNER {: b:^ :}
   new ROUND {: want:n :}
   OWN@ MATCH nullable
      none OF ENDOF
      some OF {: h:^ :}
         h b MINE? if h b want ABSORB  h b want TRIM then
      ENDOF
   ;MATCH
   want b SIZE-OF > if false exit then
   new old > if p old + new old - >span ARENA-ZERO then
   true ;


\ A block of the running region's heap is put; another heap's is pushed on
\ that heap's REMOTE, which is then settled.
: FREE ( ^u8 -- )
   OWNER {: b:^ :}
   OWN@ MATCH nullable
      none OF ENDOF
      some OF dup b MINE? if b PUT exit then drop ENDOF
   ;MATCH
   b HEAP-OF MATCH nullable
      none OF
         s" block heap: FREE of a block TAKE did not give"
         EXIT-STATUS:INTERNAL die
      ENDOF
      some OF dup b PUSH  SETTLE ENDOF
   ;MATCH ;


\ Lets go of the heap of the region at the base, if it has one, for the next
\ claimer, then settles it.
: RELEASE ( ^u8 -- )
   BAND {: cell:^ :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF NULLABLE:NONE cell !  dup LET-GO  SETTLE ENDOF
   ;MATCH ;

seal-package
;package
