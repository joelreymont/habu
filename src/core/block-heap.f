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
\ MIN-BLOCK. A region is REGION-BYTES; a request of MAP-MIN or more is a mapping
\ of its own, in no heap.
\
\ On Linux a free block of DROP-MIN or more gives its whole pages back once
\ DROP-MIN bytes of it were freed since they last went back, at the free of a
\ block of SMALL or more. So a task that waits keeps less than DROP-MIN of it and
\ the part pages at its ends, but for what frees of less than SMALL left and the
\ block held back below. Frees beside it make one system call for each DROP-MIN
\ freed, two where another region freed the block. What goes back costs its next
\ writer a page fault for each page.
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
\ A region holds back the block of its heap it freed last, so a take of its
\ size answers it with no work on the lists: to the heap and the machine below
\ it is a block not freed yet, freed by the region's next free of a block it
\ holds back, by a take the lists cannot serve, by a growth in place or at the
\ region's end, and never held back where it alone would keep a region beside the kept one, nor when it
\ holds PUT-MIN or more.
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
EXPORT BOOT:block-note

\ prev: the block before, none for the first; size: payload bytes, FREE-BIT
\ and the heap's index or'ed in; next-free, prev-free: links in the payload;
\ dirty: in a free block of COUNTED or more, the bytes of it freed since its
\ pages last went back, a bound once some of it was taken; any value is safe.
STRUCTURE block DERIVE addr
   FIELD prev nullable<block>
   FIELD size n
   FIELD next-free nullable<block>
   FIELD prev-free nullable<block>
   FIELD dirty n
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
\ A request of MAP-MIN or more is a mapping of its own, which a free unmaps and
\ Linux grows without a copy; elsewhere only one no region holds: past the
\ least size of a region's top class a class rounded up is past FL-COUNT's
\ levels. test/wasm/heap-test.f's mean is 1.37 with Linux's bound, 1.26 so.
HB-TARGET-LINUX? [if] 128 1024 * constant MAP-MIN [then]
HB-TARGET-LINUX? 0= [if]
REGION-BYTES  REGION-BYTES SL-BITS 1+ rshift  -  1+ constant MAP-MIN
[then]

\ A free block holds less than a region, so elsewhere none gives pages back.
\ 1,200 tasks that each waited on a reply peaked at 301 MB with 64 KiB and 244
\ with 32 or 16, for the same CPU time; 16 halves what each may keep. The cost is
\ in loops: two blocks of 16 to 24 KiB taken, written and freed in turn, or a
\ text grown by doubling to 16 KiB and freed, take 2 to 3 times as long as with
\ 64, a batch of 3000-byte blocks 1.6 times.
HB-TARGET-LINUX? [if] 16 1024 * constant DROP-MIN [then]
HB-TARGET-LINUX? 0= [if] REGION-BYTES constant DROP-MIN [then]
\ The least block a free lists at once. A smaller one is held back with its
\ pages, so a loop that takes and frees it faults none in again.
HB-TARGET-LINUX? [if] 64 1024 * constant PUT-MIN [then]
HB-TARGET-LINUX? 0= [if] REGION-BYTES constant PUT-MIN [then]
\ The least free block that holds its dirty bytes' count, after its links.
HB-TARGET-LINUX? [if] GRAIN 2 * constant COUNTED [then]
HB-TARGET-LINUX? 0= [if] DROP-MIN constant COUNTED [then]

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


\ Gives a span's pages back; they read zero where touched again.
HB-TARGET-LINUX? [if]
EXPORT HEAP:madvise
4 constant MADV-DONTNEED   \ include/uapi/asm-generic/mman-common.h

: DROP-PAGES ( ^u8 n -- ) MADV-DONTNEED madvise drop ;
[then]
HB-TARGET-LINUX? 0= [if] : DROP-PAGES ( ^u8 n -- ) 2drop ; [then]

HB-TARGET-LINUX? [if]
EXPORT BOOT:page-bytes

\ Gives back the whole pages inside a free block, past its links and dirty.
: DROP-INSIDE ( ^block -- )
   {: b:^ :}
   page-bytes 1- {: mask:n :}
   b PAYLOAD 3 cells + {: from:^ :}
   from NULL-PTR - negate mask and {: skip:n :}
   b NEXT BLOCK> from -  skip -  mask invert and {: whole:n :}
   whole 0 > if from skip + whole DROP-PAGES then ;
[then]
HB-TARGET-LINUX? 0= [if] : DROP-INSIDE ( ^block -- ) drop ; [then]

\ The heap's own whole mappings are refused only where the program locked their
\ pages: the span then stays mapped.
: UNMAP ( ^u8 n -- ) munmap drop ;


\ A region of a heap, as one used block before its end header; none when the
\ system maps none.
: NEW-REGION ( ^heap -- nullable<block> )
   {: h:^ :}
   REGION-BYTES map-anon 0< if drop NULLABLE:NONE exit then
   >BLOCK {: b:^ :}
   NULLABLE:NONE b BLOCK-PREV !
   REGION-BYTES HEAD 2 * -  h HEAP-INDEX @ INDEX-SHIFT lshift or  b BLOCK-SIZE !
   b NEXT {: end:^ :}
   b NULLABLE:SOME  dup end BLOCK-PREV !
   0 end BLOCK-SIZE ! ;

: MAP-REGION ( ^heap -- ^block )
   NEW-REGION MATCH nullable
      none OF REGION-BYTES s" a heap block" REJECTION:MAP-PASS ENDOF
      some OF ENDOF
   ;MATCH ;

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


\ The dirty bytes of a free block, at most all it holds; one with no room to
\ count them is all dirty.
: DIRTY ( ^block -- n )
   {: b:^ :}
   b SIZE-OF dup COUNTED >= if b BLOCK-DIRTY @ min then ;


\ Marks a block with n dirty bytes free and merges it with each free neighbour;
\ answers the merged block, on no list, and its dirty bytes.
: MERGE ( ^heap ^block n -- ^block n )
   {: h:^ b:^ n:n :}
   b NEXT {: next:^ :}
   n  next FREE? if
      next DIRTY +
      h next REMOVE
      b SIZE-OF HEAD + next SIZE-OF + b SIZE!
      b NULLABLE:SOME b NEXT BLOCK-PREV !
   then
   b BLOCK-PREV @ MATCH nullable
      none OF ENDOF
      some OF {: prev:^ :} prev FREE? if
         prev DIRTY +
         h prev REMOVE
         prev SIZE-OF HEAD + b SIZE-OF + prev SIZE!
         prev NULLABLE:SOME prev NEXT BLOCK-PREV !
         prev SIZE-OF FREE-BIT or prev SIZE!
         prev swap exit
      then ENDOF
   ;MATCH
   b SIZE-OF FREE-BIT or b SIZE!
   b swap ;


\ Lists a free block with n dirty bytes.
: LIST ( ^heap ^block n -- )
   {: h:^ b:^ n:n :}
   b SIZE-OF COUNTED >= if n b BLOCK-DIRTY ! then
   h b INSERT ;


\ Gives the pages of a free block with n dirty bytes back when both are
\ DROP-MIN or more; answers the bytes then dirty.
: GIVE-BACK ( ^block n -- n )
   {: b:^ n:n :}
   b SIZE-OF n min DROP-MIN < if n exit then
   b DROP-INSIDE 0 ;


\ Cuts a used block to a size; answers the used block after it that holds the
\ remainder, none for one less than MIN-BLOCK.
: CUT ( ^block n -- nullable<block> )
   {: b:^ len:n :}
   b SIZE-OF len - {: spare:n :}
   spare MIN-BLOCK < if NULLABLE:NONE exit then
   b PAYLOAD len + >BLOCK {: rest:^ :}
   b NULLABLE:SOME rest BLOCK-PREV !
   spare HEAD -  b TAG or  rest BLOCK-SIZE !
   len b SIZE!
   rest NULLABLE:SOME  dup rest NEXT BLOCK-PREV ! ;


\ Cuts a used block to a size, listing the remainder with n dirty bytes; it
\ follows the block, so it is never a whole region.
: TRIM ( ^heap ^block n n -- )
   {: h:^ b:^ len:n n:n :}
   b len CUT MATCH nullable
      none OF ENDOF
      some OF h h rot n MERGE LIST ENDOF
   ;MATCH ;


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
\ block again unmapped unless the lists keep it. A free of less than SMALL
\ gives no pages back: if it did, rounds of 1024 takes of 64 bytes and their
\ frees would cost half as much again.
: PUT ( ^heap ^block -- )
   {: h:^ u:^ :}
   u SIZE-OF {: len:n :}
   h u  len HEAD +  MERGE {: b:^ n:n :}
   b BLOCK-PREV @ MATCH nullable
      none OF
         b NEXT END? if h b KEEP? 0= if b UNMAP-REGION exit then then
      ENDOF
      some OF drop ENDOF
   ;MATCH
   h b  len SMALL < if n else b n GIVE-BACK then  LIST ;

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

HB-TARGET-LINUX? [if]
\ The kept region is left to LET-GO, which unmaps it.
: DROP-LIST ( ^heap n -- )
   {: h:^ idx:n :}
   h idx HEADS @ begin MATCH nullable
      none OF exit ENDOF
      some OF {: b:^ :}
         b NULLABLE:SOME h HEAP-KEPT @ <> if b DROP-INSIDE then
         b BLOCK-NEXT-FREE @
      ENDOF
   ;MATCH again ;

: DROP-FREE ( ^heap -- )
   {: h:^ :}
   FL-COUNT SL-COUNT *  page-bytes CLASS nip ?do h i DROP-LIST loop ;
[then]
HB-TARGET-LINUX? 0= [if] : DROP-FREE ( ^heap -- ) drop ; [then]

\ The cell of the region at a base that holds the block it holds back.
: LAST-CELL ( ^u8 -- ^nullable<block> ) BLOCK-HEAP-ABI:LAST-OFF + >LINKS ;

: LAST ( -- ^nullable<block> ) data-base BYTE-VIEW LAST-CELL ;

\ Frees the block a region's cell holds back, if any.
: FREE-LAST ( ^heap ^nullable<block> -- )
   {: h:^ cell:^ :}
   cell @  NULLABLE:NONE cell !
   MATCH nullable
      none OF ENDOF
      some OF h swap PUT ENDOF
   ;MATCH ;

\ Whether a used block is the only one of its region.
: ALONE? ( ^block -- bool )
   {: b:^ :}
   b BLOCK-PREV @ MATCH nullable
      none OF ENDOF
      some OF {: prev:^ :}
         prev FREE? 0= if false exit then
         prev BLOCK-PREV @ NULLABLE:NONE <> if false exit then
      ENDOF
   ;MATCH
   b NEXT dup FREE? if NEXT then END? ;

\ Frees a block of the region's heap that holds PUT-MIN or more, else holds it
\ back and frees the one held before; then frees the one held back where it
\ alone would keep a second region beside the one the lists keep.
: HOLD-BACK ( ^heap ^block -- )
   {: h:^ b:^ :}
   LAST {: cell:^ :}
   b SIZE-OF PUT-MIN >= if h b PUT else
      h cell FREE-LAST  b NULLABLE:SOME cell !
   then
   h HEAP-KEPT @ NULLABLE:NONE = if exit then
   cell @ MATCH nullable
      none OF ENDOF
      some OF ALONE? if h cell FREE-LAST then ENDOF
   ;MATCH ;

\ Whether a used block holds a size with no remainder a cut would list.
: SUITS? ( ^block n -- bool ) swap SIZE-OF swap -  GRAIN invert and  0= ;

\ The first block holding a size; when the lists have none, the one held back
\ and REMOTE's go onto them. None when that is not enough.
: SEARCH ( ^heap n -- nullable<block> )
   {: h:^ len:n :}
   h len FIND dup MATCH nullable
      none OF ENDOF
      some OF drop exit ENDOF
   ;MATCH drop
   h LAST FREE-LAST
   h DRAIN
   h len FIND ;

\ Grows a block of the heap into a free next block when the two hold a size.
: ABSORB ( ^heap ^block n -- )
   {: h:^ b:^ want:n :}
   b NEXT {: next:^ :}
   want b SIZE-OF > next FREE? and if
      b SIZE-OF HEAD + next SIZE-OF + want >= if
         next DIRTY {: n:n :}
         h next REMOVE
         b SIZE-OF HEAD + next SIZE-OF + b SIZE!
         b NULLABLE:SOME b NEXT BLOCK-PREV !
         h b want n TRIM
      then
   then ;

\ Cuts a used block of the heap to a size, freeing the remainder.
: SHRINK ( ^heap ^block n -- )
   CUT MATCH nullable
      none OF drop ENDOF
      some OF PUT ENDOF
   ;MATCH ;

\ A mapped block's bytes past its size read zero, so what it gains is never
\ stored: zeroes those from new to old that its mapping holds.
: CLEAR-CUT ( ^u8 n n -- )
   {: p:^ old:n new:n :}
   p OWNER MAPPED-SIZE old min {: end:n :}
   end new > if p new + end new - >span ARENA-ZERO then ;

\ The block the region holds back when it suits a size, held back no more.
: TAKE-LAST ( n -- nullable<block> )
   {: want:n :}
   LAST {: cell:^ :}
   cell @ dup MATCH nullable
      none OF ENDOF
      some OF want SUITS? if NULLABLE:NONE cell ! else drop NULLABLE:NONE then ENDOF
   ;MATCH ;

\ A used block's payload, its first n bytes zeroed.
: CLEARED ( ^block n -- ^u8 ) {: b:^ n:n :}
   b PAYLOAD  dup n >span ARENA-ZERO ;

\ A block of len bytes, want rounded, that read zero: one that held others is
\ cleared, one from a fresh mapping reads zero already.
: GET ( n n -- ^u8 )
   {: len:n want:n :}
   want MAP-MIN >= if want MAP-BLOCK exit then
   want TAKE-LAST MATCH nullable
      none OF ENDOF
      some OF len CLEARED exit ENDOF
   ;MATCH
   OWN {: h:^ :}
   h want SEARCH MATCH nullable
      none OF ENDOF
      some OF {: b:^ :}
         b DIRTY {: n:n :}
         h b REMOVE  b SIZE-OF b SIZE!  h b want n TRIM
         b len CLEARED exit
      ENDOF
   ;MATCH
   h MAP-REGION {: b:^ :}
   h b want 0 TRIM
   b PAYLOAD ;

public

\ A block of n bytes, zeroed. The note is not the last call, which would be a
\ jump, so TAKE's frame names it to the memory profiler.
: TAKE ( n -- ^u8 )
   {: len:n :}
   len CHECK
   len len ROUND GET {: p:^ :}
   p len block-note  p ;


\ Whether p's block, of old bytes, holds new where it lies, the added bytes
\ zeroed; a mapped block holds only a size that maps as many pages.
: REFIT ( ^u8 n n -- bool )
   {: p:^ old:n new:n :}
   new MOST > if false exit then
   p OWNER {: b:^ :}
   new ROUND {: want:n :}
   b MAPPED? if
      want MAPPING  b MAPPED-SIZE HEAD +  <> if false exit then
      p old new CLEAR-CUT
   else
      OWN@ MATCH nullable
         none OF ENDOF
         some OF {: h:^ :}
            h b MINE? if
               want b SIZE-OF > if h LAST FREE-LAST then
               h b want ABSORB  h b want SHRINK
            then
         ENDOF
      ;MATCH
      want b SIZE-OF > if false exit then
      new old > if p old + new old - >span ARENA-ZERO then
   then
   p new block-note
   true ;


\ A mapped block is unmapped; a block of the running region's heap is held
\ back; another heap's is pushed on that heap's REMOTE, which is then settled,
\ with the pages of one of DROP-MIN or more given back first, as its holder may
\ wait long before it drains.
: FREE ( ^u8 -- )
   {: p:^ :}
   p 0 block-note
   p OWNER {: b:^ :}
   b MAPPED? if b BLOCK>  b MAPPED-SIZE HEAD +  UNMAP exit then
   OWN@ MATCH nullable
      none OF ENDOF
      some OF dup b MINE? if b HOLD-BACK exit then drop ENDOF
   ;MATCH
   b SIZE-OF DROP-MIN >= if b DROP-INSIDE then
   b HEAP-OF dup b PUSH  SETTLE ;


\ Lets go of the heap of the region at the base, if it has one, the block it
\ held back freed, settles it and pushes it on the free stack for the next
\ claimer. A region another's block keeps mapped gives its free pages back.
: RELEASE ( ^u8 -- )
   {: base:^ :}
   base BAND {: cell:^ :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF
         NULLABLE:NONE cell !
         dup base LAST-CELL FREE-LAST
         dup DRAIN  dup DROP-FREE
         dup LET-GO  dup SETTLE  HEAP-INDEX @ FREE-PUSH
      ENDOF
   ;MATCH ;

private

\ A mapped block's mapping resized to hold want bytes, moved where it cannot
\ grow; a failed mremap leaves it. Its note goes before its address can be
\ another thread's.
: REMAP ( ^u8 n n -- ^u8 )
   {: p:^ old:n want:n :}
   p OWNER {: b:^ :}
   want MAPPING {: bytes:n :}
   p 0 block-note
   b BLOCK>  b MAPPED-SIZE HEAD +  bytes mremap 0< if
      drop p old block-note
      bytes s" a heap block" REJECTION:MAP-PASS
   then >BLOCK {: at:^ :}
   bytes HEAD -  MAPPED-BIT or  at BLOCK-SIZE !
   at PAYLOAD ;

\ The block at at, given p's first n bytes; p is freed.
: MOVED ( ^u8 ^u8 n -- ^u8 )
   {: p:^ at:^ n:n :}
   p at n BYTE-COPY  p FREE  at ;

\ Whether TAKE answers a block of a rounded size with no mapping that can be
\ refused: a heap with no free block for it lists a new region. A region with
\ no heap yet says no, as the claim of one may map.
: ROOM? ( n -- bool )
   {: want:n :}
   want MAP-MIN >= if false exit then
   OWN@ MATCH nullable
      none OF false ENDOF
      some OF {: h:^ :}
         h want SEARCH MATCH nullable
            none OF
               h NEW-REGION MATCH nullable
                  none OF false ENDOF
                  some OF h h rot 0 MERGE LIST true ENDOF
               ;MATCH
            ENDOF
            some OF drop true ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ A mapped block resized past its pages or to fewer, mapped still.
: REMAPPED ( ^u8 n n -- ^u8 )
   {: p:^ old:n new:n :}
   p old new ROUND REMAP {: at:^ :}
   at old new CLEAR-CUT  at ;

\ A mapped block cut to a size below MAP-MIN moves into the heap, or keeps its
\ mapping when that has no room: a shrink asks for nothing it can be refused.
: CUT-MAPPED ( ^u8 n n -- ^u8 )
   {: p:^ old:n new:n :}
   new ROUND ROOM? if p  new TAKE  old new min  MOVED exit then
   p old new REMAPPED ;

: RESIZE-MAPPED ( ^u8 n n -- ^u8 )
   {: p:^ old:n new:n :}
   new MAP-MIN < if p old new CUT-MAPPED else p old new REMAPPED then ;

\ A region's block resized where it lies, or moved when that does not hold the
\ size or the size is a mapping's.
: RESIZE-HEAPED ( ^u8 n n -- ^u8 )
   {: p:^ old:n new:n :}
   new MAP-MIN < if p old new REFIT if p exit then then
   p  new TAKE  old new min  MOVED ;

: RESIZE-BLOCK ( ^u8 n n -- ^u8 )
   {: p:^ old:n new:n :}
   p OWNER MAPPED? 0= if p old new RESIZE-HEAPED exit then
   p old new REFIT if p exit then
   p old new RESIZE-MAPPED ;

\ p's block, of old bytes, resized to new, where it lies or moved, the added
\ bytes zeroed; a rejected one is left as it was. Noted here, over the note of
\ the word that did it, so the memory profiler finds RESIZE's caller next to
\ the block.
: RESIZE ( ^u8 n n -- ^u8 )
   {: p:^ old:n new:n :}
   new CHECK
   p old new RESIZE-BLOCK {: at:^ :}
   at new block-note  at ;
;package
