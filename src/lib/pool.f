\ pool.f - package POOL: a pool of entries of one type t, whose tasks claim
\ an entry, fill it, open it to other tasks by a handle and give it back.
\ No lock: each step is one atomic operation on one cell.
\
\ CONTRACT. An entry is in one of five states.
\ FREE: on the free stack; nobody writes it.
\ HELD: CLAIM answered its number; POOL hands it to no other caller, so its
\ holder may share it, and passes it to OPEN or RELEASE.
\ OPEN: OPEN answered its handle; a task holding the handle reaches it by
\ FIND, uncounted, or by USE, counted as a user until its hit ends. Any
\ holder of the handle may RETIRE it; the one call that wins closes it.
\ CLOSED: FIND, USE and RETIRE miss it; the uses inside it, the winning
\ RETIRE's own included, run on and nobody waits for them. The last of them
\ to end runs its `last` on the entry, which is that task's alone by then
\ and which `last` neither opens nor releases: POOL gives the entry back
\ whether `last` returns or throws.
\ SPENT: RELEASE found that its next generation would pass GEN-MAX;
\ nobody writes it again.
\ OPEN is called at most once per CLAIM. CLAIM does not zero an entry: the
\ claimer fills what it later reads.
\
\ STORAGE CLASS. CALLER-OWNED: a pool's header lives where its declarer
\ puts it, normally `TYPED-VARIABLE NAME POOL:pool<t> SCRATCH-ONLY`; all
\ zero is an empty pool and there is no init word. PROCESS-WIDE: the chunks
\ a pool maps, never unlinked or unmapped, and START, which is saved.
\
\ An entry's number counts on from its pool's first number, set once at the
\ pool's first claim from START, which every OPEN raises past its number;
\ START is saved, so a built program's pools start past every number its
\ build opened and a handle kept from the build names no entry. A claim
\ leaves START alone, so entries never opened leave a built program as it
\ was.
\ Entries are in chunks: chunk k holds 64 << k entries, as many as all the
\ chunks before it and 64 more, and directory slot k holds chunk k. Offset
\ o (the number less the first) is in slot k, the bit length of (o >> 6) + 1
\ less one, at o less the (2^k - 1) << 6 entries of the slots before. An
\ entry's slot is two hidden cells, the free-stack link and the state, then
\ the t's bytes rounded up to a cell; a ^t never reaches the hidden cells. A
\ fresh claim links its chunk before it takes its number, so every number
\ below the claimed count is mapped; entries never move.
require src/lib/error.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/adt/nullable.f

package POOL
private

-10180 constant E-FIRST
-10189 constant E-LAST

\ log2 of chunk 0's entries: a lookup shifts instead of dividing.
6 constant FIRST-SHIFT
32 constant GEN-SHIFT
$FFFFFFFF constant NUMBER-MASK
1 GEN-SHIFT lshift constant GEN-ONE
\ The last generation a handle holds while staying a positive cell.
$7FFFFFFF constant GEN-MAX

\ The slot of an offset.
: SLOT-OF ( n -- n )
   FIRST-SHIFT rshift 1+ leading-zeros 63 swap - ;

\ The offset of slot k's first entry.
: SLOT-BASE ( n -- n )
   1 swap lshift 1- FIRST-SHIFT lshift ;

: SLOT-ENTRIES ( n -- n )
   1 FIRST-SHIFT lshift swap lshift ;

\ A cell for each of 27 slots: NUMBER-MASK SLOT-OF is 26, so every 32-bit
\ offset has one. A number, so the check reads the directory's width.
216 constant DIR-BYTES
2 cells constant HIDDEN-BYTES

\ The first number the next pool takes.
variable START
1 START !

public

-10180 s" every 32-bit entry number is taken" ERROR:CODE E-FULL

\ A pool. first is 0 until the first claim; a dir cell holds its chunk's
\ address, 0 until the chunk is linked.
STRUCTURE pool<t> OPAQUE DERIVE addr
   FIELD free n
   FIELD unused n
   FIELD width n
   FIELD first n
   BUFFER dir DIR-BYTES
;STRUCTURE

private

CAST: >CELL ( n -- ^n )
CAST: >ENTRY ( n -- ^t )
CAST: CHUNK>N ( ^u8 -- n )

: DIR ( ^pool<t> n -- ^n ) {: pl:^ k:n :}
   pl POOL-DIR k cells SPAN:AT CELL-VIEW ;

: SLOT-BYTES ( width<t> -- n )
   width>n CELL 1- + CELL negate and HIDDEN-BYTES + ;

: CHUNK-BYTES ( ^pool<t> n -- NUMBER:alloc-byte-len )
   SLOT-ENTRIES swap POOL-WIDTH @ * MEM:BYTES-ALLOC-LEN ;

\ Chunk k, linked now when its slot holds none. A fresh mapping is zero;
\ a loser of the atomic-cas unmaps its own.
: CHUNK-AT ( ^pool<t> n -- n ) {: pl:^ k:n :}
   pl k DIR {: slot:^ :}
   slot atomic@ dup 0<> if exit then
   drop
   pl k CHUNK-BYTES MEM:ALLOC-BYTES {: bytes:^ len :}
   bytes CHUNK>N {: c:n :}
   0 c slot atomic-cas {: won:n :}
   won 0<> if bytes len MEM:RELEASE-BYTES won exit then
   c ;

\ Number n's slot, of a linked chunk.
: SLOT ( ^pool<t> n -- n ) {: pl:^ n:n :}
   n pl POOL-FIRST @ - {: o:n :}
   o SLOT-OF {: k:n :}
   o k SLOT-BASE -  pl POOL-WIDTH @ *
   pl k DIR atomic@ + ;

: LINK ( ^pool<t> n -- ^n )
   SLOT >CELL ;

: STATE ( ^pool<t> n -- ^n )
   SLOT CELL + >CELL ;

: GEN-OF ( n -- n )
   GEN-SHIFT rshift ;

: USERS ( n -- n )
   NUMBER-MASK and ;

\ The head after h with top as its top, its count one more.
: NEXT-HEAD ( n n -- n ) {: h:n top:n :}
   h NUMBER-MASK invert and  NUMBER-MASK 1+ +  top or ;

\ One pop from head h: the top number, 0 for an empty stack, and false
\ when another pop or push changed the head first.
: POP-FROM ( ^pool<t> n -- n bool ) {: pl:^ h:n :}
   h NUMBER-MASK and {: top:n :}
   top 0= if 0 true exit then
   pl top LINK @ {: below:n :}
   h  h below NEXT-HEAD  pl POOL-FREE atomic-cas h =
   top swap ;

: FREE-POP ( ^pool<t> -- n ) {: pl:^ :}
   begin pl pl POOL-FREE atomic@ POP-FROM 0= while drop repeat ;

\ One push of number n onto head h; false when it lost.
: PUSH-ONTO ( ^pool<t> n n -- bool ) {: pl:^ n:n h:n :}
   h NUMBER-MASK and  pl n LINK !
   h  h n NEXT-HEAD  pl POOL-FREE atomic-cas h = ;

: FREE-PUSH ( ^pool<t> n -- ) {: pl:^ n:n :}
   begin pl n pl POOL-FREE atomic@ PUSH-ONTO until ;

\ One raise of START from s to want; true once START needs none.
: RAISED? ( n n -- bool ) {: s:n want:n :}
   s want >= if true exit then
   s want START atomic-cas s = ;

: RAISE-START ( n -- )
   1+ {: want:n :}
   begin START atomic@ want RAISED? until ;

\ No chunk is linked before the first number is set, so every task
\ reads one.
: SET-FIRST ( ^pool<t> -- ) {: pl:^ :}
   pl POOL-FIRST atomic@ 0<> if exit then
   0 START atomic@ pl POOL-FIRST atomic-cas drop ;

\ Offset o, its chunk linked first, taken unless another claim took it.
: FRESH-AT ( ^pool<t> n -- bool ) {: pl:^ o:n :}
   o pl POOL-FIRST @ + NUMBER-MASK > if E-FULL throw then
   pl o SLOT-OF CHUNK-AT drop
   o o 1+ pl POOL-UNUSED atomic-cas o = ;

\ The next number never claimed.
: FRESH ( ^pool<t> -- n ) {: pl:^ :}
   begin pl POOL-UNUSED atomic@ dup pl swap FRESH-AT 0= while
      drop
   repeat
   pl POOL-FIRST @ + ;

\ The state cell of the entry a handle's number names, none when no claim
\ took the number.
: STATE-OF ( ^pool<t> n -- nullable<n> ) {: pl:^ h:n :}
   pl POOL-FIRST atomic@ {: first:n :}
   h NUMBER-MASK and {: n:n :}
   first 0= if NULLABLE:NONE exit then
   n first - {: o:n :}
   o 0< if NULLABLE:NONE exit then
   o pl POOL-UNUSED atomic@ >= if NULLABLE:NONE exit then
   pl n STATE NULLABLE:SOME ;

\ Whether a state cell shows an open generation: odd, as OPEN leaves it.
: OPEN-CELL? ( ^n -- bool ) {: cell:^ :}
   cell atomic@ GEN-OF 1 and 0<> ;

\ Whether state s shows handle h's generation, and that it is open.
: OPEN-GEN? ( n n -- bool ) {: s:n h:n :}
   h GEN-OF {: g:n :}
   g 1 and 0= if false exit then
   s GEN-OF g = ;

: HANDLE-ENTRY ( ^pool<t> n -- ^t )
   NUMBER-MASK and SLOT HIDDEN-BYTES + >ENTRY ;

: FIND-AT ( ^pool<t> n ^n -- nullable<t> ) {: pl:^ h:n cell:^ :}
   cell atomic@ h OPEN-GEN? 0= if NULLABLE:NONE exit then
   pl h HANDLE-ENTRY NULLABLE:SOME ;

\ Adds step while the cell shows the handle's open generation; false,
\ writing nothing, once it shows another.
: STEP ( ^n n n -- bool ) {: cell:^ h:n step:n :}
   cell atomic@
   begin dup h OPEN-GEN? while
      dup dup step + cell atomic-cas
      tuck = if drop true exit then
   repeat
   drop false ;

\ Whether a leave's old state is the last use of a closed entry: a closed
\ generation's count only falls, so exactly one leave reads it.
: LAST? ( n -- bool ) {: s:n :}
   s GEN-OF 1 and 0<> if false exit then
   s USERS 1 = ;

\ The number of slot k's entry whose t starts at address a, 0 when slot k's
\ chunk holds none. One unsigned compare bounds the offset both ways.
: NUMBER-IN ( ^pool<t> n n -- n ) {: pl:^ k:n a:n :}
   pl k DIR atomic@ {: c:n :}
   c 0= if 0 exit then
   pl POOL-WIDTH @ {: w:n :}
   a c - HIDDEN-BYTES - {: d:n :}
   d  k SLOT-ENTRIES w *  u< 0= if 0 exit then
   d w mod 0<> if 0 exit then
   d w /  k SLOT-BASE +  pl POOL-FIRST @ + ;

public

\ A number that is the caller's alone: the free stack's top, else the next
\ number never claimed. A number past $FFFFFFFF is E-FULL.
: CLAIM ( ^pool<t> width<t> -- n ) {: pl:^ w :}
   w SLOT-BYTES pl POOL-WIDTH !
   pl SET-FIRST
   pl FREE-POP dup 0<> if exit then
   drop pl FRESH ;

\ The entry of a number the caller holds or scans, or of its handle; no check.
: AT ( ^pool<t> n -- ^t )
   HANDLE-ENTRY ;

\ The number of the entry at an address, or 0 when no entry of the pool
\ starts there.
: NUMBER-OF ( ^pool<t> ^t -- n ) {: pl:^ entry:^ :}
   entry PTR>N {: a:n :}
   DIR-BYTES CELL / 0 ?do
      pl i a NUMBER-IN dup 0<> if unloop exit then drop
   loop
   0 ;

\ The limit and start of a ?do over every number the pool ever claimed,
\ each mapped; the caller tells used entries by their own state.
: BOUNDS ( ^pool<t> -- n n ) {: pl:^ :}
   \ The count first: a claim sets the first number before it counts.
   pl POOL-UNUSED atomic@ {: o:n :}
   pl POOL-FIRST atomic@ {: first:n :}
   first o +  first ;

\ Gives back a held entry, unless its next odd generation would pass
\ GEN-MAX: then no handle could name its next fill, and it is spent.
: RELEASE ( ^pool<t> n -- ) {: pl:^ n:n :}
   pl n STATE atomic@ GEN-OF 1+ GEN-MAX > if exit then
   pl n FREE-PUSH ;

\ Makes a held, filled entry findable and answers its handle.
: OPEN ( ^pool<t> n -- n ) {: pl:^ n:n :}
   n RAISE-START
   GEN-ONE pl n STATE atomic-add GEN-OF 1+
   GEN-SHIFT lshift n or ;

\ The open entry a handle names, else none; any cell may be given.
: FIND ( ^pool<t> n -- nullable<t> ) {: pl:^ h:n :}
   pl h STATE-OF MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF pl h rot FIND-AT ENDOF
   ;MATCH ;

\ Whether the entry a number names is open: OPEN answered a handle of it
\ that no RETIRE has closed since; false for a number no claim took. The
\ answer lasts only while nothing opens or retires the entry: a caller that
\ does both under one lock reads it under that lock.
: OPEN? ( ^pool<t> n -- bool ) {: pl:^ n:n :}
   pl n STATE-OF MATCH nullable
      none OF false ENDOF
      some OF OPEN-CELL? ENDOF
   ;MATCH ;

private

\ Whether step was added to the state of the open entry a handle names.
: ENTERED? ( ^pool<t> n n -- bool ) {: pl:^ h:n step:n :}
   pl h STATE-OF MATCH nullable
      none OF false ENDOF
      some OF h step STEP ENDOF
   ;MATCH ;

: END-USE ( ^pool<t> n [ ^t -- ] -- ) {: pl:^ h:n last :}
   h NUMBER-MASK and {: n:n :}
   -1 pl n STATE atomic-add LAST? 0= if exit then
   [: pl n AT last execute ;] [: pl n RELEASE ;] finally ;

: RUN-USE ( R ^pool<t> n [ R ^t -- S ] [ ^t -- ] -- S )
   {: pl:^ h:n hit last :}
   [: pl h AT hit execute ;] [: pl h last END-USE ;] finally ;

: ENTER-RUN ( R ^pool<t> n n [ R ^t -- S ] [ R -- S ] [ ^t -- ] -- S )
   {: pl:^ h:n step:n hit miss last :}
   pl h step ENTERED? if pl h hit last RUN-USE else miss execute then ;

public

\ Runs hit on the open entry a handle names, counted as a user until hit
\ ends, else miss, writing nothing; last as the header's CLOSED says.
: USE ( R ^pool<t> n [ R &^t -- S ] [ R -- S ] [ &^t -- ] -- S )
   {: pl:^ h:n hit miss last :}
   pl h 1 hit miss last ENTER-RUN ;

\ Closes the handle's generation and runs hit as a use of its entry, else
\ miss, writing nothing, for a handle of no open entry; last as for USE.
: RETIRE ( R ^pool<t> n [ R &^t -- S ] [ R -- S ] [ &^t -- ] -- S )
   {: pl:^ h:n hit miss last :}
   pl h GEN-ONE 1+ hit miss last ENTER-RUN ;

;package
