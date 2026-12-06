\ rows.f - package ROWS: a table of rows of one type t, for a pool whose
\ tasks claim a row, fill it, open it to other tasks by a handle and give it
\ back. No lock: each step is one atomic operation on one cell.
\
\ CONTRACT. A row is in one of four states.
\ FREE: on the free stack; nobody touches it.
\ HELD: CLAIM or RETIRE answered its number; ROWS hands it to no other
\ caller, so its holder may share it, and passes it to OPEN or RELEASE.
\ OPEN: OPEN answered its handle; a task holding the handle reaches it by
\ FIND, uncounted, or by USE, counted as a user until its quotation ends.
\ Any holder of the handle may RETIRE it; the one call that wins holds the
\ row again, once no user is left.
\ SPENT: RELEASE found that its next generation would pass GEN-MAX;
\ nobody touches it again.
\ OPEN is called at most once per CLAIM: a row RETIRE answers is torn down
\ and RELEASEd, never opened again. A task inside a USE of a row must not
\ RETIRE it: RETIRE would wait for that use to end. CLAIM does not zero a
\ row: the claimer fills what it later reads.
\
\ STORAGE CLASS. CALLER-OWNED: a table's header lives where its declarer
\ puts it, normally `TYPED-VARIABLE NAME ROWS:table<t> SCRATCH-ONLY`; all
\ zero is an empty table and there is no init word. PROCESS-WIDE: the chunks
\ a table maps, never unlinked or unmapped, and START, which is saved.
\
\ A row's number counts on from its table's first number, set once at the
\ table's first claim from START, which every OPEN raises past its number;
\ START is saved, so a built program's tables start past every number its
\ build opened and a handle kept from the build names no row. A claim leaves
\ START alone, so rows never opened leave a built program as it was.
\ Rows are in chunks: chunk k holds 64 << k rows, as many as all the chunks
\ before it and 64 more, and directory slot k holds chunk k. Offset o (the
\ number less the first) is in slot k, the bit length of (o >> 6) + 1 less
\ one, at o less the (2^k - 1) << 6 rows of the slots before. A row's slot
\ is two hidden cells, the free-stack link and the state, then the t's
\ bytes rounded up to a cell; a ^t never reaches the hidden cells. A fresh
\ claim links its chunk before it takes its number, so every number below
\ the claimed count is mapped; rows never move.
\ The state cell holds the generation in its high half and the count of
\ users in its low 32 bits. OPEN adds 1 to the generation, making it odd;
\ RETIRE's atomic-cas adds 1 again, making it even, only while it is the
\ handle's, so one call wins the close. A handle is generation << 32 |
\ number. USE adds 1 to the users and keeps it only when the value it added
\ to shows the handle's open generation, so checking and counting are one
\ step; the winner of RETIRE waits until the users read 0.
\ The free stack's head holds its top number in the low 32 bits, 0 when
\ empty, and a count each pop and push adds one to above them, so a pop
\ whose top was popped and pushed again since its read loses its
\ atomic-cas.
require src/lib/error.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/adt/nullable.f
require src/lib/os-task.f

package ROWS
private

-10180 constant E-FIRST
-10189 constant E-LAST

\ log2 of chunk 0's rows: a lookup shifts instead of dividing.
6 constant FIRST-SHIFT
32 constant GEN-SHIFT
$FFFFFFFF constant NUMBER-MASK
1 GEN-SHIFT lshift constant GEN-ONE
\ The last generation a handle holds while staying a positive cell.
$7FFFFFFF constant GEN-MAX

\ The slot of an offset.
: SLOT-OF ( n -- n )
   FIRST-SHIFT rshift 1+ leading-zeros 63 swap - ;

\ The offset of slot k's first row.
: SLOT-BASE ( n -- n )
   1 swap lshift 1- FIRST-SHIFT lshift ;

: SLOT-ROWS ( n -- n )
   1 FIRST-SHIFT lshift swap lshift ;

\ A cell for each of 27 slots: NUMBER-MASK SLOT-OF is 26, so every 32-bit
\ offset has one. A number, so the check reads the directory's width.
216 constant DIR-BYTES
2 cells constant HIDDEN-BYTES

\ The first number the next table takes.
variable START
1 START !

public

-10180 s" every 32-bit row number is taken" ERROR:CODE E-FULL

\ A table. first is 0 until the first claim; a dir cell holds its chunk's
\ address, 0 until the chunk is linked.
STRUCTURE table<t> OPAQUE DERIVE addr
   FIELD free n
   FIELD unused n
   FIELD width n
   FIELD first n
   BUFFER dir DIR-BYTES
;STRUCTURE

private

CAST: >CELL ( n -- ^n )
CAST: >ROW ( n -- ^t )
CAST: CHUNK>N ( ^u8 -- n )

: DIR ( ^table<t> n -- ^n ) {: tb:^ k:n :}
   tb TABLE-DIR k cells SPAN:AT CELL-VIEW ;

: SLOT-BYTES ( width<t> -- n )
   width>n CELL 1- + CELL negate and HIDDEN-BYTES + ;

: CHUNK-BYTES ( ^table<t> n -- NUM:alloc-byte-len )
   SLOT-ROWS swap TABLE-WIDTH @ * MEM:BYTES-ALLOC-LEN ;

\ Chunk k, linked now when its slot holds none. A fresh mapping is zero;
\ a loser of the atomic-cas unmaps its own.
: CHUNK-AT ( ^table<t> n -- n ) {: tb:^ k:n :}
   tb k DIR {: slot:^ :}
   slot atomic@ dup 0<> if exit then
   drop
   tb k CHUNK-BYTES MEM:ALLOC-BYTES {: bytes:^ len :}
   bytes CHUNK>N {: c:n :}
   0 c slot atomic-cas {: won:n :}
   won 0<> if bytes len MEM:RELEASE-BYTES won exit then
   c ;

\ Number n's slot, of a linked chunk.
: SLOT ( ^table<t> n -- n ) {: tb:^ n:n :}
   n tb TABLE-FIRST @ - {: o:n :}
   o SLOT-OF {: k:n :}
   o k SLOT-BASE -  tb TABLE-WIDTH @ *
   tb k DIR atomic@ + ;

: LINK ( ^table<t> n -- ^n )
   SLOT >CELL ;

: STATE ( ^table<t> n -- ^n )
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
: POP-FROM ( ^table<t> n -- n bool ) {: tb:^ h:n :}
   h NUMBER-MASK and {: top:n :}
   top 0= if 0 true exit then
   tb top LINK @ {: below:n :}
   h  h below NEXT-HEAD  tb TABLE-FREE atomic-cas h =
   top swap ;

: FREE-POP ( ^table<t> -- n ) {: tb:^ :}
   begin tb tb TABLE-FREE atomic@ POP-FROM 0= while drop repeat ;

\ One push of number n onto head h; false when it lost.
: PUSH-ONTO ( ^table<t> n n -- bool ) {: tb:^ n:n h:n :}
   h NUMBER-MASK and  tb n LINK !
   h  h n NEXT-HEAD  tb TABLE-FREE atomic-cas h = ;

: FREE-PUSH ( ^table<t> n -- ) {: tb:^ n:n :}
   begin tb n tb TABLE-FREE atomic@ PUSH-ONTO until ;

\ One raise of START from s to want; true once START needs none.
: RAISED? ( n n -- bool ) {: s:n want:n :}
   s want >= if true exit then
   s want START atomic-cas s = ;

: RAISE-START ( n -- )
   1+ {: want:n :}
   begin START atomic@ want RAISED? until ;

\ No chunk is linked before the first number is set, so every task
\ reads one.
: SET-FIRST ( ^table<t> -- ) {: tb:^ :}
   tb TABLE-FIRST atomic@ 0<> if exit then
   0 START atomic@ tb TABLE-FIRST atomic-cas drop ;

\ Offset o, its chunk linked first, taken unless another claim took it.
: FRESH-AT ( ^table<t> n -- bool ) {: tb:^ o:n :}
   o tb TABLE-FIRST @ + NUMBER-MASK > if E-FULL throw then
   tb o SLOT-OF CHUNK-AT drop
   o o 1+ tb TABLE-UNUSED atomic-cas o = ;

\ The next number never claimed.
: FRESH ( ^table<t> -- n ) {: tb:^ :}
   begin tb TABLE-UNUSED atomic@ dup tb swap FRESH-AT 0= while
      drop
   repeat
   tb TABLE-FIRST @ + ;

\ The state cell of the row a handle's number names, none when no claim
\ took the number.
: STATE-OF ( ^table<t> n -- nullable<n> ) {: tb:^ h:n :}
   tb TABLE-FIRST atomic@ {: first:n :}
   h NUMBER-MASK and {: n:n :}
   first 0= if NULLABLE:NONE exit then
   n first - {: o:n :}
   o 0< if NULLABLE:NONE exit then
   o tb TABLE-UNUSED atomic@ >= if NULLABLE:NONE exit then
   tb n STATE NULLABLE:SOME ;

\ Whether state s shows handle h's generation, and that it is open.
: OPEN-GEN? ( n n -- bool ) {: s:n h:n :}
   h GEN-OF {: g:n :}
   g 1 and 0= if false exit then
   s GEN-OF g = ;

: HANDLE-ROW ( ^table<t> n -- ^t )
   NUMBER-MASK and SLOT HIDDEN-BYTES + >ROW ;

: FIND-AT ( ^table<t> n ^n -- nullable<t> ) {: tb:^ h:n cell:^ :}
   cell atomic@ h OPEN-GEN? 0= if NULLABLE:NONE exit then
   tb h HANDLE-ROW NULLABLE:SOME ;

\ Moves an open cell to its next generation; false when the handle's
\ generation was closed first. A change of users makes it try again.
: CLOSE ( ^n n -- bool ) {: cell:^ h:n :}
   cell atomic@
   begin dup h OPEN-GEN? while
      dup dup GEN-ONE + cell atomic-cas
      tuck = if drop true exit then
   repeat
   drop false ;

\ A yield has no failure to act on, so its answer is dropped.
: WAIT-USERS ( ^n -- ) {: cell:^ :}
   begin cell atomic@ USERS 0<> while OS-TASK:YIELD drop repeat ;

: RETIRE-AT ( ^n n -- n ) {: cell:^ h:n :}
   cell h CLOSE 0= if 0 exit then
   cell WAIT-USERS
   h NUMBER-MASK and ;

\ The cell of the row a handle names, its user count raised, or none and
\ the count left as it was.
: ENTER ( ^n n -- nullable<n> ) {: cell:^ h:n :}
   1 cell atomic-add h OPEN-GEN? if cell NULLABLE:SOME exit then
   -1 cell atomic-add drop
   NULLABLE:NONE ;

: DONE ( ^n -- )
   -1 swap atomic-add drop ;

: ENTER-OF ( ^table<t> n -- nullable<n> ) {: tb:^ h:n :}
   tb h STATE-OF MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF h ENTER ENDOF
   ;MATCH ;

: RUN-USE ( R ^n ^t [ R ^t -- S ] -- S ) {: cell:^ row:^ hit :}
   [: row hit execute ;] [: cell DONE ;] finally ;

\ The number of slot k's row whose t starts at address a, 0 when slot k's
\ chunk holds none. One unsigned compare bounds the offset both ways.
: NUMBER-IN ( ^table<t> n n -- n ) {: tb:^ k:n a:n :}
   tb k DIR atomic@ {: c:n :}
   c 0= if 0 exit then
   tb TABLE-WIDTH @ {: w:n :}
   a c - HIDDEN-BYTES - {: d:n :}
   d  k SLOT-ROWS w *  u< 0= if 0 exit then
   d w mod 0<> if 0 exit then
   d w /  k SLOT-BASE +  tb TABLE-FIRST @ + ;

public

\ A number that is the caller's alone: the free stack's top, else the next
\ number never claimed. A number past $FFFFFFFF is E-FULL.
: CLAIM ( ^table<t> width<t> -- n ) {: tb:^ w :}
   w SLOT-BYTES tb TABLE-WIDTH !
   tb SET-FIRST
   tb FREE-POP dup 0<> if exit then
   drop tb FRESH ;

\ The row of a number the caller holds, or of a handle of it; no check.
: AT ( ^table<t> n -- ^t )
   HANDLE-ROW ;

\ The number of the row at an address, or 0 when no row of the table
\ starts there.
: NUMBER-OF ( ^table<t> ^t -- n ) {: tb:^ row:^ :}
   row PTR>N {: a:n :}
   DIR-BYTES CELL / 0 ?do
      tb i a NUMBER-IN dup 0<> if unloop exit then drop
   loop
   0 ;

\ Gives back a held row, unless its next odd generation would pass GEN-MAX:
\ then no handle could name its next fill, and it is spent.
: RELEASE ( ^table<t> n -- ) {: tb:^ n:n :}
   tb n STATE atomic@ GEN-OF 1+ GEN-MAX > if exit then
   tb n FREE-PUSH ;

\ Makes a held, filled row findable and answers its handle. An add, not a
\ store: a stale USE may be moving the users half.
: OPEN ( ^table<t> n -- n ) {: tb:^ n:n :}
   n RAISE-START
   GEN-ONE tb n STATE atomic-add GEN-OF 1+
   GEN-SHIFT lshift n or ;

\ The open row a handle names, else none; any cell may be given.
: FIND ( ^table<t> n -- nullable<t> ) {: tb:^ h:n :}
   tb h STATE-OF MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF tb h rot FIND-AT ENDOF
   ;MATCH ;

\ Closes the handle's generation and answers its row's number, held again
\ once no user is left; 0, touching nothing, for a handle of no open row.
: RETIRE ( ^table<t> n -- n ) {: tb:^ h:n :}
   tb h STATE-OF MATCH nullable
      none OF 0 ENDOF
      some OF h RETIRE-AT ENDOF
   ;MATCH ;

\ Runs hit on the open row a handle names, counted as a user until hit
\ returns or throws, so RETIRE waits for it; else runs miss.
: USE ( R ^table<t> n [ R ^t -- S ] [ R -- S ] -- S )
   {: tb:^ h:n hit miss :}
   tb h ENTER-OF MATCH nullable
      none OF miss execute ENDOF
      some OF tb h HANDLE-ROW hit RUN-USE ENDOF
   ;MATCH ;

;package
