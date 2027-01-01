\ Ten tests of the block heap's claims. Two tasks hand each other every
\ block they take, each into two banks, so a side's next takes, a list miss
\ and a drain of its REMOTE, race the other side's pushes onto it; then main
\ frees half the blocks each finished task kept, pushes that claim the unheld
\ records, and the rest after. A task parked on a semaphore keeps main's free
\ on its REMOTE until it ends. A task ends while another frees its blocks, so
\ pushes race the join's drain and unclaim. After each test the records are
\ unheld, their REMOTEs empty, their kept regions none, and every
\ free block of their regions is on exactly one list of its own heap. A task
\ whose only take is a large block, a mapping of its own, claims no record,
\ and another task frees the block. Parked tasks that held records at once,
\ freed by main and joined, leave records new tasks claim without making
\ more. A task whose SB text stays in its band claims no record. A task grows
\ SB to 2 MiB, its text keeping its bytes, and its join frees the blocks the
\ text left. Tasks that watch a cell and end without clearing give their
\ watch tables back. A task that grew a block over its whole region and freed
\ it leaves no block listed. An idle task that freed 4 MiB of blocks, in
\ either order, keeps one region. The offsets below are src/core/block-heap.f's heap
\ record and table header on a 64-bit target.
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/sort.f
require src/habu/debug-watch.f

package HEAP-REMOTE-TEST
private

CAST: >CELL ( n -- ^n )
CAST: P>N ( ^u8 -- n )
CAST: N>P ( n -- ^u8 )

10000 constant ROUNDS
4 constant HANDED                   \ blocks each task takes a round
2 constant BANKS                    \ rounds of a side's blocks in OUT at once
200 constant KEEP                   \ blocks each task keeps for main
100 constant ENDS                   \ tasks ended while their blocks are freed
1024 constant ENDED-N               \ blocks each of them takes
1000 constant POLLS
$200000 constant SB-BYTES           \ the text the grown task builds
8 constant RECS
20 constant INDEX-SHIFT
-1 INDEX-SHIFT lshift constant INDEX-MASK
INDEX-MASK 15 or invert constant SIZE-MASK
13 constant FL-COUNT
16 constant SL-COUNT
FL-COUNT SL-COUNT * constant LISTS
0 constant CLAIM-OFF
8 constant REMOTE-OFF
128 constant INDEX-OFF
136 constant FL-MAP-OFF
144 constant KEPT-OFF
152 constant MAPS-OFF
MAPS-OFF FL-COUNT cells + 127 + -128 and constant HEADS-OFF
1920 constant RECORD-BYTES
5 constant FIRST-SHIFT              \ chunk 0 holds 32 records
128 constant UNUSED-OFF
136 constant DIR-OFF
100 constant PARKS                  \ parked tasks holding a record each
0 constant UNHELD
1 constant HELD
$200000 constant BIG                \ a large block's bytes
100 constant WATCHES                \ watching tasks each task record runs

2 TYPED-BUFFER SENT n               \ rounds each side has handed over
2 TYPED-BUFFER GOT n                \ rounds each side has freed
HANDED BANKS * 2 * TYPED-BUFFER OUT n
KEEP 2 * TYPED-BUFFER KEPT n
2 TYPED-BUFFER CLAIMED n            \ each side's claim, read while it runs
RECS TYPED-BUFFER REC n
ENDED-N TYPED-BUFFER ENDED n
200000 TYPED-BUFFER ENTRIES n
20000 TYPED-BUFFER REGIONS n
variable RECS-N
variable ENTRIES-N
variable REGIONS-N
variable FREE-N
variable BAD
variable PREV
variable CUR
variable WAS-FREE
variable LO
variable HI
variable SEED
variable ENDED-REC
variable BIG-P
PARKS TYPED-BUFFER PARKERS ^n
PARKS TYPED-BUFFER PARKED-P n       \ each parked task's block
1 TYPED-BUFFER WATCHED n            \ the cell the watchers watch

TASK:MIN-STACK TASK:TASK WORKER-A
TASK:MIN-STACK TASK:TASK WORKER-B
TASK:SEMAPHORE TAKEN                \ the task's blocks are in place
TASK:SEMAPHORE GO                   \ the task may end

: AT ( n -- n ) >CELL @ ;
: FAIL ( str n -- ) {: s:str v:n :} s type space v . cr 1 BAD +! ;

: LOG2 ( n -- n ) leading-zeros 63 swap - ;

: TABLE ( -- n ) DATA-VA BLOCK-HEAP-ABI:RECORDS-CELL + AT ;
: UNUSED ( -- n ) TABLE UNUSED-OFF + AT ;

\ Record n through the directory: chunk k holds 32 << k records.
: REC-AT ( n -- n )
   {: n:n :}
   n FIRST-SHIFT rshift 1+ LOG2 {: k:n :}
   1 k lshift 1- FIRST-SHIFT lshift {: base:n :}
   TABLE DIR-OFF + k cells + AT  n base - RECORD-BYTES *  + ;

\ The record of the heap whose take answered the payload.
: RECORD ( n -- n ) 8 - AT INDEX-SHIFT rshift REC-AT ;

: RAND ( n -- n ) 6364136223846793005 * 1442695040888963407 + ;
\ Up to 2000 bytes, every 997th take a large block, a mapping of its own, and
\ every 97th one of 64 to 128 KiB, whose free gives pages back.
: SIZE ( n n -- n )
   {: x:n k:n :}
   k 997 mod 0= if $180000 exit then
   k 97 mod 0= if x 33 rshift $FFF0 mod $10000 + exit then
   x 33 rshift 2000 mod 1+ ;

\ Side s's task.
: WORKER ( n -- ^n ) 0= if WORKER-A else WORKER-B then ;

\ Side s's slot k of round r in OUT.
: SLOT ( n n n -- n )
   {: s:n r:n k:n :}
   s BANKS * r BANKS mod + HANDED * k + ;

\ Side s's takes of round r; answers the next seed.
: FILL ( n n n -- n )
   {: s:n r:n x:n :}
   x HANDED 0 ?do
      RAND dup r HANDED * i + SIZE BLOCK-HEAP:TAKE P>N  s r i SLOT OUT !
   loop ;

: EMPTY ( n n -- )
   {: s:n r:n :}
   HANDED 0 ?do s r i SLOT OUT @ N>P BLOCK-HEAP:FREE loop ;

\ Each round side s takes into a bank once the other side has freed what it
\ held, hands the blocks over and frees the other side's.
: SIDE ( n n -- )
   {: s:n seed:n :}
   1 s - {: o:n :}
   seed
   ROUNDS 0 ?do
      o GOT i 1+ BANKS -  o WORKER TEST-WAIT:FOR-CELL
      s i rot FILL
      i 1+ s SENT atomic!
      o SENT i 1+  o WORKER TEST-WAIT:FOR-CELL
      o i EMPTY
      i 1+ s GOT atomic!
   loop
   KEEP 0 ?do RAND dup i SIZE BLOCK-HEAP:TAKE P>N  s KEEP * i + KEPT ! loop
   drop
   s KEEP * 1+ KEPT @ RECORD {: rec:n :}
   rec s REC !
   rec CLAIM-OFF + AT s CLAIMED ! ;

: WORK-A ( -- ) 0 12345 SIDE  0 TASK:RETURN ;
: WORK-B ( -- ) 1 67890 SIDE  0 TASK:RETURN ;

\ Takes one block for main, then parks until main has read its REMOTE.
: PARK ( -- )
   64 BLOCK-HEAP:TAKE P>N 0 ENDED !
   TAKEN TASK:SIGNAL-SEM
   GO TASK:WAIT-SEM
   0 TASK:RETURN ;

\ Takes ENDED-N blocks and ends once the freer has freed half of them.
: ENDER ( -- )
   SEED @  ENDED-N 0 ?do RAND dup i SIZE BLOCK-HEAP:TAKE P>N i ENDED ! loop drop
   1 ENDED @ RECORD ENDED-REC !
   TAKEN TASK:SIGNAL-SEM
   GO TASK:WAIT-SEM
   0 TASK:RETURN ;

\ Reads the ender's claim until its join unclaims it, at most POLLS times.
: POLL ( -- )
   ENDED-REC @ CLAIM-OFF + >CELL {: claim:^ :}
   POLLS 0 ?do claim atomic@ UNHELD = if unloop exit then loop ;

\ Frees half the ender's blocks while it runs, the rest each after a POLL, so
\ they straddle its join's drain and unclaim instead of all preceding it.
: FREER ( -- )
   TAKEN TASK:WAIT-SEM
   ENDED-N 0 ?do
      i ENDED-N 2 / = if GO TASK:SIGNAL-SEM then
      i ENDED @ N>P BLOCK-HEAP:FREE
      i ENDED-N 2 / >= if POLL then
   loop
   0 TASK:RETURN ;

: PATTERN ( -- str ) s" 0123456789abcdef" ;

: PATTERNED? ( str -- bool ) {: t:str :}
   t STR:LEN 0 ?do
      t STR:DATA i + c@  PATTERN STR:DATA i 16 mod + c@ <> if
         unloop false exit
      then
   loop true ;

variable MOVED-A                    \ the text the first move left, as n
variable MOVED-U

\ Doubles SB's text until a growth moves it out of where a fresh task's text
\ starts, then to SB-BYTES, and names its heap's record. Answers the sum of 1
\ when the empty SB$ had a null address, 2 when the text the move left lost
\ bytes, 4 when the grown text did.
: GROWER ( -- )
   SB$ STR:DATA P>N 0<> if 0 else 1 then
   SB-RESET  PATTERN SB-APPEND
   begin
      SB$ STR:DATA P>N MOVED-A !  SB$ STR:LEN MOVED-U !
      SB$ SB-APPEND
   SB$ STR:DATA P>N MOVED-A @ <> until
   MOVED-A @ N>P MOVED-U @ >str PATTERNED? 0= if 2 + then
   begin SB$ STR:LEN SB-BYTES < while SB$ SB-APPEND repeat
   SB$ PATTERNED? 0= if 4 + then
   64 BLOCK-HEAP:TAKE {: p:^ :}
   p P>N RECORD ENDED-REC !
   p BLOCK-HEAP:FREE
   TASK:RETURN ;

: JOIN-CODE ( result<n,n> -- n )
   MATCH result ok OF drop 0 ENDOF err OF ENDOF ;MATCH ;

: CLASS ( n -- n )
   {: len:n :}
   len 256 < if len 16 / exit then
   len LOG2 {: f:n :}
   f 7 - 16 *  len f 4 - rshift 16 - + ;

: ENTRY ( n n n n -- )
   {: idx:n list:n prev:n e:n :}
   e 8 + AT {: sz:n :}
   sz 1 and 0= if s" listed block not free" e FAIL then
   sz INDEX-SHIFT rshift idx <> if s" listed block of another heap" e FAIL then
   sz SIZE-MASK and CLASS list <> if s" listed in the wrong class" e FAIL then
   e 24 + AT prev <> if s" prev-free link wrong" e FAIL then
   e ENTRIES-N @ ENTRIES !  1 ENTRIES-N +! ;

\ Every list of a record: each entry free, of this heap, in its class, linked
\ both ways; each map bit set exactly when its list or level holds a block.
: CHECK-LISTS ( n -- )
   {: rec:n :}
   rec INDEX-OFF + AT {: idx:n :}
   s" the directory names the record at its index" T-LABEL
   idx REC-AT rec T=
   LISTS 0 ?do
      rec HEADS-OFF + i cells + AT {: head:n :}
      rec MAPS-OFF + i 16 / cells + AT  1 i 16 mod lshift and 0<>  head 0<>  xor if
         s" sl-map bit wrong for list" i FAIL
      then
      0 PREV !  head CUR !
      begin CUR @ 0<> while
         idx i PREV @ CUR @ ENTRY
         CUR @ PREV !  CUR @ 16 + AT CUR !
      repeat
   loop
   FL-COUNT 0 ?do
      rec MAPS-OFF + i cells + AT 0<>  rec FL-MAP-OFF + AT 1 i lshift and 0<>  xor if
         s" fl-map bit wrong for level" i FAIL
      then
   loop ;

: SORTED ( [ n -- ^n ] n -- ) {: arr len:n :} 0 arr execute len [: < ;] SORT:SORT! ;

: DUPLICATES ( -- )
   ENTRIES-N @ 1 ?do
      i ENTRIES @  i 1- ENTRIES @ = if s" listed twice" i ENTRIES @ FAIL then
   loop ;

: LISTED? ( n -- bool )
   {: e:n :}
   0 LO !  ENTRIES-N @ HI !
   begin LO @ HI @ < while
      LO @ HI @ + 2 / {: mid:n :}
      mid ENTRIES @ e = if 0 0= exit then
      mid ENTRIES @ e < if mid 1+ LO ! else mid HI ! then
   repeat 0 0= 0= ;

: FIRST ( n -- n ) begin dup AT 0<> while AT repeat ;

: REGION+ ( n -- ) FIRST REGIONS-N @ REGIONS !  1 REGIONS-N +! ;

\ One region from its first block: every block of its tag, linked back to the
\ one before, no two free blocks adjacent, each free block listed.
: WALK ( n -- )
   {: first:n :}
   first 8 + AT INDEX-SHIFT rshift {: tag:n :}
   0 PREV !  first CUR !  0 WAS-FREE !
   begin CUR @ 8 + AT 0<> while
      CUR @ 8 + AT {: sz:n :}
      sz INDEX-SHIFT rshift tag <> if s" block of another tag in a region" CUR @ FAIL then
      CUR @ AT PREV @ <> if s" prev link wrong" CUR @ FAIL then
      sz 1 and 0<> if
         WAS-FREE @ 0<> if s" free neighbours not merged" CUR @ FAIL then
         CUR @ LISTED? 0= if s" free block on no list" CUR @ FAIL then
         1 FREE-N +!
      then
      sz 1 and WAS-FREE !
      CUR @ PREV !  CUR @ 16 + sz SIZE-MASK and + CUR !
   repeat
   CUR @ AT PREV @ <> if s" end header's prev wrong" CUR @ FAIL then ;

: WALK-ALL ( -- )
   ['] REGIONS REGIONS-N @ SORTED
   0 REGIONS-N @ 0 ?do
      i REGIONS @ over <> if drop i REGIONS @ dup WALK then
   loop drop ;

: KEPT-LIVE? ( n -- bool ) {: k:n :} k 1 and 0<> ;

\ Each of the first RECS-N records' kept region none.
: CHECK-KEPT ( -- )
   s" each finished task's kept region is none" T-LABEL
   RECS-N @ 0 ?do
      i REC @ KEPT-OFF + AT {: k:n :}
      k 0= TTRUE
   loop ;

\ The first RECS-N records unheld, REMOTE empty, kept region none;
\ their lists; and each region a listed or still-live kept block lies in.
: CHECK ( bool -- )
   {: live:bool :}
   0 BAD !  0 ENTRIES-N !  0 REGIONS-N !  0 FREE-N !
   RECS-N @ 0 ?do
      s" each finished task's record is unheld" T-LABEL
      i REC @ CLAIM-OFF + AT UNHELD T=
      s" each finished task's REMOTE is empty" T-LABEL
      i REC @ REMOTE-OFF + AT 0 T=
      i REC @ CHECK-LISTS
   loop
   ['] ENTRIES ENTRIES-N @ SORTED  DUPLICATES
   CHECK-KEPT
   live if
      KEEP 2 * 0 ?do i KEPT-LIVE? if i KEPT @ 16 - REGION+ then loop
   then
   ENTRIES-N @ 0 ?do i ENTRIES @ REGION+ loop
   WALK-ALL
   s" every free block of their regions is on one list of its own heap" T-LABEL
   BAD @ 0 T=
   FREE-N @ ENTRIES-N @ T= ;

: FREE-KEPT ( n -- )
   {: parity:n :}
   KEEP 2 * 0 ?do i 1 and parity = if i KEPT @ N>P BLOCK-HEAP:FREE then loop ;

: HAND-OVER ( -- )
   0 0 SENT atomic!  0 1 SENT atomic!  0 0 GOT atomic!  0 1 GOT atomic!
   s" two tasks free each other's blocks" T-LABEL
   ['] WORK-A WORKER-A TASK:ACTIVATE  ['] WORK-B WORKER-B TASK:ACTIVATE
   WORKER-A TASK:JOIN JOIN-CODE 0 T=
   WORKER-B TASK:JOIN JOIN-CODE 0 T=
   0 REC @ 1 REC @ <> TTRUE
   s" each side's record is held while it runs" T-LABEL
   0 CLAIMED @ HELD T=  1 CLAIMED @ HELD T=
   2 RECS-N !
   0 FREE-KEPT
   0 0= CHECK
   1 FREE-KEPT
   0 0= 0= CHECK ;

: PARKED ( -- )
   0 TAKEN TASK:SEMAPHORE-INIT  0 GO TASK:SEMAPHORE-INIT
   ['] PARK WORKER-A TASK:ACTIVATE
   TAKEN TASK:WAIT-SEM
   0 ENDED @ RECORD {: rec:n :}
   0 ENDED @ N>P BLOCK-HEAP:FREE
   s" a held record's REMOTE keeps a foreign free" T-LABEL
   rec REMOTE-OFF + AT 0<> TTRUE
   GO TASK:SIGNAL-SEM
   WORKER-A TASK:JOIN JOIN-CODE 0 T=
   rec 0 REC !  1 RECS-N !
   0 0= 0= CHECK
   TAKEN TASK:SEMAPHORE-DESTROY  GO TASK:SEMAPHORE-DESTROY ;

\ The ended task's record among the first RECS-N records, added if new.
: REC+ ( -- )
   ENDED-REC @ {: rec:n :}
   RECS-N @ 0 ?do i REC @ rec = if unloop exit then loop
   s" the ended tasks used at most RECS records" T-LABEL
   RECS-N @ RECS < TTRUE
   RECS-N @ RECS < if rec RECS-N @ REC !  1 RECS-N +! then ;

: ENDINGS ( -- )
   0 RECS-N !
   ENDS 0 ?do
      i 1+ 2654435761 * SEED !
      0 TAKEN TASK:SEMAPHORE-INIT  0 GO TASK:SEMAPHORE-INIT
      s" a task ends while another frees its blocks" T-LABEL
      ['] ENDER WORKER-A TASK:ACTIVATE  ['] FREER WORKER-B TASK:ACTIVATE
      WORKER-A TASK:JOIN JOIN-CODE 0 T=
      WORKER-B TASK:JOIN JOIN-CODE 0 T=
      s" the ended task's record is unheld with REMOTE empty" T-LABEL
      ENDED-REC @ CLAIM-OFF + AT UNHELD T=
      ENDED-REC @ REMOTE-OFF + AT 0 T=
      TAKEN TASK:SEMAPHORE-DESTROY  GO TASK:SEMAPHORE-DESTROY
      REC+
   loop
   0 0= 0= CHECK ;

\ The records held now, of every index taken.
: HELD-N ( -- n )
   0  UNUSED 1 ?do i REC-AT CLAIM-OFF + AT HELD = if 1+ then loop ;

\ Takes a large block, the task's only take, then parks until main has counted.
: TAKE-BIG ( -- )
   BIG BLOCK-HEAP:TAKE P>N BIG-P !
   TAKEN TASK:SIGNAL-SEM
   GO TASK:WAIT-SEM
   0 TASK:RETURN ;

: FREE-BIG ( -- ) BIG-P @ N>P BLOCK-HEAP:FREE  0 TASK:RETURN ;

: LARGE ( -- )
   0 TAKEN TASK:SEMAPHORE-INIT  0 GO TASK:SEMAPHORE-INIT
   HELD-N {: before:n :}
   s" a task whose only take is large claims no record" T-LABEL
   ['] TAKE-BIG WORKER-A TASK:ACTIVATE
   TAKEN TASK:WAIT-SEM
   HELD-N before T=
   GO TASK:SIGNAL-SEM
   WORKER-A TASK:JOIN JOIN-CODE 0 T=
   TAKEN TASK:SEMAPHORE-DESTROY  GO TASK:SEMAPHORE-DESTROY
   s" REFIT holds within a large block's mapping, not past it or to fewer pages" T-LABEL
   BIG-P @ N>P BIG BIG 4096 + BLOCK-HEAP:REFIT TTRUE
   BIG-P @ N>P BIG 4096 + BIG $10000 + BLOCK-HEAP:REFIT 0= TTRUE
   BIG-P @ N>P BIG 4096 + 64 BLOCK-HEAP:REFIT 0= TTRUE
   s" a large block taken in one task is freed in another" T-LABEL
   ['] FREE-BIG WORKER-B TASK:ACTIVATE
   WORKER-B TASK:JOIN JOIN-CODE 0 T= ;

\ 1000 bytes stay in the task's band (src/habu/layout.f STRING-ABI), so no take.
: SB-SMALL ( -- )
   SB-RESET  1000 0 ?do 120 SB-APPEND-C loop
   TAKEN TASK:SIGNAL-SEM
   GO TASK:WAIT-SEM
   0 TASK:RETURN ;

: SB-BAND ( -- )
   0 TAKEN TASK:SEMAPHORE-INIT  0 GO TASK:SEMAPHORE-INIT
   HELD-N {: before:n :}
   s" a task whose SB text fills its first room claims no record" T-LABEL
   ['] SB-SMALL WORKER-A TASK:ACTIVATE
   TAKEN TASK:WAIT-SEM
   HELD-N before T=
   GO TASK:SIGNAL-SEM
   WORKER-A TASK:JOIN JOIN-CODE 0 T=
   TAKEN TASK:SEMAPHORE-DESTROY  GO TASK:SEMAPHORE-DESTROY ;

: FREE-PARKED ( -- )
   PARKS 0 ?do i PARKED-P @ N>P BLOCK-HEAP:FREE loop ;

\ Takes one block into its cell, then parks until main has freed it.
: PARKER ( ^n -- )
   {: cell:^ :}
   64 BLOCK-HEAP:TAKE P>N cell !
   TAKEN TASK:SIGNAL-SEM
   GO TASK:WAIT-SEM
   0 TASK:RETURN ;

: PARK-ALL ( -- )
   0 TAKEN TASK:SEMAPHORE-INIT  0 GO TASK:SEMAPHORE-INIT
   PARKS 0 ?do i PARKED-P ['] PARKER i PARKERS @ TASK:ACTIVATE-WITH loop
   PARKS 0 ?do TAKEN TASK:WAIT-SEM loop ;

: END-ALL ( -- )
   PARKS 0 ?do GO TASK:SIGNAL-SEM loop
   s" each parked task ends" T-LABEL
   PARKS 0 ?do i PARKERS @ TASK:JOIN JOIN-CODE 0 T= loop
   TAKEN TASK:SEMAPHORE-DESTROY  GO TASK:SEMAPHORE-DESTROY ;

\ Index 96 is chunk 2's first.
: REUSE ( -- )
   PARKS 0 ?do TASK:MIN-STACK TASK:NEW i PARKERS ! loop
   PARK-ALL
   s" the parked tasks' records reach chunk 2" T-LABEL
   UNUSED 96 > TTRUE
   FREE-PARKED  END-ALL
   UNUSED {: made:n :}
   PARK-ALL
   s" new tasks claim released records and make none" T-LABEL
   UNUSED made T=
   FREE-PARKED  END-ALL
   PARKS 0 ?do i PARKERS @ TASK:FREE loop ;

\ The grown task's join leaves no block listed.
: SB-GROWN ( -- )
   s" a fresh task's SB$ has an address and keeps its bytes as SB grows" T-LABEL
   ['] GROWER WORKER-A TASK:ACTIVATE
   WORKER-A TASK:JOIN MATCH result ok OF ENDOF err OF ENDOF ;MATCH 0 T=
   ENDED-REC @ 0 REC !  1 RECS-N !
   0 0= 0= CHECK
   s" its join leaves no block listed" T-LABEL
   ENTRIES-N @ 0 T= ;

\ Names its heap's record, then watches a cell and ends without clearing.
: WATCHER ( -- )
   64 BLOCK-HEAP:TAKE {: p:^ :}
   p P>N RECORD ENDED-REC !
   p BLOCK-HEAP:FREE
   0 WATCHED DEBUG:BPW+
   0 TASK:RETURN ;

: WATCH-JOIN ( ^n -- )
   {: t:^ :}
   s" a watching task ends" T-LABEL
   ['] WATCHER t TASK:ACTIVATE
   t TASK:JOIN JOIN-CODE 0 T=
   ENDED-REC @ 0 REC !  1 RECS-N !
   0 0= 0= CHECK
   s" a watching task's end leaves no block listed" T-LABEL
   ENTRIES-N @ 0 T= ;

\ Runs last: a table left taken would stay in every later claimer's heap.
: WATCH-ENDS ( -- )
   WATCHES 0 ?do WORKER-A WATCH-JOIN loop
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   WATCHES 0 ?do t WATCH-JOIN loop
   t TASK:FREE ;

$100000 constant REGION-BYTES
REGION-BYTES 32 - constant WHOLE    \ the payload of a region's one block

\ The region's first block, grown over all of it, has no free neighbour when
\ it is freed.
: FILLER ( -- )
   64 BLOCK-HEAP:TAKE {: p:^ :}
   p P>N RECORD ENDED-REC !
   p 64 WHOLE BLOCK-HEAP:REFIT if 0 else 1 then
   p BLOCK-HEAP:FREE
   TASK:RETURN ;

: FILLED ( -- )
   s" a block grows over its whole region" T-LABEL
   ['] FILLER WORKER-A TASK:ACTIVATE
   WORKER-A TASK:JOIN MATCH result ok OF ENDOF err OF ENDOF ;MATCH 0 T=
   ENDED-REC @ 0 REC !  1 RECS-N !
   0 0= 0= CHECK
   s" and its region is unmapped once it is freed and the task ended" T-LABEL
   ENTRIES-N @ 0 T= ;

4096 constant PIECE
ENDED-N constant PIECES             \ 4 MiB of them
variable BACKWARDS                  \ nonzero to free the last taken first

\ Takes the pieces, frees them, then parks until main has read its lists.
: IDLER ( -- )
   PIECES 0 ?do PIECE BLOCK-HEAP:TAKE P>N i ENDED ! loop
   0 ENDED @ RECORD ENDED-REC !
   PIECES 0 ?do
      BACKWARDS @ 0<> if PIECES 1- i - else i then
      ENDED @ N>P BLOCK-HEAP:FREE
   loop
   TAKEN TASK:SIGNAL-SEM
   GO TASK:WAIT-SEM
   0 TASK:RETURN ;

\ The regions in which the parked task's record lists a free block: the one
\ its held-back block lies in is among them, as that block does not fill it.
: LISTED-REGIONS ( -- n )
   0 ENTRIES-N !  0 REGIONS-N !
   ENDED-REC @ CHECK-LISTS
   ENTRIES-N @ 0 ?do i ENTRIES @ REGION+ loop
   ['] REGIONS REGIONS-N @ SORTED
   0  REGIONS-N @ 0 ?do
      i 0= if 1+ else i REGIONS @ i 1- REGIONS @ <> if 1+ then then
   loop ;

: IDLE ( n -- )
   BACKWARDS !
   0 TAKEN TASK:SEMAPHORE-INIT  0 GO TASK:SEMAPHORE-INIT
   ['] IDLER WORKER-A TASK:ACTIVATE
   TAKEN TASK:WAIT-SEM
   LISTED-REGIONS
   s" an idle task that freed 4 MiB keeps one region" T-LABEL
   1 T=
   GO TASK:SIGNAL-SEM
   WORKER-A TASK:JOIN JOIN-CODE 0 T=
   TAKEN TASK:SEMAPHORE-DESTROY  GO TASK:SEMAPHORE-DESTROY ;

: RUN ( -- )
   T-RESET
   HAND-OVER
   PARKED
   ENDINGS
   LARGE
   SB-BAND
   REUSE
   SB-GROWN
   FILLED
   0 IDLE  1 IDLE
   WATCH-ENDS
   T-REPORT ;

RUN
;package
