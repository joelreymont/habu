\ ALLOC through the heap's allocator: the cases every allocator meets; bytes
\ come back zeroed where a freed block's were dirty; small records share
\ pages; RESIZE keeps a block's bytes as it grows and shrinks and zeroes the
\ added ones, bytes a shrink cut and a freed block's dirty bytes included, of a
\ block in a mapping of its own too, and on Linux makes none of a large
\ growth's fresh pages resident; on Linux an ended task's freed blocks go back
\ to the system, those beside a block it gave another task too, and so does a
\ large block, and many small ones, a task freed before it waits; a rejected
\ request is E-MEM-MAP and leaves the block.
require src/lib/test/assert.f
require src/lib/allocator.f
require src/lib/span.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/test/allocator-cases.f

package HEAP-ALLOC-TEST

1000 constant RECORDS
RECORDS TYPED-BUFFER KEPT ^u8
$7FFFFFFFFFFFFFF0 constant HUGE
32 constant TASKS
256 constant HOLDS                  \ the most 4 KiB blocks a task holds at once
TASKS HOLDS * TYPED-BUFFER HELD ^u8
TASKS TYPED-BUFFER HOLDERS ^n
TASK:SEMAPHORE TAKEN
TASK:SEMAPHORE GO
8192 BUFFER: ROLLUP
variable ANON-KB
variable EACH                       \ blocks each task holds
variable GIVEN                      \ of them, those it leaves main to free
variable LEN                        \ the bytes of each block an idler takes
variable IDLE-KB                    \ ANON while every idler waits

: AL ( -- ^ALLOC:allocator ) HEAP:ALLOCATOR ;


: DIRTY ( -- )
   s" ALLOC:BYTES answers zeroed bytes where a freed block's were dirty" T-LABEL
   AL 4096 ALLOC:BYTES drop {: block:^ :}
   $FF block 4096 SPAN:MAKE SPAN:FILL
   AL block ALLOC:FREE
   AL 4096 ALLOC:BYTES drop {: again:^ :}
   again 4096 >str ALLOC-TEST:ZEROED
   AL again ALLOC:FREE ;


: GAP ( n -- n )
   {: k:n :}
   k KEPT @ PTR>N  k 1 - KEPT @ PTR>N  - abs ;


\ A mapping per block puts each at least a 4 KiB page from the last: 0.
: SHARED ( -- n )
   0 RECORDS 1 ?do i GAP $1000 < if 1 + then loop ;


: PAGES ( -- )
   s" 1000 blocks of 16 bytes mostly lie within 4 KiB of the one before" T-LABEL
   RECORDS 0 ?do AL 16 ALLOC:BYTES drop i KEPT ! loop
   SHARED 500 >= TTRUE
   RECORDS 0 ?do AL i KEPT @ ALLOC:FREE loop ;


: GROWN ( -- ^u8 )
   s" ALLOC:RESIZE grows a block, keeping its bytes" T-LABEL
   AL 16 ALLOC:BYTES drop {: block:^ :}
   7 block c!  9 block 15 + c!
   AL block 16 $100000 ALLOC:RESIZE $100000 T= {: grown:^ :}
   grown c@ 7 T=  grown 15 + c@ 9 T=
   grown ;


: SHRUNK ( ^u8 -- ^u8 )
   {: grown:^ :}
   s" and shrinks it, keeping the bytes that remain" T-LABEL
   AL grown $100000 8 ALLOC:RESIZE 8 T= {: shrunk:^ :}
   shrunk c@ 7 T=  shrunk 1 + 7 >str ALLOC-TEST:ZEROED
   shrunk ;


\ Dirtied first, so bytes the shrink cut read $FF unless the regrowth zeroes them.
: REGROWN ( -- )
   s" and zeroes bytes a shrink cut when the block grows again" T-LABEL
   AL 64 ALLOC:BYTES drop {: block:^ :}
   $FF block 64 SPAN:MAKE SPAN:FILL
   AL block 64 16 ALLOC:RESIZE drop {: cut:^ :}
   AL cut 16 64 ALLOC:RESIZE drop {: back:^ :}
   back c@ $FF T=  back 15 + c@ $FF T=
   back 16 + 48 >str ALLOC-TEST:ZEROED
   AL back ALLOC:FREE ;


$4000 constant PIECE

: PIECE-OF ( u8 -- ^u8 )
   {: v:u8 :}
   AL PIECE ALLOC:BYTES drop {: b:^ :}
   v b PIECE SPAN:MAKE SPAN:FILL  b ;


\ Three freed dirty pieces lie between block and guard, the last of them the
\ block freed last; on Linux block grows in place over them.
: REUSED ( -- )
   s" and zeroes the bytes it adds where a freed block's were dirty" T-LABEL
   7 PIECE-OF  $FF PIECE-OF  $FF PIECE-OF  $FF PIECE-OF  $5A PIECE-OF
   {: block:^ b1:^ b2:^ b3:^ guard:^ :}
   AL b1 ALLOC:FREE  AL b2 ALLOC:FREE  AL b3 ALLOC:FREE
   AL block PIECE PIECE 4 * ALLOC:RESIZE PIECE 4 * T= {: grown:^ :}
   HB-TARGET-LINUX? if grown PTR>N block PTR>N T= then
   grown PIECE 1 - + c@ 7 T=  guard c@ $5A T=
   grown PIECE + PIECE 3 * >str ALLOC-TEST:ZEROED
   AL grown ALLOC:FREE  AL guard ALLOC:FREE ;


\ The shrink stays in the block's mapping, whose dirty bytes the growth past its
\ end takes along.
: REMAPPED ( -- )
   s" and so for a block of 1.5 MiB, past the end of its mapping" T-LABEL
   AL $188000 ALLOC:BYTES drop {: block:^ :}
   $FF block $188000 SPAN:MAKE SPAN:FILL
   AL block $188000 $181000 ALLOC:RESIZE drop {: cut:^ :}
   AL cut $181000 $400000 ALLOC:RESIZE drop {: grown:^ :}
   grown c@ $FF T=  grown $180FFF + c@ $FF T=
   grown $181000 + $27F000 >str ALLOC-TEST:ZEROED
   AL grown ALLOC:FREE ;


\ The kB of the Anonymous line, into ANON-KB.
: ANON-LINE ( str -- )
   {: line:str :}
   line s" Anonymous:" STR:STARTS-WITH? 0= if exit then
   0 line STR:LEN 0 ?do
      line STR:DATA i + c@ dup STR:DIGIT? if
         STR:DIGIT-VALUE swap 10 * +
      else drop then
   loop ANON-KB ! ;


\ The process's resident anonymous memory, in kB, which the kernel counts from
\ the page tables at the read.
: ANON ( -- n )
   s" /proc/self/smaps_rollup" ROLLUP 8192 FS:READ-ALL {: len:n :}
   ROLLUP len >str STR:LF [: ANON-LINE ;] STR:EACH-SPLIT
   ANON-KB @ ;


\ The 64 MiB grown are a fresh mapping's, which reads zero: a store over them
\ would add 65536 kB.
HB-TARGET-LINUX? [if]
: UNTOUCHED ( -- )
   s" and makes none of a 64 MiB growth's fresh pages resident" T-LABEL
   AL 16 ALLOC:BYTES drop {: block:^ :}
   ANON {: before:n :}
   AL block 16 $4000000 ALLOC:RESIZE drop {: grown:^ :}
   ANON before - 16384 < TTRUE
   AL grown ALLOC:FREE ;


\ Holds its blocks in the cells from at until every task does, so that no task
\ takes the memory another gave back, then frees all but the GIVEN first.
: HOLDER ( ^^u8 -- )
   {: at:^ :}
   EACH @ 0 ?do AL 4096 ALLOC:BYTES drop at i cells + ! loop
   TAKEN TASK:SIGNAL-SEM  GO TASK:WAIT-SEM
   EACH @ GIVEN @ ?do AL at i cells + @ ALLOC:FREE loop
   0 TASK:RETURN ;


: JOIN-HOLDER ( ^n -- )
   {: t:^ :}
   t TASK:JOIN MATCH result ok OF ENDOF err OF ENDOF ;MATCH 0 T=
   t TASK:FREE ;


\ Runs job on every task, each given its cells, and then, once each has
\ signalled TAKEN and waits for GO, run.
: PARK-ALL ( [ ^^u8 -- ] [ -- ] -- )
   {: job run :}
   0 TAKEN TASK:SEMAPHORE-INIT  0 GO TASK:SEMAPHORE-INIT
   TASKS 0 ?do TASK:MIN-STACK TASK:NEW i HOLDERS ! loop
   TASKS 0 ?do i HOLDS * HELD job i HOLDERS @ TASK:ACTIVATE-WITH loop
   TASKS 0 ?do TAKEN TASK:WAIT-SEM loop
   run execute
   TASKS 0 ?do GO TASK:SIGNAL-SEM loop
   TASKS 0 ?do i HOLDERS @ JOIN-HOLDER loop
   TAKEN TASK:SEMAPHORE-DESTROY  GO TASK:SEMAPHORE-DESTROY ;


: FREE-GIVEN ( -- )
   TASKS 0 ?do
      GIVEN @ 0 ?do AL j HOLDS * i + HELD @ ALLOC:FREE loop
   loop ;


\ The kB that tasks each holding n blocks leave resident once ended, each
\ having left main as many of them as given, which main frees after.
: LEFT ( n n -- n )
   GIVEN !  EACH !
   ANON {: before:n :}  ['] HOLDER [: ;] PARK-ALL  ANON before -
   FREE-GIVEN ;


: GIVEN-BACK ( -- )
   s" an ended task keeps under 32 KiB of its 1 MiB freed" T-LABEL
   HOLDS 0 LEFT TASKS 32 * < TTRUE
   s" an ended task keeps under 32 KiB of its 112 KiB freed" T-LABEL
   28 0 LEFT TASKS 32 * < TTRUE
   s" and of its 1 MiB but for a 4 KiB block main still holds" T-LABEL
   HOLDS 1 LEFT TASKS 32 * < TTRUE ;


\ A block of LEN bytes, each written.
: WRITTEN ( -- ^u8 )
   AL LEN @ ALLOC:BYTES drop {: b:^ :}
   $5A b LEN @ SPAN:MAKE SPAN:FILL  b ;


\ Takes its blocks and frees all but the GIVEN first, then waits.
: IDLER ( ^^u8 -- )
   {: at:^ :}
   EACH @ 0 ?do WRITTEN at i cells + ! loop
   EACH @ GIVEN @ ?do AL at i cells + @ ALLOC:FREE loop
   TAKEN TASK:SIGNAL-SEM  GO TASK:WAIT-SEM
   0 TASK:RETURN ;


\ The kB that tasks which each took n blocks of len bytes hold as they wait,
\ their stacks included, once all are freed, as many of them as given by main.
: IDLE ( n n n -- n )
   GIVEN !  LEN !  EACH !
   ANON {: before:n :}
   ['] IDLER [: FREE-GIVEN ANON IDLE-KB ! ;] PARK-ALL
   IDLE-KB @ before - ;


: IDLE-BACK ( -- )
   1 64 0 IDLE {: own:n :}
   s" a waiting task keeps under 32 KiB of the 300,000 bytes it freed" T-LABEL
   1 300000 0 IDLE own - TASKS 32 * < TTRUE
   s" and of 100,000 bytes, which lay in a region" T-LABEL
   1 100000 0 IDLE own - TASKS 32 * < TTRUE
   s" and of those 100,000 when another task freed them" T-LABEL
   1 100000 1 IDLE own - TASKS 32 * < TTRUE
   s" a waiting task keeps under 128 KiB of its 1,000,000 bytes freed by 50,000" T-LABEL
   20 50000 0 IDLE own - TASKS 128 * < TTRUE
   s" and under 32 KiB of its 60,000 freed by 3,000" T-LABEL
   20 3000 0 IDLE own - TASKS 32 * < TTRUE ;
[then]
HB-TARGET-LINUX? 0= [if]
: UNTOUCHED ( -- ) ;  : GIVEN-BACK ( -- ) ;  : IDLE-BACK ( -- ) ;
[then]


100000 constant WIDE                \ of a region, and given back when freed

: WIDE-OF ( u8 -- ^u8 )
   {: v:u8 :}
   AL WIDE ALLOC:BYTES drop {: b:^ :}
   v b WIDE SPAN:MAKE SPAN:FILL  b ;


: ALL? ( u8 ^u8 n -- bool )
   {: v:u8 p:^ n:n :}
   n 0 ?do p i + c@ v <> if false unloop exit then loop true ;


\ The freed block's first and last pages hold its neighbours' bytes too.
: BESIDE ( -- )
   s" a large block's free leaves both neighbours' bytes" T-LABEL
   7 PIECE-OF  $FF WIDE-OF  9 PIECE-OF {: low:^ mid:^ high:^ :}
   AL mid ALLOC:FREE
   7 low PIECE ALL? TTRUE  9 high PIECE ALL? TTRUE
   s" and its bytes read zero when taken again" T-LABEL
   AL WIDE ALLOC:BYTES drop {: again:^ :}
   again WIDE >str ALLOC-TEST:ZEROED
   AL again ALLOC:FREE  AL low ALLOC:FREE  AL high ALLOC:FREE ;


: RESIZES ( -- )
   GROWN SHRUNK {: block:^ :} AL block ALLOC:FREE
   REGROWN REUSED REMAPPED UNTOUCHED ;


: REJECTED ( -- )
   s" a rejected request throws E-MEM-MAP and leaves the block" T-LABEL
   [: AL HUGE ALLOC:BYTES drop drop ;] E-MEM-MAP TTHROWSQ
   AL 16 ALLOC:BYTES drop {: block:^ :}
   5 block c!  6 block 15 + c!
   [: AL block 16 HUGE ALLOC:RESIZE drop drop ;] E-MEM-MAP TTHROWSQ
   block c@ 5 T=  block 15 + c@ 6 T=
   AL block ALLOC:FREE ;


: RUN ( -- )
   T-RESET
   AL ALLOC-TEST:TURNS DIRTY PAGES RESIZES BESIDE GIVEN-BACK IDLE-BACK REJECTED ;

RUN
T-REPORT

;package
