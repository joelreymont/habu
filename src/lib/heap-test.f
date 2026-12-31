\ ALLOC through the heap's allocator: the cases every allocator meets; bytes
\ come back zeroed where a freed block's were dirty; small records share
\ pages; RESIZE keeps a block's bytes as it grows and shrinks and zeroes the
\ added ones, bytes a shrink cut and a freed block's dirty bytes included, and
\ on Linux makes none of a large growth's fresh pages resident; on Linux an
\ ended task's freed blocks go back to the system; a rejected request is
\ E-MEM-MAP and leaves the block.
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
32 constant TASKS                   \ glibc gives up to 8 arenas a processor
256 constant HOLDS                  \ the most 4 KiB blocks a task holds at once
TASKS HOLDS * TYPED-BUFFER HELD ^u8
TASKS TYPED-BUFFER HOLDERS ^n
TASK:SEMAPHORE TAKEN
TASK:SEMAPHORE GO
8192 BUFFER: ROLLUP
variable ANON-KB
variable EACH                       \ blocks each task holds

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


\ Dirties 4 KiB of b's 64 KiB at every step bytes.
: DIRTY-EVERY ( ^u8 n -- )
   {: b:^ step:n :}
   $10000 0 ?do $FF b i + $1000 SPAN:MAKE SPAN:FILL step +loop ;


\ A block and a guard with three 64 KiB blocks between them, dirtied at every
\ step bytes, then freed.
: SPREAD ( n -- ^u8 ^u8 )
   {: step:n :}
   AL $10000 ALLOC:BYTES drop {: block:^ :}
   AL $10000 ALLOC:BYTES drop {: b1:^ :}
   AL $10000 ALLOC:BYTES drop {: b2:^ :}
   AL $10000 ALLOC:BYTES drop {: b3:^ :}
   AL $10000 ALLOC:BYTES drop {: guard:^ :}
   b1 step DIRTY-EVERY  b2 step DIRTY-EVERY  b3 step DIRTY-EVERY
   AL b1 ALLOC:FREE  AL b2 ALLOC:FREE  AL b3 ALLOC:FREE
   block guard ;


\ Three freed dirty 64 KiB blocks between block and guard coalesce, and glibc
\ grows block in place over them: its 192 KiB tail is dirty whole pages.
: OVER-FREED ( ^u8 ^u8 -- )
   {: block:^ guard:^ :}
   7 block $FFFF + c!  $5A guard $10000 SPAN:MAKE SPAN:FILL
   AL block $10000 $40000 ALLOC:RESIZE $40000 T= {: grown:^ :}
   HB-TARGET-LINUX? if grown PTR>N block PTR>N T= then
   grown $FFFF + c@ 7 T=  guard c@ $5A T=
   grown $10000 + $30000 >str ALLOC-TEST:ZEROED
   AL grown ALLOC:FREE  AL guard ALLOC:FREE ;


: REUSED ( -- )
   s" and zeroes the bytes it adds where a freed block's were dirty" T-LABEL
   $1000 SPREAD OVER-FREED ;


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


\ glibc maps a block past 32 MiB fresh, so the 64 MiB grown read zero: a store
\ over them would add 65536 kB.
HB-TARGET-LINUX? [if]
: UNTOUCHED ( -- )
   s" and makes none of a 64 MiB growth's fresh pages resident" T-LABEL
   AL 16 ALLOC:BYTES drop {: block:^ :}
   ANON {: before:n :}
   AL block 16 $4000000 ALLOC:RESIZE drop {: grown:^ :}
   ANON before - 16384 < TTRUE
   AL grown ALLOC:FREE ;


\ Holds its blocks in the cells from at until every task does, so that no two
\ share an arena, then frees them.
: HOLDER ( ^^u8 -- )
   {: at:^ :}
   EACH @ 0 ?do AL 4096 ALLOC:BYTES drop at i cells + ! loop
   TAKEN TASK:SIGNAL-SEM  GO TASK:WAIT-SEM
   EACH @ 0 ?do AL at i cells + @ ALLOC:FREE loop
   0 TASK:RETURN ;


: JOIN-HOLDER ( ^n -- )
   {: t:^ :}
   t TASK:JOIN MATCH result ok OF ENDOF err OF ENDOF ;MATCH 0 T=
   t TASK:FREE ;


: HOLD-ALL ( -- )
   0 TAKEN TASK:SEMAPHORE-INIT  0 GO TASK:SEMAPHORE-INIT
   TASKS 0 ?do TASK:MIN-STACK TASK:NEW i HOLDERS ! loop
   TASKS 0 ?do i HOLDS * HELD ['] HOLDER i HOLDERS @ TASK:ACTIVATE-WITH loop
   TASKS 0 ?do TAKEN TASK:WAIT-SEM loop
   TASKS 0 ?do GO TASK:SIGNAL-SEM loop
   TASKS 0 ?do i HOLDERS @ JOIN-HOLDER loop
   TAKEN TASK:SEMAPHORE-DESTROY  GO TASK:SEMAPHORE-DESTROY ;


\ The kB that tasks each holding n blocks leave resident once ended.
: LEFT ( n -- n ) EACH !  ANON {: before:n :}  HOLD-ALL  ANON before - ;


\ glibc's own top pad would leave 128 KiB in each task's arena, and a trim
\ threshold of 128 KiB all of the 112.
: GIVEN-BACK ( -- )
   s" an ended task's arena keeps under 32 KiB of its 1 MiB freed" T-LABEL
   HOLDS LEFT TASKS 32 * < TTRUE
   s" an ended task's arena keeps under 32 KiB of its 112 KiB freed" T-LABEL
   28 LEFT TASKS 32 * < TTRUE ;
[then]
HB-TARGET-LINUX? 0= [if] : UNTOUCHED ( -- ) ;  : GIVEN-BACK ( -- ) ; [then]


: RESIZES ( -- )
   GROWN SHRUNK {: block:^ :} AL block ALLOC:FREE
   REGROWN REUSED UNTOUCHED ;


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
   AL ALLOC-TEST:TURNS DIRTY PAGES RESIZES GIVEN-BACK REJECTED ;

RUN
T-REPORT

;package
