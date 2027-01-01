\ code-bench.f - run time of compiled code on the benchmark corpus.
\ Run: bin/hb --load tools/code-bench.f -- <source-file>
\ Per benchmark: `B <name> <run1> ... <run15> <median>` in microseconds of thread
\ CPU, or for the heap benchmarks nanoseconds per take and free, heap-claim's
\ per take, and for the SB ones per round, then
\ `R <name> <value>`, its result over the whole output. Every round must
\ compute run 0's value. `harness` is a benchmark of its own, a million
\ iterations of a store, not the clock's cost: subtracting it erases the shorter
\ kernels.
\ `heap` times a 64-byte BLOCK-HEAP pair beside blocks that fill the holes and
\ `heap-fit` one beside an exact-fit hole; in both, each take after the first
\ answers the block its region holds back, with no work on the lists;
\ `heap-batch` times batches of such blocks, each taken whole and then freed,
\ whose takes and frees work the lists. On macOS, where HEAP is libc's,
\ `libc` times its pair and the bar heap <= libc is judged on `heap`. The task
\ benchmarks time `heap`'s path on each task's own heap. `heap-claim` times a
\ new task's first take, which claims a heap record, while HELD-TASKS parked
\ tasks each hold one; the two clock reads around it add one read's cost.
\ `sb` times a round of SB-RESET, three SB-APPENDs, FMT:SB-INT and SB$; `sb-task`
\ starting a task that formats one number into its own SB and joining it, the
\ CPU of the joining thread and of the task's thread summed.

\ THREAD-CPU-NS moves in 15.625 ms ticks on Windows.
HB-TARGET-WINDOWS? 0= ?TARGET
require src/lib/time-cpu.f
require src/lib/array.f
require tools/lint/text.f
require src/core/exit-status.f
require src/core/block-heap.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/task.f
require src/lib/reason.f
require src/lib/adt/result.f
require src/lib/fmt.f

package CODE-BENCH
private

$40000 constant CELLS-N             \ 262144 cells under the integer loops
$100000 constant TEXT-CAP           \ destination for the byte-moving benchmarks
1000 constant MAX-LINES             \ lines the split benchmark takes
1000 constant NS-PER-US
15 constant RUNS
32 constant DIG-CAP
$0A constant LF
$20 constant SP
48 constant ZERO-C
64 constant MSG-CAP

\ Repeat counts, one per benchmark: on spark a run takes 35 us to 1.1 ms
\ for the code benchmarks and 1 to 6 ms for the heap ones, and on neubau 30
\ to 55 ms for the SB ones, long enough to swamp the clock read, short enough
\ that fifteen rounds cost a few seconds of CPU.
8 constant ARITH-REPS
8 constant BRANCH-REPS
1 constant SEARCH-REPS
32 constant FOLD-REPS
64 constant MOVE-REPS
32 constant LINES-REPS
1000000 constant HARNESS-REPS
200000 constant HEAP-REPS           \ heap-fit's too, and each task's
100000 constant HEAP-1K-REPS
500000 constant LIBC-REPS
128 constant BATCHES                \ heap-across's and heap-batch's, of BATCH blocks each
1000000 constant SB-REPS
1000 constant SB-TASK-REPS
1000 constant HEAP-CLAIM-REPS
1000 constant HELD-TASKS            \ records held while heap-claim claims one

64 constant SMALL-BYTES
1024 constant PLUG-COUNT            \ small blocks that fill the load's holes
1024 constant LARGE-BYTES
4 constant TASKS-N
1024 constant BATCH
2 constant BANKS                    \ batches the taker fills while one is freed
BATCH BATCHES * constant ACROSS-REPS

create ABUF CELLS-N cells allot
create DEST TEXT-CAP allot

create DIG DIG-CAP allot
create CHB 1 allot                  \ EMIT-C's own byte; sharing DIG would let it
variable DEC-V                      \ overwrite the digit EMIT-DEC has not read yet
variable DEC-K

\ RUN-NS holds RUNS samples per benchmark, one row per benchmark.
0 constant HARNESS-BENCH
1 constant ARITH-BENCH
2 constant BRANCH-BENCH
3 constant SEARCH-BENCH
4 constant FOLD-BENCH
5 constant MOVE-BENCH
6 constant LINES-BENCH
7 constant HEAP-BENCH
8 constant HEAP-FIT-BENCH
9 constant HEAP-1K-BENCH
10 constant HEAP-TASK-BENCH          \ one task alone, beside heap-tasks
11 constant HEAP-TASKS-BENCH         \ TASKS-N tasks at once, CPU summed
12 constant HEAP-ACROSS-BENCH
13 constant HEAP-CLAIM-BENCH
14 constant SB-BENCH
15 constant SB-TASK-BENCH
16 constant HEAP-BATCH-BENCH
17 constant LIBC-BENCH
\ HEAP is libc's calloc and free on macOS only, elsewhere BLOCK-HEAP itself, so
\ there the last benchmark, libc, is left out.
HB-TARGET-MACOS? [if] LIBC-BENCH 1 + constant BENCH-N [then]
HB-TARGET-MACOS? 0= [if] LIBC-BENCH constant BENCH-N [then]
create RUN-NS BENCH-N RUNS * cells allot
create SORTED RUNS cells allot      \ one benchmark's samples, ascending: its median
create RESULTS BENCH-N cells allot  \ each benchmark's SINK after run 0
create MSG MSG-CAP allot            \ KEEP's message, which names the benchmark
TYPED-VARIABLE MSG-N len

variable TEXT-N                     \ bytes of the loaded source actually used
variable LINES-N                    \ bytes of it holding at most MAX-LINES lines
variable SINK                       \ keeps a benchmark's result from being dead
variable NEEDLE-N                   \ bytes of the text's tail B-SEARCH looks for
variable TASK-NS                    \ the CPU sb-task's tasks answered

TASK:MIN-STACK TASK:TASK WORKER-A
TASK:MIN-STACK TASK:TASK WORKER-B
TASK:MIN-STACK TASK:TASK WORKER-C
TASK:MIN-STACK TASK:TASK WORKER-D
variable READY                      \ tasks at the gate
variable START                      \ nonzero once they all are
TASKS-N TYPED-BUFFER SUMS n         \ each task's pair sum
BATCH BANKS * TYPED-BUFFER HANDED ^u8 SCRATCH-ONLY
PLUG-COUNT TYPED-BUFFER PLUGS ^u8 SCRATCH-ONLY
TASK:SEMAPHORE FILLED               \ batches of HANDED the taker has filled
TASK:SEMAPHORE EMPTIED              \ and the freer has emptied
DYNAMIC-BUFFER HOLDERS ^n            \ the parked tasks, while heap-claim runs
TASK:SEMAPHORE TAKEN                \ holders that hold their block
TASK:SEMAPHORE LET-GO               \ holders told to free it and end

\ ---- output -----------------------------------------------------------------

: EMIT-C ( u8 -- ) {: c :}
   c CHB c!
   CHB 1 >str type ;

: EMIT-DEC ( n -- )
   DEC-V !
   DEC-V @ 0= if ZERO-C EMIT-C exit then
   0 DEC-K !
   begin DEC-V @ 0 > while
      DEC-V @ 10 mod ZERO-C + >U8 DIG DEC-K @ + c!
      DEC-K @ 1 + DEC-K !
      DEC-V @ 10 / DEC-V !
   repeat
   begin DEC-K @ 0 > while
      DEC-K @ 1 - DEC-K !
      DIG DEC-K @ + c@ EMIT-C
   repeat ;

: EMIT-FIELD ( n -- ) SP EMIT-C EMIT-DEC ;


: BENCH-NAME$ ( n -- str ) {: bench :}
   bench HARNESS-BENCH = if s" harness" exit then
   bench ARITH-BENCH = if s" arith" exit then
   bench BRANCH-BENCH = if s" branch" exit then
   bench SEARCH-BENCH = if s" search" exit then
   bench FOLD-BENCH = if s" fold" exit then
   bench MOVE-BENCH = if s" move" exit then
   bench LINES-BENCH = if s" lines" exit then
   bench HEAP-BENCH = if s" heap" exit then
   bench HEAP-FIT-BENCH = if s" heap-fit" exit then
   bench HEAP-1K-BENCH = if s" heap-1k" exit then
   bench HEAP-TASK-BENCH = if s" heap-task" exit then
   bench HEAP-TASKS-BENCH = if s" heap-tasks" exit then
   bench HEAP-ACROSS-BENCH = if s" heap-across" exit then
   bench HEAP-CLAIM-BENCH = if s" heap-claim" exit then
   bench HEAP-BATCH-BENCH = if s" heap-batch" exit then
   bench SB-BENCH = if s" sb" exit then
   bench SB-TASK-BENCH = if s" sb-task" exit then
   bench LIBC-BENCH = if s" libc" exit then
   s" code-bench: no such benchmark" EXIT-STATUS:FAILURE die ;

\ The steps a heap benchmark's sample holds, which it reports nanoseconds per;
\ every other benchmark reports microseconds per run.
: UNIT ( n -- n ) {: bench :}
   bench HEAP-BENCH = if HEAP-REPS exit then
   bench HEAP-FIT-BENCH = if HEAP-REPS exit then
   bench HEAP-1K-BENCH = if HEAP-1K-REPS exit then
   bench HEAP-TASK-BENCH = if HEAP-REPS exit then
   bench HEAP-TASKS-BENCH = if HEAP-REPS TASKS-N * exit then
   bench HEAP-ACROSS-BENCH = if ACROSS-REPS exit then
   bench HEAP-CLAIM-BENCH = if HEAP-CLAIM-REPS exit then
   bench HEAP-BATCH-BENCH = if ACROSS-REPS exit then
   bench SB-BENCH = if SB-REPS exit then
   bench SB-TASK-BENCH = if SB-TASK-REPS exit then
   bench LIBC-BENCH = if LIBC-REPS exit then
   NS-PER-US ;

\ ---- the source under the text benchmarks -----------------------------------

: TEXT$ ( -- str ) LINT-SOURCE:TEXT STR:DATA TEXT-N @ >str ;

: LINES$ ( -- str ) LINT-SOURCE:TEXT STR:DATA LINES-N @ >str ;

\ The prefix the split benchmark takes is cut at MAX-LINES newlines, so its
\ work is a count of lines whatever the file.
: LINE-LIMIT ( -- )
   LINT-SOURCE:TEXT STR:DATA {: a:^ :}
   0 {: seen :}
   TEXT-N @ LINES-N !
   seen TEXT-N @ 0 ?do
      a i + c@ LF = if 1 + then
      dup MAX-LINES >= if i LINES-N ! leave then
   loop drop ;

: LOAD-SOURCE ( str -- )
   LINT-SOURCE:LOAD
   LINT-SOURCE:TEXT STR:LEN {: got :}
   got 0= if s" code-bench: source file is empty" EXIT-STATUS:IOERR die then
   got TEXT-CAP > if TEXT-CAP else got then TEXT-N !
   LINE-LIMIT ;

: FILL-CELLS ( -- )
   CELLS-N 0 ?do i 7 mod ABUF i cells + ! loop ;

\ The offset where the first match starts; the text's length when there is none.
: FOUND-AT ( option<n> -- n )
   MATCH option
     none OF TEXT-N @ ENDOF
     some OF ENDOF
   ;MATCH ;

: NEEDLE$ ( -- str )
   LINT-SOURCE:TEXT STR:DATA TEXT-N @ NEEDLE-N @ - +
   NEEDLE-N @ >str ;

: SEARCH-AT ( -- n ) TEXT$ NEEDLE$ LINT-FIND-SUB FOUND-AT ;


\ The shortest tail of the text that occurs nowhere earlier in it, so a search
\ for it tries every offset and its first match is the tail itself.
: PICK-NEEDLE ( -- )
   1 NEEDLE-N !
   begin
      NEEDLE-N @ TEXT-N @ < if SEARCH-AT TEXT-N @ NEEDLE-N @ - <> else false then
   while
      NEEDLE-N @ 1 + NEEDLE-N !
   repeat ;

: CLEAR-DEST ( -- ) TEXT-N @ 0 ?do 0 DEST i + c! loop ;


\ Each byte of DEST that fold and move write, weighted by its position, so a
\ byte left out, wrong or out of place changes the sum.
: SUM-DEST ( -- )
   0 TEXT-N @ 0 ?do DEST i + c@ i 1 + * + loop SINK ! ;

\ ---- the benchmark bodies ---------------------------------------------------
\ Each leaves something in SINK so the work cannot be dropped as unused. For
\ fold and move that is one byte; their timing words replace it, outside the
\ window, with SUM-DEST over the whole output.

: B-HARNESS ( -- )
   HARNESS-REPS 0 ?do i SINK ! loop ;

: B-ARITH ( -- )
   ARITH-REPS 0 ?do
      ABUF CELLS-N >LEN ARRAY:A-SUM SINK !
   loop ;

: B-BRANCH ( -- )
   BRANCH-REPS 0 ?do
      ABUF CELLS-N >LEN ARRAY:A-COUNT-EVEN COUNT>N SINK !
   loop ;

\ PICK-NEEDLE's tail first occurs at the end, so the scan runs to the end of
\ the file every time, and the offset it returns shows where it stopped.
: B-SEARCH ( -- )
   SEARCH-REPS 0 ?do SEARCH-AT SINK ! loop ;

: B-FOLD ( -- )
   FOLD-REPS 0 ?do
      TEXT$ DEST FOLD-TO
      DEST c@ SINK !
   loop ;

: B-MOVE ( -- )
   MOVE-REPS 0 ?do
      LINT-SOURCE:TEXT STR:DATA DEST TEXT-N @ BYTE-COPY
      DEST c@ SINK !
   loop ;

: B-LINES ( -- )
   LINES-REPS 0 ?do
      LINES$ LINT-SPLIT:SPLIT-LINES
      LINT-SPLIT:SN# @ SINK !
   loop ;

\ ---- the heap benchmarks -----------------------------------------------------
\ A pair reads its block's first byte and writes it, so the next take zeroes
\ it again; the sum is the pair count only when every block read zero.

: TOUCH ( n ^u8 -- n ^u8 )
   dup c@ 1 + rot + swap
   1 over c! ;

: HEAP-PAIRS ( n n -- n ) {: len reps :}
   0 reps 0 ?do
      len BLOCK-HEAP:TAKE TOUCH BLOCK-HEAP:FREE
   loop ;

\ Holds PLUG-COUNT small blocks, which fill every hole a SMALL-BYTES take
\ could land in, so the next take splits a region's free remainder.
: PLUG ( -- )
   PLUG-COUNT 0 ?do SMALL-BYTES BLOCK-HEAP:TAKE i PLUGS ! loop ;

: UNPLUG ( -- )
   PLUG-COUNT 0 ?do i PLUGS @ BLOCK-HEAP:FREE loop ;

\ Takes three adjacent small blocks and frees the middle one, an exact-fit
\ hole; answers the two used blocks around it.
: OPEN-HOLE ( -- ^u8 ^u8 )
   SMALL-BYTES BLOCK-HEAP:TAKE
   SMALL-BYTES BLOCK-HEAP:TAKE
   SMALL-BYTES BLOCK-HEAP:TAKE
   swap BLOCK-HEAP:FREE ;

: CLOSE-HOLE ( ^u8 ^u8 -- ) BLOCK-HEAP:FREE BLOCK-HEAP:FREE ;

: B-HEAP ( -- ) SMALL-BYTES HEAP-REPS HEAP-PAIRS SINK ! ;

: B-HEAP-1K ( -- ) LARGE-BYTES HEAP-1K-REPS HEAP-PAIRS SINK ! ;

\ Holds a task until every task of its run is here, so their pairs overlap.
: GATE ( -- )
   1 READY atomic-add drop
   begin START atomic@ 0= while TASK:PAUSE repeat ;

: CLOSE-GATE ( -- ) 0 READY atomic! 0 START atomic! ;

: OPEN-GATE ( n -- ) {: want :}
   begin READY atomic@ want < while TASK:PAUSE repeat
   1 START atomic! ;

\ A task's 64-byte pairs beside a held block, so no pair empties the region;
\ their sum into the cell it is given, its thread CPU time answered.
: PAIRS-TASK ( ^n -- ) {: sum:^ :}
   SMALL-BYTES BLOCK-HEAP:TAKE {: held:^ :}
   GATE
   TIME:THREAD-CPU-NS {: t0 :}
   SMALL-BYTES HEAP-REPS HEAP-PAIRS
   TIME:THREAD-CPU-NS t0 -
   held BLOCK-HEAP:FREE
   TASK:RETURN
   sum ! ;

: BATCH-AT ( n n -- ^^u8 ) {: b k :}
   b BANKS mod BATCH * k + HANDED ;

: TAKE-BATCH ( n n -- n ) {: b :}
   BATCH 0 ?do
      SMALL-BYTES BLOCK-HEAP:TAKE TOUCH b i BATCH-AT !
   loop ;

\ Each block's first byte reads the 1 TOUCH wrote.
: FREE-BATCH ( n n -- n ) {: b :}
   BATCH 0 ?do
      b i BATCH-AT @ dup c@ rot + swap BLOCK-HEAP:FREE
   loop ;

\ One batch at a time on one thread, beside the blocks the caller holds.
: B-HEAP-BATCH ( -- )
   0 BATCHES 0 ?do i TAKE-BATCH i FREE-BATCH loop SINK ! ;

\ heap-across's taker fills one bank of HANDED while its freer empties the
\ other; the semaphores hand each over whole.
: TAKER ( ^n -- ) {: sum:^ :}
   TIME:THREAD-CPU-NS {: t0 :}
   0 BATCHES 0 ?do
      EMPTIED TASK:WAIT-SEM  i TAKE-BATCH  FILLED TASK:SIGNAL-SEM
   loop
   TIME:THREAD-CPU-NS t0 - TASK:RETURN
   sum ! ;

: FREER ( ^n -- ) {: sum:^ :}
   TIME:THREAD-CPU-NS {: t0 :}
   0 BATCHES 0 ?do
      FILLED TASK:WAIT-SEM  i FREE-BATCH  EMPTIED TASK:SIGNAL-SEM
   loop
   TIME:THREAD-CPU-NS t0 - TASK:RETURN
   sum ! ;

: START-PAIRS ( n ^n -- ) {: idx worker:^ :}
   idx SUMS ['] PAIRS-TASK worker TASK:ACTIVATE-WITH ;

: THROW-JOINED ( n -- ) {: e:n :}
   e REASON:TEXT$ e REASON:THROW ;

\ The CPU time the task answered; one that threw throws its code on, with
\ its text.
: JOINED ( ^n -- n )
   TASK:JOIN MATCH result
      ok OF ENDOF
      err OF THROW-JOINED ENDOF
   ;MATCH ;

: JOIN-ALL ( -- n )
   WORKER-A JOINED WORKER-B JOINED +
   WORKER-C JOINED + WORKER-D JOINED + ;

: SUM-ALL ( -- n )
   0 TASKS-N 0 ?do i SUMS @ + loop ;

\ A holder's take claims its region's heap record, which it holds until LET-GO.
: HOLD ( ^n -- )
   drop
   SMALL-BYTES BLOCK-HEAP:TAKE {: held:^ :}
   TAKEN TASK:SIGNAL-SEM
   LET-GO TASK:WAIT-SEM
   held BLOCK-HEAP:FREE
   0 TASK:RETURN ;

: HOLD-ALL ( -- )
   HELD-TASKS HOLDERS-RESERVE
   0 TAKEN TASK:SEMAPHORE-INIT  0 LET-GO TASK:SEMAPHORE-INIT
   HELD-TASKS 0 ?do
      TASK:MIN-STACK TASK:NEW i HOLDERS !
      0 SUMS ['] HOLD i HOLDERS @ TASK:ACTIVATE-WITH
   loop
   HELD-TASKS 0 ?do TAKEN TASK:WAIT-SEM loop ;

: LET-GO-ALL ( -- )
   HELD-TASKS 0 ?do LET-GO TASK:SIGNAL-SEM loop
   HELD-TASKS 0 ?do i HOLDERS @ dup JOINED drop TASK:FREE loop
   TAKEN TASK:SEMAPHORE-DESTROY  LET-GO TASK:SEMAPHORE-DESTROY
   HOLDERS-RELEASE ;

\ The new region's first take claims its record; the pair's sum into its cell,
\ that take's thread CPU time answered.
: CLAIM-TASK ( ^n -- ) {: sum:^ :}
   TIME:THREAD-CPU-NS {: t0 :}
   SMALL-BYTES BLOCK-HEAP:TAKE
   TIME:THREAD-CPU-NS t0 - {: took :}
   0 swap TOUCH BLOCK-HEAP:FREE sum !
   took TASK:RETURN ;

\ The CPU of every round's claiming take.
: B-HEAP-CLAIM ( -- n )
   0 0 SINK !
   HEAP-CLAIM-REPS 0 ?do
      0 SUMS ['] CLAIM-TASK WORKER-A TASK:ACTIVATE-WITH
      WORKER-A JOINED +
      0 SUMS @ SINK @ + SINK !
   loop ;

\ ---- the SB benchmarks -------------------------------------------------------
\ Each round's SB$ length is summed, so a dropped or wrong append shows.

: B-SB ( -- )
   0 SB-REPS 0 ?do
      SB-RESET s" name" SB-APPEND s" =" SB-APPEND s" value " SB-APPEND
      i FMT:SB-INT
      SB$ STR:LEN +
   loop SINK ! ;

\ Formats the number in its cell and leaves there its text's length; answers
\ its thread's CPU time, the thread being new.
: SB-TASK ( ^n -- ) {: num:^ :}
   SB-RESET num @ FMT:SB-INT
   SB$ STR:LEN num !
   TIME:THREAD-CPU-NS TASK:RETURN ;

: B-SB-TASK ( -- )
   0 TASK-NS ! 0 SINK !
   SB-TASK-REPS 0 ?do
      i 0 SUMS !
      0 SUMS ['] SB-TASK WORKER-A TASK:ACTIVATE-WITH
      WORKER-A JOINED TASK-NS @ + TASK-NS !
      0 SUMS @ SINK @ + SINK !
   loop ;

\ ---- timing -----------------------------------------------------------------

: SAMPLE ( n n -- ^n ) {: bench run :}
   RUN-NS bench RUNS * run + cells + ;

: SORTED-AT ( n -- ^n ) cells SORTED + ;
: RESULT-AT ( n -- ^n ) cells RESULTS + ;

\ v into SORTED's first k samples, which are in ascending order.
: INSERT ( n n -- ) {: v k :}
   k begin
      dup 0 > if dup 1 - SORTED-AT @ v > else false then
   while
      dup 1 - SORTED-AT @ over SORTED-AT !
      1 -
   repeat
   SORTED-AT v swap ! ;

\ RUNS is odd, so the median is one sample.
: MEDIAN ( n -- n ) {: bench :}
   RUNS 0 ?do bench i SAMPLE @ i INSERT loop
   RUNS 2 / SORTED-AT @ ;

: REPORT ( n -- ) {: bench :}
   s" B " type
   bench BENCH-NAME$ type
   RUNS 0 ?do bench i SAMPLE @ bench UNIT / EMIT-FIELD loop
   bench MEDIAN bench UNIT / EMIT-FIELD
   LF EMIT-C ;


: RESULT ( n -- ) {: bench :}
   s" R " type
   bench BENCH-NAME$ type
   bench RESULT-AT @ EMIT-FIELD
   LF EMIT-C ;


: MSG+ ( str -- ) MSG MSG-CAP MSG-N BUF-APPEND ;


\ Run 0 records each benchmark's result; a later round that computes another
\ one has run a miscompiled word, whose time would mean nothing. Called after
\ the window's closing clock read, so the check is not timed.
: KEEP ( n n -- ) {: bench run :}
   run 0= if SINK @ bench RESULT-AT ! exit then
   SINK @ bench RESULT-AT @ = if exit then
   MSG-N BUF-RESET
   s" code-bench: " MSG+
   bench BENCH-NAME$ MSG+
   s"  computed a different result in a later round" MSG+
   MSG MSG-N BUF-LEN@ >str EXIT-STATUS:FAILURE die ;


\ One `xt` per benchmark would need a quotation the checker can call from a
\ loop; naming the bodies and timing each in its own word costs one line each
\ and keeps every body a plain checked call.
: TIME-HARNESS ( n -- ) {: run :}
   TIME:THREAD-CPU-NS B-HARNESS TIME:THREAD-CPU-NS swap - HARNESS-BENCH run SAMPLE !
   HARNESS-BENCH run KEEP ;
: TIME-ARITH ( n -- ) {: run :}
   TIME:THREAD-CPU-NS B-ARITH TIME:THREAD-CPU-NS swap - ARITH-BENCH run SAMPLE !
   ARITH-BENCH run KEEP ;
: TIME-BRANCH ( n -- ) {: run :}
   TIME:THREAD-CPU-NS B-BRANCH TIME:THREAD-CPU-NS swap - BRANCH-BENCH run SAMPLE !
   BRANCH-BENCH run KEEP ;
: TIME-SEARCH ( n -- ) {: run :}
   TIME:THREAD-CPU-NS B-SEARCH TIME:THREAD-CPU-NS swap - SEARCH-BENCH run SAMPLE !
   SEARCH-BENCH run KEEP ;
: TIME-FOLD ( n -- ) {: run :}
   CLEAR-DEST
   TIME:THREAD-CPU-NS B-FOLD TIME:THREAD-CPU-NS swap - FOLD-BENCH run SAMPLE !
   SUM-DEST FOLD-BENCH run KEEP ;
: TIME-MOVE ( n -- ) {: run :}
   CLEAR-DEST
   TIME:THREAD-CPU-NS B-MOVE TIME:THREAD-CPU-NS swap - MOVE-BENCH run SAMPLE !
   SUM-DEST MOVE-BENCH run KEEP ;
: TIME-LINES ( n -- ) {: run :}
   TIME:THREAD-CPU-NS B-LINES TIME:THREAD-CPU-NS swap - LINES-BENCH run SAMPLE !
   LINES-BENCH run KEEP ;
: TIME-HEAP ( n -- ) {: run :}
   PLUG
   TIME:THREAD-CPU-NS B-HEAP TIME:THREAD-CPU-NS swap - HEAP-BENCH run SAMPLE !
   UNPLUG
   HEAP-BENCH run KEEP ;
: TIME-HEAP-FIT ( n -- ) {: run :}
   PLUG OPEN-HOLE
   TIME:THREAD-CPU-NS B-HEAP TIME:THREAD-CPU-NS swap -
   HEAP-FIT-BENCH run SAMPLE !
   CLOSE-HOLE UNPLUG
   HEAP-FIT-BENCH run KEEP ;
: TIME-HEAP-BATCH ( n -- ) {: run :}
   PLUG
   TIME:THREAD-CPU-NS B-HEAP-BATCH TIME:THREAD-CPU-NS swap -
   HEAP-BATCH-BENCH run SAMPLE !
   UNPLUG
   HEAP-BATCH-BENCH run KEEP ;
: TIME-HEAP-1K ( n -- ) {: run :}
   TIME:THREAD-CPU-NS B-HEAP-1K TIME:THREAD-CPU-NS swap -
   HEAP-1K-BENCH run SAMPLE !
   HEAP-1K-BENCH run KEEP ;

\ A task's sample is the thread CPU it answered, timed on its own thread.
: TIME-HEAP-TASK ( n -- ) {: run :}
   CLOSE-GATE
   0 WORKER-A START-PAIRS
   1 OPEN-GATE
   WORKER-A JOINED HEAP-TASK-BENCH run SAMPLE !
   0 SUMS @ SINK !
   HEAP-TASK-BENCH run KEEP ;
: TIME-HEAP-TASKS ( n -- ) {: run :}
   CLOSE-GATE
   0 WORKER-A START-PAIRS  1 WORKER-B START-PAIRS
   2 WORKER-C START-PAIRS  3 WORKER-D START-PAIRS
   TASKS-N OPEN-GATE
   JOIN-ALL HEAP-TASKS-BENCH run SAMPLE !
   SUM-ALL SINK !
   HEAP-TASKS-BENCH run KEEP ;
: TIME-HEAP-ACROSS ( n -- ) {: run :}
   0 FILLED TASK:SEMAPHORE-INIT  BANKS EMPTIED TASK:SEMAPHORE-INIT
   0 SUMS ['] TAKER WORKER-A TASK:ACTIVATE-WITH
   1 SUMS ['] FREER WORKER-B TASK:ACTIVATE-WITH
   WORKER-A JOINED WORKER-B JOINED + HEAP-ACROSS-BENCH run SAMPLE !
   FILLED TASK:SEMAPHORE-DESTROY  EMPTIED TASK:SEMAPHORE-DESTROY
   0 SUMS @ 1 SUMS @ + SINK !
   HEAP-ACROSS-BENCH run KEEP ;
: TIME-HEAP-CLAIM ( n -- ) {: run :}
   HOLD-ALL
   B-HEAP-CLAIM HEAP-CLAIM-BENCH run SAMPLE !
   LET-GO-ALL
   HEAP-CLAIM-BENCH run KEEP ;
: TIME-SB ( n -- ) {: run :}
   TIME:THREAD-CPU-NS B-SB TIME:THREAD-CPU-NS swap - SB-BENCH run SAMPLE !
   SB-BENCH run KEEP ;
: TIME-SB-TASK ( n -- ) {: run :}
   TIME:THREAD-CPU-NS B-SB-TASK TIME:THREAD-CPU-NS swap - TASK-NS @ +
   SB-TASK-BENCH run SAMPLE !
   SB-TASK-BENCH run KEEP ;

\ This benchmark's runs come back to back before the first round, so they time
\ libc's malloc in a process that has made no thread.
HB-TARGET-MACOS? [if]
: LIBC-PAIRS ( n -- n ) {: reps :}
   0 reps 0 ?do
      HEAP:ALLOCATOR SMALL-BYTES ALLOC:BYTES drop
      TOUCH HEAP:ALLOCATOR swap ALLOC:FREE
   loop ;

: B-LIBC ( -- ) LIBC-REPS LIBC-PAIRS SINK ! ;

: TIME-LIBC ( n -- ) {: run :}
   TIME:THREAD-CPU-NS B-LIBC TIME:THREAD-CPU-NS swap - LIBC-BENCH run SAMPLE !
   LIBC-BENCH run KEEP ;
[then]
HB-TARGET-MACOS? 0= [if]
: TIME-LIBC ( n -- ) drop ;
[then]

\ Rounds are the outer loop, so a benchmark's runs lie a round apart, not back
\ to back on one slow core: thread CPU time excludes a neighbour's slice but not
\ a slow core or an evicted cache, which only ever read slower. The gate judges
\ the least run, so the rounds must outlast a slow stretch: on a 12-core machine
\ at load 90 (32 runs of 101 rounds) a benchmark ran over budget at most five
\ rounds in a row, never seven. On neubau a round costs about 250 ms of CPU,
\ a third of it the SB benchmarks' and a third heap-claim's task starts.
: ROUND ( n -- ) {: run :}
   run TIME-HARNESS
   run TIME-ARITH
   run TIME-BRANCH
   run TIME-SEARCH
   run TIME-FOLD
   run TIME-MOVE
   run TIME-LINES
   run TIME-HEAP
   run TIME-HEAP-FIT
   run TIME-HEAP-BATCH
   run TIME-HEAP-1K
   run TIME-HEAP-TASK
   run TIME-HEAP-TASKS
   run TIME-HEAP-ACROSS
   run TIME-HEAP-CLAIM
   run TIME-SB
   run TIME-SB-TASK ;

public

: MAIN ( -- )
   script-argc 1 < if
      s" usage: bin/hb --load tools/code-bench.f -- <source-file>" EXIT-STATUS:USAGE die
   then
   0 script-argv$ LOAD-SOURCE
   PICK-NEEDLE
   FILL-CELLS
   RUNS 0 ?do i TIME-LIBC loop
   RUNS 0 ?do i ROUND loop
   BENCH-N 0 ?do i REPORT loop
   BENCH-N 0 ?do i RESULT loop ;

;package

CODE-BENCH:MAIN
