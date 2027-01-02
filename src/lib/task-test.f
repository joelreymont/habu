\ task-test.f - CPU tasking smoke, isolation, and exit fixtures.
\
\ The claim TASK:SLEEP makes is not "it waited" - a PAUSE loop waits too - but
\ "it waited without running". Wall time proves the duration, the calling task's
\ own CPU time proves it was parked in the kernel rather than spinning, and the
\ concurrent case proves that being parked costs the tasks beside it nothing.
\ The CPU time counts only the calling OS thread.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/time.f
HB-TARGET-WINDOWS? 0= [if] require src/lib/process-fork.f [then]
require src/lib/engine-candidate.f
require src/lib/task.f
require src/lib/reason.f
require src/lib/time-cpu.f
require src/habu/task-abi.f
require src/habu/code-bytes.f
require src/lib/adt/result.f
require src/lib/test/ending.f
require src/lib/test/wait.f
require src/lib/ffi-abi.f
require src/lib/fs-list.f
require src/lib/heap.f
require src/lib/os-memory.f
require src/lib/vector.f

package TASK-TEST

: TASK-TEST-ALIGN8 ( -- )
   here FFI:>CELL 7 and 8 swap - 7 and allot ;

50 constant SLEEP-MS
SLEEP-MS TIME:NS-PER-MS * constant SLEEP-LEAST-NS
\ nanosleep promises a minimum duration. Scheduling and Darwin timer coalescing
\ can delay the return; the suite timeout bounds liveness, not this measurement.
5000000 constant SLEEP-CPU-NS
20000000 constant SPIN-NS
\ GetThreadTimes charges a thread whole clock ticks of at most 15.625 ms, so a
\ Windows CPU reading may be one tick high; spinning through SLEEP-MS reads 3.
HB-TARGET-WINDOWS? [if] 15625000 constant CPU-TICK-NS [then]
HB-TARGET-WINDOWS? 0= [if] 0 constant CPU-TICK-NS [then]
$7FFFFFFFFFFFFFFF constant CELL-NS-MAX

TASK-TEST-ALIGN8
variable TASK-COUNT
variable TASK-READY-A
variable TASK-READY-B
variable TASK-SELF-A
variable TASK-SELF-B
variable TASK-OK-CELL
variable SLEEP-W-NS
variable SLEEP-W-CPU
variable SLEEP-GEN                     \ odd while the sleeper is inside TASK:SLEEP
variable SLEEP-SEEN

TASK:+USER TASK-USER-CELL n
2 TASK:+USERS TASK-USER-CELLS n
TASK:+USER TASK-USER-TEXT ^u8
STRUCTURE task-pair DERIVE addr FIELD first n FIELD second n ;STRUCTURE
TASK:+USER TASK-USER-PAIR task-pair
TASK:+USER TASK-LOCAL-ID n
TASK:+USER TASK-LOCAL-FFI n
TASK:+USER TASK-EXIT-MARK n

TASK:MIN-STACK TASK:TASK WORKER-A
TASK:MIN-STACK TASK:TASK WORKER-B
TASK:MIN-STACK TASK:TASK APP-ACQ0
TASK:MIN-STACK TASK:TASK APP-ACQ1
TASK:MIN-STACK TASK:TASK APP-ACQ2
TASK:MIN-STACK TASK:TASK APP-ACQ3
TASK:MIN-STACK TASK:TASK APP-DET
TASK:FACILITY TASK-LOCK
TASK:FACILITY APP-LOCK
TASK:MIN-STACK TASK:TASK SEM-CONSUMER
TASK:MIN-STACK TASK:TASK SEM-TICKETER
TASK:SEMAPHORE SEM-ITEMS
TASK:SEMAPHORE SEM-SPACE
TASK:SEMAPHORE SEM-TICKETS
TASK:SEMAPHORE SEM-GATE
TASK:SEMAPHORE SEM-COLD
TASK:MIN-STACK TASK:TASK JOIN-VALUE
TASK:MIN-STACK TASK:TASK JOIN-WITH
TASK:MIN-STACK TASK:TASK JOIN-SILENT
TASK:MIN-STACK TASK:TASK JOIN-CLEAN
TASK:MIN-STACK TASK:TASK JOIN-BAD-CLEAN
TASK:MIN-STACK TASK:TASK JOIN-HALT
TASK:MIN-STACK TASK:TASK JOIN-IDLE
TASK:MIN-STACK TASK:TASK JOIN-TEXT
TASK:MIN-STACK TASK:TASK JOIN-CHAIN        \ a registration is for the life of the
TASK:MIN-STACK TASK:TASK JOIN-SAME         \ image, so each chain case owns a task
TASK:MIN-STACK TASK:TASK JOIN-CHAIN-BAD
TASK:MIN-STACK TASK:TASK JOIN-NEST
TASK:MIN-STACK TASK:TASK JOIN-REDO
TASK:MIN-STACK TASK:TASK JOIN-TWICE
TASK:MIN-STACK TASK:TASK JOIN-MIXED
TASK:MIN-STACK TASK:TASK JOIN-BOTH
TASK:MIN-STACK TASK:TASK BUILD-A
TASK:MIN-STACK TASK:TASK BUILD-B
TASK:MIN-STACK TASK:TASK SLEEP-WORKER
TASK:MIN-STACK TASK:TASK SLEEP-SLEEPER
TASK:MIN-STACK TASK:TASK SLEEP-COUNTER
TASK:MIN-STACK TASK:TASK SLEEP-KILLED

$4000 constant TASK-CAP
8 constant APP-CYCLES
16 constant APP-ITERS
APP-ITERS 10 * 5 + constant APP-FFI-WANT
APP-ITERS 10 * 100 + constant APP-SHARED-WANT
64 constant SEM-ITEM-N
3 constant SEM-TICKET-N
$80000000 constant SEM-OVER-MAX      \ SEM_VALUE_MAX + 1
64 constant BUILD-ITERS
16 constant BUILD-RUN
97 constant BUILD-A-C
98 constant BUILD-B-C
20000 constant BUILD-FMT-ITERS
111111 constant BUILD-A-V
222222 constant BUILD-B-V
$80 constant POOL-CAP                \ handles this fixture holds at once

POOL-CAP TYPED-BUFFER POOL-SEMS TASK:sem

create TASK-OUT TASK-CAP allot
create TASK-ERR TASK-CAP allot
create APP-CSTR1 $61 c, 0 c,
create APP-CSTR2 $61 c, $62 c, 0 c,
create APP-CSTR3 $61 c, $62 c, $63 c, 0 c,
create APP-CSTR4 $61 c, $62 c, $63 c, $64 c, 0 c,
create APP-CSTR5 $61 c, $62 c, $63 c, $64 c, $65 c, 0 c,

variable APP-ACQ0-DONE
variable APP-ACQ1-DONE
variable APP-ACQ2-DONE
variable APP-ACQ3-DONE
variable APP-DET-DONE
variable APP-SHARED
variable APP-FFI-TOTAL
variable APP-BAD
variable SEM-SLOT
variable SEM-GOT
variable SEM-BAD
variable SEM-DRAWN
variable SEM-TICKET-DONE
variable POOL-N
variable POOL-RC
variable BUILD-BAD
variable BUILD-READY
variable BUILD-FMT-READY

: TASK-INC-LOCKED ( -- )
   TASK-LOCK TASK:GET
   1 TASK-COUNT atomic-add drop
   TASK-LOCK TASK:RELEASE ;

: TASK-TEST-FACILITY-SWIFT ( -- )
   TASK-LOCK TASK:RELEASE
   TASK-LOCK TASK:GET
   TASK-LOCK TASK:GET
   TASK-LOCK TASK:RELEASE
   TASK-LOCK TASK:RELEASE ;

: TASK-WORK-A ( -- )
   11 TASK-USER-CELL !
   11 1 TASK-USER-CELLS !
   s" a" STR:DATA TASK-USER-TEXT !
   11 TASK-USER-PAIR TASK-PAIR-FIRST !
   12 TASK-USER-PAIR TASK-PAIR-SECOND !
   TASK:SELF-N TASK-SELF-A !
   TASK-INC-LOCKED
   1 TASK-READY-A atomic! ;

: TASK-WORK-B ( -- )
   22 TASK-USER-CELL !
   22 1 TASK-USER-CELLS !
   s" b" STR:DATA TASK-USER-TEXT !
   22 TASK-USER-PAIR TASK-PAIR-FIRST !
   23 TASK-USER-PAIR TASK-PAIR-SECOND !
   TASK:SELF-N TASK-SELF-B !
   TASK-INC-LOCKED
   1 TASK-READY-B atomic! ;

: TASK-PAUSER ( -- )
   begin TASK:PAUSE again ;

: TASK-THROW-WORK ( -- )
   E-TASK-STATE throw ;

: TASK-OK-WORK ( -- )
   1 TASK-OK-CELL atomic-add drop ;

: TASK-LF ( -- )
   $0A SB-APPEND-C ;

: TASK-DQ ( -- )
   $22 SB-APPEND-C ;

HB-TARGET-WINDOWS? [if] LIBRARY ucrtbase.dll [then]
HB-TARGET-WINDOWS? 0= [if] PROCESS-SYMBOLS [then]
FUNCTION: TASK-STRLEN strlen ( ^u8 -- n ) ;FUNCTION

\ The pause comes before the call: a FUNCTION: word passes its arguments
\ and calls at once.
: TASK-CSTRLEN ( ^u8 -- n ) TASK:PAUSE TASK-STRLEN ;

: APP-BAD+ ( -- )
   1 APP-BAD atomic-add drop ;

: JOIN-UNWRAP ( result<n,n> -- n n )
   MATCH result ok OF 0 ENDOF err OF 1 ENDOF ;MATCH ;

: JOIN-DROP ( result<n,n> -- )
   JOIN-UNWRAP 2drop ;

: JOIN-OK= ( result<n,n> n -- ) {: want:n :}
   JOIN-UNWRAP 0 T= want T= ;

: JOIN-ERR= ( result<n,n> n -- ) {: want:n :}
   JOIN-UNWRAP 1 T= want T= ;

: APP-WAIT-DONE ( ^n -- ) {: tcb:^ :}
   [: tcb TASK:DONE? ;] TEST-WAIT:POLL ;

: APP-SHARED+ ( n -- ) {: v:n :}
   APP-LOCK TASK:GET
   APP-SHARED @ v + APP-SHARED !
   APP-LOCK TASK:RELEASE ;

: APP-ACQ-WORK ( n str ^n -- ) {: id:n cstr:str done:^ :}
   id TASK-LOCAL-ID !
   0 TASK-LOCAL-FFI !
   APP-ITERS 0 ?do
      id TASK-LOCAL-ID !
      cstr STR:DATA TASK-CSTRLEN dup TASK-LOCAL-FFI !
      dup cstr STR:LEN <> if APP-BAD+ then
      APP-FFI-TOTAL atomic-add drop
      TASK-LOCAL-ID @ id <> if APP-BAD+ then
      id 1 + APP-SHARED+
   loop
   1 done atomic! ;

: APP-ACQ0-WORK ( -- )
   0 APP-CSTR1 1 >str APP-ACQ0-DONE APP-ACQ-WORK ;

: APP-ACQ1-WORK ( -- )
   1 APP-CSTR2 2 >str APP-ACQ1-DONE APP-ACQ-WORK ;

: APP-ACQ2-WORK ( -- )
   2 APP-CSTR3 3 >str APP-ACQ2-DONE APP-ACQ-WORK ;

: APP-ACQ3-WORK ( -- )
   3 APP-CSTR4 4 >str APP-ACQ3-DONE APP-ACQ-WORK ;

: APP-ACQ-WAIT ( -- )
   APP-ACQ0-DONE 1 APP-ACQ0 TEST-WAIT:FOR-CELL
   APP-ACQ1-DONE 1 APP-ACQ1 TEST-WAIT:FOR-CELL
   APP-ACQ2-DONE 1 APP-ACQ2 TEST-WAIT:FOR-CELL
   APP-ACQ3-DONE 1 APP-ACQ3 TEST-WAIT:FOR-CELL ;

: APP-DET-WORK ( -- )
   $63 TASK-LOCAL-ID !
   APP-ACQ-WAIT
   APP-CSTR5 TASK-CSTRLEN dup TASK-LOCAL-FFI !
   dup 5 <> if APP-BAD+ then
   APP-FFI-TOTAL atomic-add drop
   TASK-LOCAL-ID @ $63 <> if APP-BAD+ then
   100 APP-SHARED+
   1 APP-DET-DONE atomic-add drop ;

: APP-RESET ( -- )
   0 APP-ACQ0-DONE !
   0 APP-ACQ1-DONE !
   0 APP-ACQ2-DONE !
   0 APP-ACQ3-DONE !
   0 APP-DET-DONE !
   0 APP-SHARED !
   0 APP-FFI-TOTAL !
   0 APP-BAD ! ;

: APP-START ( -- )
   ['] APP-ACQ0-WORK APP-ACQ0 TASK:ACTIVATE
   ['] APP-ACQ1-WORK APP-ACQ1 TASK:ACTIVATE
   ['] APP-ACQ2-WORK APP-ACQ2 TASK:ACTIVATE
   ['] APP-ACQ3-WORK APP-ACQ3 TASK:ACTIVATE
   ['] APP-DET-WORK APP-DET TASK:ACTIVATE ;

: APP-WAIT ( -- )
   APP-ACQ-WAIT
   APP-DET-DONE 1 APP-DET TEST-WAIT:FOR-CELL
   APP-ACQ0 APP-WAIT-DONE
   APP-ACQ1 APP-WAIT-DONE
   APP-ACQ2 APP-WAIT-DONE
   APP-ACQ3 APP-WAIT-DONE
   APP-DET APP-WAIT-DONE ;

: APP-CHECK-USERS ( -- )
   APP-ACQ0 TASK-LOCAL-ID TASK:HIS @ 0 T=
   APP-ACQ1 TASK-LOCAL-ID TASK:HIS @ 1 T=
   APP-ACQ2 TASK-LOCAL-ID TASK:HIS @ 2 T=
   APP-ACQ3 TASK-LOCAL-ID TASK:HIS @ 3 T=
   APP-DET TASK-LOCAL-ID TASK:HIS @ $63 T=
   APP-ACQ0 TASK-LOCAL-FFI TASK:HIS @ 1 T=
   APP-ACQ1 TASK-LOCAL-FFI TASK:HIS @ 2 T=
   APP-ACQ2 TASK-LOCAL-FFI TASK:HIS @ 3 T=
   APP-ACQ3 TASK-LOCAL-FFI TASK:HIS @ 4 T=
   APP-DET TASK-LOCAL-FFI TASK:HIS @ 5 T= ;

: APP-CHECK ( -- )
   APP-BAD @ 0 T=
   APP-FFI-TOTAL @ APP-FFI-WANT T=
   APP-SHARED @ APP-SHARED-WANT T=
   APP-CHECK-USERS ;

: APP-KILL ( -- )
   APP-ACQ0 TASK:KILL
   APP-ACQ1 TASK:KILL
   APP-ACQ2 TASK:KILL
   APP-ACQ3 TASK:KILL
   APP-DET TASK:KILL ;

: TASK-TEST-APP-SOAK ( -- )
   APP-LOCK TASK:FACILITY-INIT
   APP-CYCLES 0 ?do
      APP-RESET
      APP-START
      APP-WAIT
      APP-CHECK
      APP-KILL
   loop ;

\ MAIN COMPILES WHILE A TASK RUNS.
: TASK-MAIN-COMPILES$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" package TMC" SB-APPEND TASK-LF
   s" CAST: JOB> ( [ n -- n ] -- n )" SB-APPEND TASK-LF
   s" CAST: >JOB ( n -- [ n -- n ] )" SB-APPEND TASK-LF
   s" TASK:SEMAPHORE FILLED" SB-APPEND TASK-LF
   s" TASK:SEMAPHORE EMPTIED" SB-APPEND TASK-LF
   s" variable JOB" SB-APPEND TASK-LF
   s" variable SUM" SB-APPEND TASK-LF
   s" : TAKE ( -- n ) FILLED TASK:WAIT-SEM JOB @ EMPTIED TASK:SIGNAL-SEM ;" SB-APPEND TASK-LF
   s" : PUT ( n -- ) EMPTIED TASK:WAIT-SEM JOB ! FILLED TASK:SIGNAL-SEM ;" SB-APPEND TASK-LF
   s" : RUN ( -- ) begin TAKE dup 0<> while >JOB 100 swap execute SUM +! repeat drop ;" SB-APPEND TASK-LF
   s" : JOINED ( result<n,n> -- ) MATCH result ok OF drop ENDOF err OF drop ENDOF ;MATCH ;" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK WORKER" SB-APPEND TASK-LF
   s" public" SB-APPEND TASK-LF
   s" : START ( -- ) 0 FILLED TASK:SEMAPHORE-INIT 1 EMPTIED TASK:SEMAPHORE-INIT ['] RUN WORKER TASK:ACTIVATE ;" SB-APPEND TASK-LF
   s" : SEND ( [ n -- n ] -- ) JOB> PUT ;" SB-APPEND TASK-LF
   s" : FINISH ( -- n ) 0 PUT WORKER TASK:JOIN JOINED SUM @ ;" SB-APPEND TASK-LF
   s" ;package" SB-APPEND TASK-LF
   s" TMC:START" SB-APPEND TASK-LF
   s" package MC" SB-APPEND TASK-LF
   s" variable ONE 1 ONE !" SB-APPEND TASK-LF
   s" : ADD ( n -- n ) ONE @ + ;" SB-APPEND TASK-LF
   S\" s\" : DOUBLE ( n -- n ) 2 * ;\" evaluate" SB-APPEND TASK-LF
   s" defer D ( n -- n )" SB-APPEND TASK-LF
   s" : SET ( [ n -- n ] -- ) is D ;" SB-APPEND TASK-LF
   s" ' DOUBLE SET" SB-APPEND TASK-LF
   s" ' ADD TMC:SEND ' D TMC:SEND TMC:FINISH ." SB-APPEND TASK-LF
   s" ;package" SB-APPEND TASK-LF
   SB$ ;

\ A TASK MAY NOT COMPILE: a body that evaluates a colon definition renders, so
\ the program is rejected where it activates the task, before anything runs.
: TASK-COMPILES$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   S\" : TTC-BODY ( -- ) s\" : TTC-IN ( -- ) ;\" evaluate-closed ;" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK TTC-WORKER" SB-APPEND TASK-LF
   s" ' TTC-BODY TTC-WORKER TASK:ACTIVATE" SB-APPEND TASK-LF
   SB$ ;

\ A body calling INTERPRETER:EVAL-FRAMED is rejected the same way.
: TASK-FRAMED-COMPILES$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   S\" : TFC-BODY ( -- ) s\" : TFC-IN ( -- ) ;\" INTERPRETER:EVAL-FRAMED ;" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK TFC-WORKER" SB-APPEND TASK-LF
   s" ' TFC-BODY TFC-WORKER TASK:ACTIVATE" SB-APPEND TASK-LF
   SB$ ;

\ A body reaching `create` through a word is rejected where the task keeps it,
\ like a body reaching any other definer.
: TASK-CREATES$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" package TTK" SB-APPEND TASK-LF
   s" : DEF ( -- ) create ;" SB-APPEND TASK-LF
   s" : BODY ( -- ) DEF ;" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK WORKER" SB-APPEND TASK-LF
   s" ' BODY WORKER TASK:ACTIVATE" SB-APPEND TASK-LF
   s" ;package" SB-APPEND TASK-LF
   SB$ ;

\ A TASK MAY NOT ALLOT. No fact states data space, so a body that allots is
\ kept; it exits $4F on the task's thread, naming `allot` and its caller. The
\ worker allots once main has defined and printed.
: TASK-ALLOTS$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" require src/lib/test/wait.f" SB-APPEND TASK-LF
   s" variable TTA-GO" SB-APPEND TASK-LF
   s" variable TTA-DONE" SB-APPEND TASK-LF
   s" : TTA-BODY ( -- ) [: TTA-GO atomic@ 0<> ;] TEST-WAIT:POLL 8 allot 1 TTA-DONE atomic! ;" SB-APPEND TASK-LF
   s" : TTA-RUN ( -- ) 1 TTA-GO atomic! [: TTA-DONE atomic@ 0<> ;] TEST-WAIT:POLL ;" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK TTA-WORKER" SB-APPEND TASK-LF
   s" ' TTA-BODY TTA-WORKER TASK:ACTIVATE" SB-APPEND TASK-LF
   s" : TTA-AFTER ( -- n ) 7 ;" SB-APPEND TASK-LF
   s" TTA-AFTER ." SB-APPEND TASK-LF
   s" TTA-RUN" SB-APPEND TASK-LF
   SB$ ;

\ A FAILED TEXT RETIRES ITS WORDS WHILE A TASK RUNS THEM. The text defines
\ SPIN, starts a task on it, then fails on MISSING-WORD: the recovery retires
\ SPIN by name and keeps its code, so the counter still advances, `' SPIN` is
\ undefined, and the next four definitions land above the task's code instead
\ of over it.
: TASK-ROLLBACK-LIVE$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" require src/lib/test/wait.f" SB-APPEND TASK-LF
   s" package RW" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK W" SB-APPEND TASK-LF
   s" variable N" SB-APPEND TASK-LF
   S\" : TRY ( -- n ) [: s\" : SPIN ( -- ) begin 1 N +! TASK:PAUSE again ; ' SPIN W TASK:ACTIVATE MISSING-WORD\" evaluate-closed ;] catch ;" SB-APPEND TASK-LF
   s" : ADVANCE ( -- ) N atomic@ [: dup N atomic@ <> ;] TEST-WAIT:POLL drop ;" SB-APPEND TASK-LF
   S\" : GONE? ( -- bool ) [: s\" ' SPIN drop\" evaluate-closed ;] catch 0<> ;" SB-APPEND TASK-LF
   s" TRY 0<> ADVANCE GONE? and bool>n ." SB-APPEND TASK-LF
   s" : F1 ( n -- n ) 3 * 7 + 11 xor 13 and 5 lshift ;" SB-APPEND TASK-LF
   s" : F2 ( n -- n ) F1 F1 F1 1 + ;" SB-APPEND TASK-LF
   s" : F3 ( n n -- n ) + 2 * 9 - ;" SB-APPEND TASK-LF
   s" : F4 ( n -- n ) dup F2 F3 ;" SB-APPEND TASK-LF
   s" ADVANCE 5 F4 ." SB-APPEND TASK-LF
   s" ;package" SB-APPEND TASK-LF
   SB$ ;

\ A CHECKER SCOPE RETIRES ITS RECORDS WHILE A TASK RUNS: REPLAY's RS-R is dropped
\ with no task live and retired with SPIN live, and found neither time.
: TASK-SCOPED-LIVE$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" require src/habu/verify-source.f" SB-APPEND TASK-LF
   s" package RS" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK W" SB-APPEND TASK-LF
   s" variable N  variable BEFORE  variable INSIDE" SB-APPEND TASK-LF
   s" : SPIN ( -- ) begin 1 N +! TASK:PAUSE again ;" SB-APPEND TASK-LF
   S\" : REPLAY ( -- ) ndict@ BEFORE ! [: s\" : RS-R ( -- ) ;\" VERIFY:SOURCE-BUF-IN-SCOPE ndict@ INSIDE ! ;] CHECK:SCOPED ;" SB-APPEND TASK-LF
   S\" : FOUND? ( -- bool ) [: s\" ' RS-R drop\" evaluate-closed ;] catch 0= ;" SB-APPEND TASK-LF
   s" : GREW? ( -- bool ) INSIDE @ BEFORE @ > ;" SB-APPEND TASK-LF
   s" REPLAY GREW? ndict@ BEFORE @ = and FOUND? 0= and bool>n ." SB-APPEND TASK-LF
   s" ' SPIN W TASK:ACTIVATE" SB-APPEND TASK-LF
   s" REPLAY GREW? ndict@ INSIDE @ = and FOUND? 0= and bool>n ." SB-APPEND TASK-LF
   s" ;package" SB-APPEND TASK-LF
   SB$ ;

: TASK-DIE$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" : TASK-DIE-WORK ( -- ) s" SB-APPEND TASK-DQ
   $20 SB-APPEND-C
   s" task died" SB-APPEND TASK-DQ
   s"  $62 die ;" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK TASK-DIE-WORKER" SB-APPEND TASK-LF
   s" : TASK-DIE-WAIT ( -- ) begin TASK:PAUSE again ;" SB-APPEND TASK-LF
   s" ' TASK-DIE-WORK TASK-DIE-WORKER TASK:ACTIVATE" SB-APPEND TASK-LF
   s" TASK-DIE-WAIT" SB-APPEND TASK-LF
   SB$ ;

\ The +USER cases run in a child engine: a definer's throw aborts the load that
\ carries it, and a claim made in this image would outlive the case.
: TASK-USER-HEAD ( -- )
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" require src/habu/task-abi.f" SB-APPEND TASK-LF
   s" package TUS" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK W" SB-APPEND TASK-LF
   s" variable GOT  variable CTX  variable DIST  variable REGU" SB-APPEND TASK-LF
   s" : REGION-U ( ^n -- n ) BYTE-VIEW TASK-ABI:REGION-U-OFF + CELL-VIEW @ ;" SB-APPEND TASK-LF ;

\ A slot of count cells.
: TASK-USER-SLOT ( n -- ) {: count:n :}
   count FMT:SB-INT s"  TASK:+USERS BIG n" SB-APPEND TASK-LF
   s" : LAST ( -- ^n ) " SB-APPEND count 1 - FMT:SB-INT s"  BIG ;" SB-APPEND TASK-LF
   s" : WORK ( -- ) 77 LAST ! LAST @ GOT ! TASK:SELF-CONTEXT CTX ! 0 BIG FFI:>CELL CTX @ - DIST ! ;" SB-APPEND TASK-LF
   s" : FITS ( -- n ) DIST @ $10000 >= DIST @ " SB-APPEND count FMT:SB-INT
   s"  cells + REGU @ <= and bool>n ;" SB-APPEND TASK-LF ;

\ REGU is main's write at ACTIVATE, read before the join releases the region.
: TASK-USER-RUN ( -- )
   s" : JOINED ( result<n,n> -- ) MATCH result ok OF drop ENDOF err OF drop ENDOF ;MATCH ;" SB-APPEND TASK-LF
   s" : RUN ( -- ) ['] WORK W TASK:ACTIVATE W REGION-U REGU ! W TASK:JOIN JOINED ;" SB-APPEND TASK-LF
   s" RUN GOT @ . LAST @ ." SB-APPEND TASK-LF ;

\ 1024 cells: more than the band in a region's header holds.
: TASK-USER-BIG$ ( -- str )
   SB-RESET
   TASK-USER-HEAD
   1024 TASK-USER-SLOT
   TASK-USER-RUN
   s" ;package" SB-APPEND TASK-LF
   SB$ ;

\ W's region is made before the 64 KiB claim outgrows its area: ACTIVATE must
\ give W a new region, else BIG lies in the old one's header.
: TASK-USER-LATE$ ( -- str )
   SB-RESET
   TASK-USER-HEAD
   s" variable OLD  W TASK:PREPARE W BYTE-VIEW TASK-ABI:REGION-OFF + CELL-VIEW @ OLD !" SB-APPEND TASK-LF
   8192 TASK-USER-SLOT
   TASK-USER-RUN
   s" CTX @ OLD @ <> bool>n . FITS ." SB-APPEND TASK-LF
   s" ;package" SB-APPEND TASK-LF
   SB$ ;

\ A claim that would reach the dictionary is rejected.
: TASK-USER-WRAP$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" $7FFFFFFFFFFDFFFF TASK:+USERS PW u8" SB-APPEND TASK-LF
   SB$ ;

\ A claim the data space cannot hold, a count below one, a count whose bytes
\ wrap, a rejected type, then SCRATCH-ALLOT's own huge and negative sizes: each
\ prints its rejection, and the variables declared around them lie next to each
\ other in a task's region, the later one below.
: TASK-USER-HUGE$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" require src/lib/test/eval.f" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK W" SB-APPEND TASK-LF
   s" TASK:+USER BEFORE n" SB-APPEND TASK-LF
   s\" s\" $7FFFFFFFFFF00000 TASK:+USERS PH u8\" TEST-EVAL:RC ." SB-APPEND TASK-LF
   s\" s\" 0 TASK:+USERS PC n\" TEST-EVAL:RC E-TASK-USER = bool>n ." SB-APPEND TASK-LF
   s\" s\" $2000000000000001 TASK:+USERS PV n\" TEST-EVAL:RC E-TASK-USER = bool>n ." SB-APPEND TASK-LF
   s\" s\" TASK:+USER PT no-such-type\" TEST-EVAL:RC ." SB-APPEND TASK-LF
   s\" s\" ' PT drop\" TEST-EVAL:RC drop" SB-APPEND TASK-LF
   s\" s\" create PX $7FFFFFFFFFFD0000 SCRATCH-ALLOT\" TEST-EVAL:RC ." SB-APPEND TASK-LF
   s\" s\" create PN -16 SCRATCH-ALLOT\" TEST-EVAL:RC ." SB-APPEND TASK-LF
   s" TASK:+USER AFTER n  5 AFTER !  AFTER @ ." SB-APPEND TASK-LF
   s" W BEFORE TASK:HIS W AFTER TASK:HIS - CELL - ." SB-APPEND TASK-LF
   SB$ ;

\ A live task's area cannot grow, so a claim while one runs is rejected and
\ leaves no word.
: TASK-USER-LIVE$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" require src/lib/test/eval.f" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK SPINNER" SB-APPEND TASK-LF
   s" : SPIN ( -- ) begin TASK:PAUSE false until ;" SB-APPEND TASK-LF
   s" ' SPIN SPINNER TASK:ACTIVATE" SB-APPEND TASK-LF
   s\" s\" TASK:+USER LIVE n\" TEST-EVAL:RC E-TASK-USER = bool>n ." SB-APPEND TASK-LF
   s\" s\" ' LIVE drop\" TEST-EVAL:RC drop" SB-APPEND TASK-LF
   SB$ ;

\ A variable made in a text that throws stays taken, under later data: PA and
\ PC keep apart, and PC lies below PA's and PB's.
: TASK-ROLLBACK-SLOT$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" require src/lib/test/eval.f" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK W" SB-APPEND TASK-LF
   s" TASK:+USER PA n" SB-APPEND TASK-LF
   s\" s\" TASK:+USER PB n  1 throw\" TEST-EVAL:RC ." SB-APPEND TASK-LF
   s" create JUNK 111 , 222 , 333 , 444 , 555 ," SB-APPEND TASK-LF
   s" TASK:+USER PC n  W TASK:PREPARE" SB-APPEND TASK-LF
   s" 5 W PA TASK:HIS !  7 W PC TASK:HIS !" SB-APPEND TASK-LF
   s" W PA TASK:HIS @ .  W PC TASK:HIS @ ." SB-APPEND TASK-LF
   s" W PA TASK:HIS W PC TASK:HIS - CELL - ." SB-APPEND TASK-LF
   SB$ ;

\ The source, read from stdin, ends its process with the status want.
: TASK-RUN-EXITS ( str n -- len len ) {: src:str want:n :}
   PROC-ARGV-RESET
   ENGINE-CANDIDATE:PATH$ src
   TASK-OUT TASK-CAP >LEN TASK-ERR TASK-CAP >LEN
   TIME:FOREVER RUN-ARGV-STDIN-CAPTURE-OUTCOME {: outu:len erru:len oc :}
   src TASK-OUT outu LEN>N >str TASK-ERR erru LEN>N >str oc want T-ENDING-EXITED=
   outu erru ;

: TASK-TEST-MAIN-COMPILES ( -- )
   TASK-MAIN-COMPILES$ 0 TASK-RUN-EXITS {: outu:len erru:len :}
   TASK-OUT outu LEN>N >str S\" 301\n" T$=
   erru LEN>N 0 T= ;

\ The record's first line, which names the primitive; answers stderr's length.
: TASK-REJECTED-ERR ( str str -- len )
   {: src:str line:str :}
   src 79 TASK-RUN-EXITS {: outu:len erru:len :}
   TASK-OUT outu LEN>N >str S\" 7\n" T$=
   TASK-ERR erru LEN>N >str line STR:STARTS-WITH? TTRUE
   erru ;

\ The record's first line and its note `in`, the word that called the
\ primitive.
: TASK-EXPECT-REJECTED-IN ( str str str -- )
   {: src:str line:str in:str :}
   src line TASK-REJECTED-ERR {: erru:len :}
   TASK-ERR erru LEN>N >str in STR:CONTAINS? TTRUE ;

\ A body kept by TASK:ACTIVATE that does more than its type states: status
\ 70 at the keeping site, before the program prints.
: TASK-EXPECT-KEPT ( str str -- )
   {: src:str site:str :}
   src 70 TASK-RUN-EXITS {: outu:len erru:len :}
   outu LEN>N 0 T=
   TASK-ERR erru LEN>N >str
   s" error[E-MISMATCH]: this quotation does more than the type that keeps it states"
   STR:STARTS-WITH? TTRUE
   TASK-ERR erru LEN>N >str site STR:CONTAINS? TTRUE ;

: TASK-TEST-TASK-COMPILES ( -- )
   TASK-COMPILES$ s" --> <input>:4:23" TASK-EXPECT-KEPT ;

: TASK-TEST-FRAMED-COMPILES ( -- )
   TASK-FRAMED-COMPILES$ s" --> <input>:4:23" TASK-EXPECT-KEPT ;

\ The source ends the process with EXIT-STATUS:SYSTEM, printing nothing and
\ naming the failed call on stderr.
: TASK-EXPECT-SYSTEM ( str str -- ) {: src:str why:str :}
   src EXIT-STATUS:SYSTEM TASK-RUN-EXITS {: outu:len erru:len :}
   outu LEN>N 0 T=
   TASK-ERR erru LEN>N >str why STR:CONTAINS? TTRUE ;

\ A program posting a semaphore already at SEM_VALUE_MAX.
: TASK-SIGNAL-PAST-MAX$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" TASK:SEMAPHORE S" SB-APPEND TASK-LF
   s" $7FFFFFFF S TASK:SEMAPHORE-INIT" SB-APPEND TASK-LF
   s" S TASK:SIGNAL-SEM" SB-APPEND TASK-LF
   SB$ ;

\ glibc and Windows reject a post past SEM_VALUE_MAX; a Mach semaphore's
\ limit is not measured.
: TASK-TEST-SIGNAL-PAST-MAX ( -- )
   HB-TARGET-MACOS? if exit then
   TASK-SIGNAL-PAST-MAX$ s" task: posting a semaphore failed"
   TASK-EXPECT-SYSTEM ;

: TASK-TEST-TASK-CREATES ( -- )
   TASK-CREATES$ s" --> <input>:6:15" TASK-EXPECT-KEPT ;

: TASK-TEST-TASK-ALLOTS ( -- )
   TASK-ALLOTS$
   s" error[E-TASK-COMPILE]: `allot` ran on a task's thread"
   S\" \n  = in: TTA-BODY\n" TASK-EXPECT-REJECTED-IN ;

\ `search-wl` is defined in lower case; a task finds it in upper case, as main
\ does, since the types wid it copies is not the global wordlist's.
TASK:MIN-STACK TASK:TASK TYPES-WL-WORKER

: TYPES-WL-WORK ( -- )
   s" SEARCH-WL" BOOT:GLOBAL-WL search-wl TASK:RETURN ;

: TASK-TEST-TYPES-WL ( -- )
   s" SEARCH-WL" BOOT:GLOBAL-WL search-wl {: main:n :}
   main 0= TFALSE
   ['] TYPES-WL-WORK TYPES-WL-WORKER TASK:ACTIVATE
   TYPES-WL-WORKER TASK:JOIN main JOIN-OK= ;

: TASK-TEST-ROLLBACK-LIVE ( -- )
   TASK-ROLLBACK-LIVE$ 0 TASK-RUN-EXITS {: outu:len erru:len :}
   TASK-OUT outu LEN>N >str S\" -1\n771\n" T$=
   TASK-ERR erru LEN>N >str s" error[E-UNDEFINED]: cannot find word `MISSING-WORD`" STR:CONTAINS? TTRUE ;

: TASK-TEST-SCOPED-LIVE ( -- )
   TASK-SCOPED-LIVE$ 0 TASK-RUN-EXITS {: outu:len erru:len :}
   TASK-OUT outu LEN>N >str S\" -1\n-1\n" T$=
   TASK-ERR erru LEN>N >str s" error[E-UNDEFINED]: cannot find word `RS-R`" STR:CONTAINS? TTRUE ;

: TASK-EXPECT-FAIL ( str n str -- ) {: src:str want:n needle:str :}
   src want TASK-RUN-EXITS {: outu:len erru:len :}
   outu LEN>N 0 T=
   TASK-ERR erru LEN>N >str needle STR:CONTAINS? TTRUE ;

: TASK-TEST-WORKER-DIE ( -- )
   TASK-DIE$ 98 s" task died" TASK-EXPECT-FAIL ;

\ SB and fmt's render buffer are task-local.
\
\ The SB phase appends different bytes and yields between every append, so a
\ shared builder shows as the other task's byte or a wrong length.
\
\ The FMT phase renders in a tight loop with no yield, because nothing inside a
\ render yields and the window is one preemption wide. A busy machine can miss
\ it, so the phase is a regression net, not the proof. The proof is that the
\ data claims hold FMT-ABI disjoint from every other claim and every fmt
\ accessor reads the running task's region.
: BUILD-BAD+ ( -- )
   1 BUILD-BAD atomic-add drop ;

: BUILD-SB-ROUND ( n -- ) {: c :}
   SB-RESET
   BUILD-RUN 0 do c SB-APPEND-C TASK:PAUSE loop
   SB$ {: a:str :}
   a STR:LEN BUILD-RUN <> if BUILD-BAD+ exit then
   a STR:LEN 0 do a STR:DATA i + c@ c <> if BUILD-BAD+ unloop exit then loop ;

\ Render my own value and read the builder back as a decimal: another task's
\ digits, or its cursor, answer a different number.
: BUILD-FMT-ROUND ( n -- ) {: v :}
   SB-RESET v FMT:SB-U
   SB$ {: a:str :}
   0 0 begin dup a STR:LEN < while
      swap 10 * over a STR:DATA + c@ STR:ZERO - + swap 1+
   repeat drop
   v <> if BUILD-BAD+ then ;

: BUILD-WORK ( n n ^n -- ) {: c v peer:^ :}
   1 BUILD-READY atomic-add drop
   [: BUILD-READY atomic@ 1 > ;] TEST-WAIT:POLL
   BUILD-ITERS 0 do c BUILD-SB-ROUND loop
   1 BUILD-FMT-READY atomic-add drop
   BUILD-FMT-READY 2 peer TEST-WAIT:FOR-CELL
   BUILD-FMT-ITERS 0 do v BUILD-FMT-ROUND loop
   0 TASK:RETURN ;

: BUILD-WORK-A ( -- ) BUILD-A-C BUILD-A-V BUILD-B BUILD-WORK ;
: BUILD-WORK-B ( -- ) BUILD-B-C BUILD-B-V BUILD-A BUILD-WORK ;

: TASK-TEST-BUILDERS ( -- )
   0 BUILD-BAD !  0 BUILD-READY !  0 BUILD-FMT-READY !
   ['] BUILD-WORK-A BUILD-A TASK:ACTIVATE
   ['] BUILD-WORK-B BUILD-B TASK:ACTIVATE
   BUILD-A TASK:JOIN 0 JOIN-OK=
   BUILD-B TASK:JOIN 0 JOIN-OK=
   BUILD-BAD @ 0 T= ;

: TASK-EXPECT-SILENT-OK ( str -- ) {: src:str :}
   src 0 TASK-RUN-EXITS {: outu:len erru:len :}
   outu LEN>N 0 T=
   erru LEN>N 0 T= ;

: TASK-TEST-USER-SLOTS ( -- )
   TASK-USER-BIG$ 0 TASK-RUN-EXITS {: outu:len erru:len :}
   TASK-OUT outu LEN>N >str S\" 77\n0\n" T$=
   erru LEN>N 0 T=
   TASK-USER-LATE$ 0 TASK-RUN-EXITS {: lateu:len laterr:len :}
   TASK-OUT lateu LEN>N >str S\" 77\n0\n-1\n-1\n" T$=
   laterr LEN>N 0 T=
   E-TASK-USER TEST-EVAL:THROWN-HEAD$ {: needle:str :}
   TASK-USER-WRAP$ EXIT-STATUS:UNCAUGHT needle TASK-EXPECT-FAIL
   TASK-USER-LIVE$ 0 TASK-RUN-EXITS {: liveu:len liverr:len :}
   TASK-OUT liveu LEN>N >str S\" -1\n" T$=
   TASK-ERR liverr LEN>N >str s" error[E-UNDEFINED]: cannot find word `LIVE`" STR:CONTAINS? TTRUE
   TASK-USER-HUGE$ 0 TASK-RUN-EXITS {: hugeu:len hugerr:len :}
   TASK-OUT hugeu LEN>N >str S\" -3605\n-1\n-1\n70\n-9850\n-9850\n5\n0\n" T$=
   TASK-ERR hugerr LEN>N >str s" error[E-BAD-STORAGE]: the type of `PT` names no known type" STR:CONTAINS? TTRUE
   TASK-ERR hugerr LEN>N >str s" error[E-UNDEFINED]: cannot find word `PT`" STR:CONTAINS? TTRUE ;

: TASK-TEST-ROLLBACK-SLOT ( -- )
   TASK-ROLLBACK-SLOT$ 0 TASK-RUN-EXITS {: outu:len erru:len :}
   TASK-OUT outu LEN>N >str S\" 1\n5\n7\n8\n" T$=
   erru LEN>N 0 T= ;

: TASK-USER-REEXPORT$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" package TASK-RX" SB-APPEND TASK-LF
   s" public" SB-APPEND TASK-LF
   s" export TASK:+USER  export TASK:+USERS" SB-APPEND TASK-LF
   s" ;package" SB-APPEND TASK-LF
   s" TASK-RX:+USER TASK-RX-SLOT n" SB-APPEND TASK-LF
   s" 2 TASK-RX:+USERS TASK-RX-CELLS n" SB-APPEND TASK-LF
   s" : TASK-RX-SUM ( -- n ) TASK-RX-SLOT @ 1 TASK-RX-CELLS @ + ;" SB-APPEND TASK-LF
   s" 5 TASK-RX-SLOT !  7 1 TASK-RX-CELLS !  TASK-RX-SUM ." SB-APPEND TASK-LF
   SB$ ;

\ A re-export of a TASK definer is that definer.
: TASK-TEST-USER-REEXPORT ( -- )
   s" a re-exported +USER and +USERS declare slots" T-LABEL
   TASK-USER-REEXPORT$ 0 TASK-RUN-EXITS {: outu:len erru:len :}
   TASK-OUT outu LEN>N >str S\" 12\n" T$=
   erru LEN>N 0 T=
   T-LABEL-CLEAR ;

: TASK-TEST-WORKER-THROW ( -- )
   0 TASK-OK-CELL !
   ['] TASK-THROW-WORK WORKER-A TASK:ACTIVATE
   ['] TASK-OK-WORK WORKER-B TASK:ACTIVATE
   WORKER-A APP-WAIT-DONE
   WORKER-B APP-WAIT-DONE
   WORKER-A TASK:DONE? TTRUE
   WORKER-A TASK:THROW@ E-TASK-STATE T=
   WORKER-B TASK:THROW@ 0 T=
   TASK-OK-CELL @ 1 T=
   WORKER-A TASK:KILL
   WORKER-B TASK:KILL
   WORKER-A TASK:THROW@ E-TASK-STATE T= ;

: TASK-TEST-THROW-CLEARED ( -- )
   ['] TASK-OK-WORK WORKER-A TASK:ACTIVATE
   WORKER-A APP-WAIT-DONE
   WORKER-A TASK:THROW@ 0 T=
   TASK-OK-CELL @ 2 T=
   WORKER-A TASK:KILL ;

\ The consumer blocks inside TASK:WAIT-SEM - there is no PAUSE loop in this task -
\ and the one-slot handshake makes every item it reads the one just written.
: SEM-CONSUME ( -- )
   SEM-ITEM-N 0 ?do
      SEM-ITEMS TASK:WAIT-SEM
      SEM-SLOT @ i 1 + <> if 1 SEM-BAD atomic-add drop then
      1 SEM-GOT atomic-add drop
      SEM-SPACE TASK:SIGNAL-SEM
   loop ;

: SEM-PRODUCE ( -- )
   SEM-ITEM-N 0 ?do
      SEM-SPACE TASK:WAIT-SEM
      i 1 + SEM-SLOT !
      SEM-ITEMS TASK:SIGNAL-SEM
   loop ;

: TASK-TEST-SEM-PIPE ( -- )
   0 SEM-SLOT ! 0 SEM-GOT ! 0 SEM-BAD !
   0 SEM-ITEMS TASK:SEMAPHORE-INIT
   1 SEM-SPACE TASK:SEMAPHORE-INIT
   ['] SEM-CONSUME SEM-CONSUMER TASK:ACTIVATE
   SEM-PRODUCE
   SEM-CONSUMER APP-WAIT-DONE
   SEM-CONSUMER TASK:THROW@ 0 T=
   SEM-GOT @ SEM-ITEM-N T=
   SEM-BAD @ 0 T=
   SEM-CONSUMER TASK:KILL
   SEM-ITEMS TASK:SEMAPHORE-DESTROY
   SEM-SPACE TASK:SEMAPHORE-DESTROY ;

: SEM-DRAW ( -- )
   SEM-TICKET-N 0 ?do
      SEM-TICKETS TASK:WAIT-SEM
      1 SEM-DRAWN atomic-add drop
   loop
   SEM-GATE TASK:WAIT-SEM
   1 SEM-TICKET-DONE atomic-add drop ;

: TASK-TEST-SEM-COUNT ( -- )
   0 SEM-DRAWN ! 0 SEM-TICKET-DONE !
   SEM-TICKET-N SEM-TICKETS TASK:SEMAPHORE-INIT
   0 SEM-GATE TASK:SEMAPHORE-INIT
   ['] SEM-DRAW SEM-TICKETER TASK:ACTIVATE
   SEM-DRAWN SEM-TICKET-N SEM-TICKETER TEST-WAIT:FOR-CELL
   SEM-TICKET-DONE @ 0 T=
   SEM-GATE TASK:SIGNAL-SEM
   SEM-TICKETER APP-WAIT-DONE
   SEM-DRAWN @ SEM-TICKET-N T=
   SEM-TICKET-DONE @ 1 T=
   SEM-TICKETER TASK:THROW@ 0 T=
   SEM-TICKETER TASK:KILL
   SEM-TICKETS TASK:SEMAPHORE-DESTROY
   SEM-GATE TASK:SEMAPHORE-DESTROY ;

: TASK-TEST-SEM-NEGATIVE ( -- )
   [: -1 SEM-COLD TASK:SEMAPHORE-INIT ;] E-TASK-SEM-COUNT TTHROWSQ
   [: SEM-OVER-MAX SEM-COLD TASK:SEMAPHORE-INIT ;] E-TASK-SEM-COUNT TTHROWSQ
   0 SEM-COLD TASK:SEMAPHORE-INIT
   [: 0 SEM-COLD TASK:SEMAPHORE-INIT ;] E-TASK-SEM-STATE TTHROWSQ
   SEM-COLD TASK:SEMAPHORE-DESTROY
   SEM-COLD TASK:SEMAPHORE-DESTROY ;

: TASK-TEST-TRY-WAIT-TYPES ( -- )
   s" TASK-TRY-WAIT-OK ( TASK:sem -- bool ) TASK:TRY-WAIT-SEM"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" TASK-TRY-WAIT-PTR ( ^n -- bool ) TASK:TRY-WAIT-SEM"
      CHECK-QUIET-CANDIDATE! 0 T= ;

: POOL-TAKE ( -- )
   TASK:NEW-SEMAPHORE POOL-N @ POOL-SEMS !
   POOL-N @ 1 + POOL-N ! ;

: POOL-TAKE? ( -- bool )
   [: POOL-TAKE ;] catch dup POOL-RC ! 0= ;

: POOL-FILL ( -- )
   begin
      POOL-N @ POOL-CAP < if POOL-TAKE? else 0 0= 0= then
   while repeat ;

: POOL-FREE-ALL ( -- )
   begin POOL-N @ 0 > while
      POOL-N @ 1 - POOL-N !
      POOL-N @ POOL-SEMS @ TASK:FREE-SEMAPHORE
   repeat ;

\ Every handle names a record of its own: a second init of a shared record
\ would be E-TASK-SEM-STATE.
: POOL-ARM-ALL ( -- )
   POOL-N @ 0 ?do 1 i POOL-SEMS @ TASK:SEMAPHORE-INIT loop ;

: POOL-DRAIN-ALL ( -- )
   POOL-N @ 0 ?do
      i POOL-SEMS @ TASK:TRY-WAIT-SEM TTRUE
   loop ;

\ A stale handle names its record still, so it counts again when the record
\ went to a new owner who initialized it.
: POOL-REUSED ( TASK:sem -- )
   {: s:TASK:sem :}
   [: s TASK:TRY-WAIT-SEM TTRUE ;] catch {: rc:n :}
   rc 0 T= ;

\ An early record and the last one taken go back; the next two handles are
\ those two records again, not new ones.
: POOL-REUSE-ACROSS ( -- )
   POOL-CAP 1 - {: last:n :}
   3 POOL-SEMS @ last POOL-SEMS @ {: early late :}
   early TASK:FREE-SEMAPHORE
   late TASK:FREE-SEMAPHORE
   TASK:NEW-SEMAPHORE 3 POOL-SEMS !
   TASK:NEW-SEMAPHORE last POOL-SEMS !
   1 3 POOL-SEMS @ TASK:SEMAPHORE-INIT
   1 last POOL-SEMS @ TASK:SEMAPHORE-INIT
   early POOL-REUSED
   late POOL-REUSED ;

\ A record given back twice goes back once: no two live handles share it.
: POOL-FREE-TWICE ( -- )
   TASK:NEW-SEMAPHORE TASK:NEW-SEMAPHORE {: a b :}
   a TASK:FREE-SEMAPHORE
   [: a TASK:FREE-SEMAPHORE ;] E-TASK-SEM-POOL TTHROWSQ
   TASK:NEW-SEMAPHORE TASK:NEW-SEMAPHORE {: c d :}
   b c <> TTRUE  b d <> TTRUE  c d <> TTRUE
   b TASK:FREE-SEMAPHORE
   c TASK:FREE-SEMAPHORE
   d TASK:FREE-SEMAPHORE ;

\ Records given back are handed out again before a record never used.
: TASK-TEST-SEM-POOL ( -- )
   0 POOL-N ! 0 POOL-RC !
   POOL-FILL
   POOL-RC @ 0 T=
   POOL-N @ POOL-CAP T=
   POOL-ARM-ALL
   POOL-DRAIN-ALL
   POOL-REUSE-ACROSS
   POOL-FREE-ALL
   POOL-N @ 0 T=
   [: SEM-COLD TASK:FREE-SEMAPHORE ;] E-TASK-SEM-POOL TTHROWSQ
   POOL-FREE-TWICE ;

\ A pooled semaphore counts like a defined one.
: TASK-TEST-SEM-POOL-USE ( -- )
   TASK:NEW-SEMAPHORE {: s :}
   1 s TASK:SEMAPHORE-INIT
   s TASK:TRY-WAIT-SEM TTRUE
   s TASK:TRY-WAIT-SEM TFALSE
   s TASK:SIGNAL-SEM
   s TASK:WAIT-SEM
   s TASK:FREE-SEMAPHORE ;

\ The handle is nominal, so the raw record address a TASK:FACILITY also has is
\ rejected before it can reach sem_wait.
: TASK-TEST-SEM-TYPES ( -- )
   s" TASK-SEM-OK ( TASK:sem -- ) TASK:WAIT-SEM"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" TASK-SEM-PTR ( ^n -- ) TASK:WAIT-SEM"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-SEM-RAW ( n -- ) TASK:WAIT-SEM"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-SEM-OUT ( TASK:sem -- n ) TASK:WAIT-SEM"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-SIG-PTR ( ^n -- ) TASK:SIGNAL-SEM"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-SEM-DEF ( -- TASK:sem ) SEM-COLD"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" TASK-SEM-DEF-PTR ( -- ^n ) SEM-COLD"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-SEM-INIT-OK ( n TASK:sem -- ) TASK:SEMAPHORE-INIT"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" TASK-SEM-INIT-SWAP ( TASK:sem n -- ) TASK:SEMAPHORE-INIT"
      CHECK-QUIET-CANDIDATE! 0 T= ;

$2A constant JOIN-VALUE-N
$3B constant JOIN-AGAIN-N

variable JOIN-SILENT-RAN
variable JOIN-TWICE-RC
variable JOIN-WITH-A
variable JOIN-WITH-B

: JOIN-VALUE-WORK ( -- )
   JOIN-VALUE-N TASK:RETURN ;

: JOIN-WITH-WORK ( ^n -- )
   JOIN-VALUE-N swap ! ;

: JOIN-AGAIN-WORK ( -- )
   JOIN-AGAIN-N TASK:RETURN ;

: JOIN-SILENT-WORK ( -- )
   1 JOIN-SILENT-RAN atomic-add drop ;

\ The answer is single-assignment, so the worker's second one is rejected where it
\ is made rather than replacing the first.
: JOIN-TWICE-WORK ( -- )
   JOIN-VALUE-N TASK:RETURN
   [: JOIN-AGAIN-N TASK:RETURN ;] catch JOIN-TWICE-RC ! ;

\ The cleanup runs in the worker's own thread, so the cell it counts in is the
\ worker's copy of the variable and the parent reads it with TASK:HIS.
: JOIN-MARK ( -- )
   TASK-EXIT-MARK @ 1 + TASK-EXIT-MARK ! ;

\ Each of these folds its own number into the mark, so the mark reads as the
\ order the chain ran them in and not merely as the set that ran.
: JOIN-ORDER1 ( -- )
   TASK-EXIT-MARK @ 10 * 1 + TASK-EXIT-MARK ! ;

: JOIN-ORDER2 ( -- )
   TASK-EXIT-MARK @ 10 * 2 + TASK-EXIT-MARK ! ;

\ The worker's value comes back as the ok arm, and the join is the teardown: it
\ leaves an EMPTY task, so the KILL after it does nothing and the next join has
\ no task to wait for. Reactivating the same task clears both the answer and the
\ joiner's claim, so it can be joined again.
: TASK-TEST-JOIN-VALUE ( -- )
   0 JOIN-TWICE-RC !
   ['] JOIN-VALUE-WORK JOIN-VALUE TASK:ACTIVATE
   JOIN-VALUE TASK:JOIN JOIN-VALUE-N JOIN-OK=
   JOIN-VALUE TASK:DONE? TFALSE
   JOIN-VALUE TASK:KILL
   [: JOIN-VALUE TASK:JOIN JOIN-DROP ;] E-TASK-JOIN TTHROWSQ
   ['] JOIN-TWICE-WORK JOIN-VALUE TASK:ACTIVATE
   JOIN-VALUE TASK:JOIN JOIN-VALUE-N JOIN-OK=
   JOIN-TWICE-RC @ E-TASK-STATE T=
   [: JOIN-AGAIN-N TASK:RETURN ;] E-TASK-STATE TTHROWSQ ;

\ Each run takes the record its ACTIVATE-WITH named, a reactivated task its new one.
: TASK-TEST-ACTIVATE-WITH ( -- )
   0 JOIN-WITH-A !
   0 JOIN-WITH-B !
   JOIN-WITH-A ['] JOIN-WITH-WORK JOIN-WITH TASK:ACTIVATE-WITH
   JOIN-WITH TASK:JOIN E-TASK-NO-RESULT JOIN-ERR=
   JOIN-WITH-A @ JOIN-VALUE-N T=
   JOIN-WITH-B ['] JOIN-WITH-WORK JOIN-WITH TASK:ACTIVATE-WITH
   JOIN-WITH TASK:JOIN E-TASK-NO-RESULT JOIN-ERR=
   JOIN-WITH-B @ JOIN-VALUE-N T= ;

: TASK-TEST-JOIN-THROW ( -- )
   ['] TASK-THROW-WORK JOIN-SILENT TASK:ACTIVATE
   JOIN-SILENT APP-WAIT-DONE
   JOIN-SILENT TASK:THROW@ E-TASK-STATE T=
   JOIN-SILENT TASK:JOIN E-TASK-STATE JOIN-ERR= ;

: JOIN-STATED-WORK ( -- )
   s" stated by the worker" E-TASK-USER REASON:THROW ;

: JOIN-BARE-WORK ( -- )  E-TASK-USER throw ;

\ The err's REASON:TEXT$ after the join is the text the worker's throw
\ stated, and none for a bare throw of the same code joined after it.
: TASK-TEST-JOIN-TEXT ( -- )
   ['] JOIN-STATED-WORK JOIN-TEXT TASK:ACTIVATE
   JOIN-TEXT TASK:JOIN E-TASK-USER JOIN-ERR=
   E-TASK-USER REASON:TEXT$ s" stated by the worker" T$=
   ['] JOIN-BARE-WORK JOIN-TEXT TASK:ACTIVATE
   JOIN-TEXT TASK:JOIN E-TASK-USER JOIN-ERR=
   E-TASK-USER REASON:TEXT$ STR:LEN 0 T= ;

\ A worker that never answered has no value to give, and the join says so with a
\ named code instead of a zero that would read like a result.
: TASK-TEST-JOIN-SILENT ( -- )
   0 JOIN-SILENT-RAN !
   ['] JOIN-SILENT-WORK JOIN-SILENT TASK:ACTIVATE
   JOIN-SILENT TASK:JOIN E-TASK-NO-RESULT JOIN-ERR=
   JOIN-SILENT-RAN @ 1 T= ;

\ The mark is read while the task still holds the region that carries it - the
\ join releases it - and it counts from zero again because each activation gets a
\ fresh region.
: TASK-TEST-JOIN-CLEANUP ( -- )
   ['] JOIN-MARK JOIN-CLEAN TASK:AT-EXIT
   ['] JOIN-AGAIN-WORK JOIN-CLEAN TASK:ACTIVATE
   JOIN-CLEAN APP-WAIT-DONE
   JOIN-CLEAN TASK-EXIT-MARK TASK:HIS @ 1 T=
   JOIN-CLEAN TASK:JOIN JOIN-AGAIN-N JOIN-OK=
   ['] TASK-THROW-WORK JOIN-CLEAN TASK:ACTIVATE
   JOIN-CLEAN APP-WAIT-DONE
   JOIN-CLEAN TASK-EXIT-MARK TASK:HIS @ 1 T=
   JOIN-CLEAN TASK:JOIN E-TASK-STATE JOIN-ERR= ;

: TASK-TEST-JOIN-CLEANUP-THROWS ( -- )
   [: E-TASK-USER throw ;] JOIN-BAD-CLEAN TASK:AT-EXIT
   ['] JOIN-VALUE-WORK JOIN-BAD-CLEAN TASK:ACTIVATE
   JOIN-BAD-CLEAN TASK:JOIN E-TASK-USER JOIN-ERR=
   ['] TASK-THROW-WORK JOIN-BAD-CLEAN TASK:ACTIVATE
   JOIN-BAD-CLEAN TASK:JOIN E-TASK-STATE JOIN-ERR= ;

\ Registration is additive: both cleanups run, newest registration first. The
\ mark is 21 - JOIN-ORDER2 ran into an empty mark and JOIN-ORDER1 folded itself
\ into what JOIN-ORDER2 left - so the case reads the order and not just that
\ both ran.
: TASK-TEST-EXIT-CHAIN ( -- )
   ['] JOIN-ORDER1 JOIN-CHAIN TASK:AT-EXIT
   ['] JOIN-ORDER2 JOIN-CHAIN TASK:AT-EXIT
   ['] JOIN-AGAIN-WORK JOIN-CHAIN TASK:ACTIVATE
   JOIN-CHAIN APP-WAIT-DONE
   JOIN-CHAIN TASK-EXIT-MARK TASK:HIS @ 21 T=
   JOIN-CHAIN TASK:JOIN JOIN-AGAIN-N JOIN-OK= ;

\ The same quotation is one registration however often it is made: the chain
\ holds it once, so the mark counts one run and the storage takes one entry.
: TASK-TEST-EXIT-SAME ( -- )
   ['] JOIN-MARK JOIN-SAME TASK:AT-EXIT
   ['] JOIN-MARK JOIN-SAME TASK:AT-EXIT
   ['] JOIN-AGAIN-WORK JOIN-SAME TASK:ACTIVATE
   JOIN-SAME APP-WAIT-DONE
   JOIN-SAME TASK-EXIT-MARK TASK:HIS @ 1 T=
   JOIN-SAME TASK:JOIN JOIN-AGAIN-N JOIN-OK= ;

: TASK-TEST-EXIT-CHAIN-THROWS ( -- )
   ['] JOIN-MARK JOIN-CHAIN-BAD TASK:AT-EXIT
   [: E-TASK-USER throw ;] JOIN-CHAIN-BAD TASK:AT-EXIT
   ['] JOIN-VALUE-WORK JOIN-CHAIN-BAD TASK:ACTIVATE
   JOIN-CHAIN-BAD APP-WAIT-DONE
   JOIN-CHAIN-BAD TASK-EXIT-MARK TASK:HIS @ 1 T=
   JOIN-CHAIN-BAD TASK:JOIN E-TASK-USER JOIN-ERR=
   ['] TASK-THROW-WORK JOIN-CHAIN-BAD TASK:ACTIVATE
   JOIN-CHAIN-BAD APP-WAIT-DONE
   JOIN-CHAIN-BAD TASK-EXIT-MARK TASK:HIS @ 1 T=
   JOIN-CHAIN-BAD TASK:JOIN E-TASK-STATE JOIN-ERR= ;

\ Set by the starter before an activation: whether EXIT-SEED registers
\ JOIN-ORDER2 while the cleanups run.
variable EXIT-SEEDING

: EXIT-SEED ( -- )
   TASK-EXIT-MARK @ 10 * 3 + TASK-EXIT-MARK !
   EXIT-SEEDING @ 0 <> if ['] JOIN-ORDER2 TASK:SELF TASK:AT-EXIT then ;

: EXIT-REDO ( -- )
   TASK-EXIT-MARK @ 10 * 4 + TASK-EXIT-MARK !
   ['] JOIN-ORDER1 TASK:SELF TASK:AT-EXIT ;

: EXIT-SEED-WORK ( -- )
   ['] EXIT-SEED TASK:SELF TASK:AT-EXIT
   JOIN-AGAIN-N TASK:RETURN ;

\ A cleanup registered while the cleanups run runs before the task ends, ahead
\ of the older ones still owed: 321 is EXIT-SEED, the JOIN-ORDER2 it registered,
\ then JOIN-ORDER1.
: TASK-TEST-EXIT-NESTED ( -- )
   1 EXIT-SEEDING !
   ['] JOIN-ORDER1 JOIN-NEST TASK:AT-EXIT
   ['] EXIT-SEED JOIN-NEST TASK:AT-EXIT
   ['] JOIN-AGAIN-WORK JOIN-NEST TASK:ACTIVATE
   JOIN-NEST APP-WAIT-DONE
   JOIN-NEST TASK-EXIT-MARK TASK:HIS @ 321 T=
   JOIN-NEST TASK:JOIN JOIN-AGAIN-N JOIN-OK= ;

\ A cleanup registered again after it ran in this ending runs again: 141 is
\ JOIN-ORDER1, EXIT-REDO once, then JOIN-ORDER1 again.
: TASK-TEST-EXIT-REDO ( -- )
   ['] EXIT-REDO JOIN-REDO TASK:AT-EXIT
   ['] JOIN-ORDER1 JOIN-REDO TASK:AT-EXIT
   ['] JOIN-AGAIN-WORK JOIN-REDO TASK:ACTIVATE
   JOIN-REDO APP-WAIT-DONE
   JOIN-REDO TASK-EXIT-MARK TASK:HIS @ 141 T=
   JOIN-REDO TASK:JOIN JOIN-AGAIN-N JOIN-OK= ;

\ Each ending runs each registered cleanup once: the first ending runs EXIT-SEED
\ and the JOIN-ORDER2 it registers (32); the second, whose body registered
\ EXIT-SEED again and which registers nothing new, runs both once (23).
: TASK-TEST-EXIT-TWICE ( -- )
   1 EXIT-SEEDING !
   ['] EXIT-SEED-WORK JOIN-TWICE TASK:ACTIVATE
   JOIN-TWICE APP-WAIT-DONE
   JOIN-TWICE TASK-EXIT-MARK TASK:HIS @ 32 T=
   JOIN-TWICE TASK:JOIN JOIN-AGAIN-N JOIN-OK=
   0 EXIT-SEEDING !
   ['] EXIT-SEED-WORK JOIN-TWICE TASK:ACTIVATE
   JOIN-TWICE APP-WAIT-DONE
   JOIN-TWICE TASK-EXIT-MARK TASK:HIS @ 23 T=
   JOIN-TWICE TASK:JOIN JOIN-AGAIN-N JOIN-OK= ;

\ The cleanups a task registered on itself run before those declared on it while
\ it was EMPTY, even one declared since: 321 is EXIT-SEED, which the first
\ ending's body registered, then JOIN-ORDER2 and JOIN-ORDER1, newest first.
: TASK-TEST-EXIT-MIXED ( -- )
   0 EXIT-SEEDING !
   ['] JOIN-ORDER1 JOIN-MIXED TASK:AT-EXIT
   ['] EXIT-SEED-WORK JOIN-MIXED TASK:ACTIVATE
   JOIN-MIXED TASK:JOIN JOIN-AGAIN-N JOIN-OK=
   ['] JOIN-ORDER2 JOIN-MIXED TASK:AT-EXIT
   ['] JOIN-AGAIN-WORK JOIN-MIXED TASK:ACTIVATE
   JOIN-MIXED APP-WAIT-DONE
   JOIN-MIXED TASK-EXIT-MARK TASK:HIS @ 321 T=
   JOIN-MIXED TASK:JOIN JOIN-AGAIN-N JOIN-OK= ;

: EXIT-BOTH-WORK ( -- )
   ['] JOIN-MARK TASK:SELF TASK:AT-EXIT
   ['] EXIT-SEED TASK:SELF TASK:AT-EXIT
   JOIN-AGAIN-N TASK:RETURN ;

\ A quotation declared on the task and registered by it is one registration,
\ whichever came first: 4 is EXIT-SEED once, then JOIN-MARK once.
: TASK-TEST-EXIT-BOTH ( -- )
   0 EXIT-SEEDING !
   ['] JOIN-MARK JOIN-BOTH TASK:AT-EXIT
   ['] EXIT-BOTH-WORK JOIN-BOTH TASK:ACTIVATE
   JOIN-BOTH TASK:JOIN JOIN-AGAIN-N JOIN-OK=
   ['] EXIT-SEED JOIN-BOTH TASK:AT-EXIT
   ['] EXIT-BOTH-WORK JOIN-BOTH TASK:ACTIVATE
   JOIN-BOTH APP-WAIT-DONE
   JOIN-BOTH TASK-EXIT-MARK TASK:HIS @ 4 T=
   JOIN-BOTH TASK:JOIN JOIN-AGAIN-N JOIN-OK= ;

variable HALTED-SEEN
variable HALTED-PARKED
TASK:MIN-STACK TASK:TASK HALTED-TASK

: HALTED-WORK ( -- )
   1 HALTED-PARKED atomic!
   begin
      TASK:WAIT
      TASK:HALTED? if 1 HALTED-SEEN atomic! then
      TASK:PAUSE
   again ;

\ TASK:HALT wakes its target out of TASK:WAIT, and what the target finds there
\ is its own halt: a WAIT loop reads it to give up what it holds before the
\ TASK:PAUSE that ends the task. The main thread has no TCB and is never halted.
: TASK-TEST-HALTED ( -- )
   0 HALTED-SEEN !
   0 HALTED-PARKED !
   TASK:HALTED? TFALSE
   ['] HALTED-WORK HALTED-TASK TASK:ACTIVATE
   HALTED-PARKED 1 HALTED-TASK TEST-WAIT:FOR-CELL
   HALTED-TASK TASK:HALT
   HALTED-TASK APP-WAIT-DONE
   HALTED-SEEN @ 1 T=
   HALTED-TASK TASK:KILL ;

variable DUE-NONE
variable DUE-DEFER
variable DUE-HALT
variable DUE-PARKED
TASK:MIN-STACK TASK:TASK DUE-TASK

: DUE-WORK ( -- )
   TASK:HALT-DUE? DUE-NONE atomic!
   1 DUE-PARKED atomic!
   begin TASK:WAIT TASK:HALTED? until
   TASK:DEFER-ENTER  TASK:HALT-DUE? DUE-DEFER atomic!  TASK:DEFER-LEAVE
   TASK:HALT-DUE? DUE-HALT atomic!
   TASK:PAUSE ;

\ TASK:HALT-DUE? answers where TASK:HALT-UNWIND would serve the halt: never
\ before one, nor inside DEFER-ENTER with one pending, and true outside it.
: TASK-TEST-HALT-DUE ( -- )
   1 DUE-NONE !  1 DUE-DEFER !  0 DUE-HALT !  0 DUE-PARKED !
   ['] DUE-WORK DUE-TASK TASK:ACTIVATE
   DUE-PARKED 1 DUE-TASK TEST-WAIT:FOR-CELL
   DUE-TASK TASK:HALT
   DUE-TASK APP-WAIT-DONE
   s" TASK:HALT-DUE? is false with no halt pending" T-LABEL
   DUE-NONE @ TFALSE
   s" TASK:HALT-DUE? is false inside DEFER-ENTER with a halt pending" T-LABEL
   DUE-DEFER @ TFALSE
   s" TASK:HALT-DUE? is true with a halt pending" T-LABEL
   DUE-HALT @ TTRUE
   DUE-TASK TASK:KILL ;

\ The inner cleanup pauses twice before taking its turn, so a cleanup that
\ pauses during the unwind yields and completes. Each cleanup takes the next
\ turn of one counter, so the turns give the order they ran in.
TASK-TEST-ALIGN8
variable UNWIND-TURN
variable UNWIND-INNER
variable UNWIND-OUTER
variable UNWIND-AFTER
variable UNWIND-PARKED
variable SWALLOW-CAUGHT
TASK:MIN-STACK TASK:TASK HALT-SWALLOW

: UNWIND-RESET ( -- )
   0 UNWIND-TURN atomic!
   0 UNWIND-INNER atomic!
   0 UNWIND-OUTER atomic!
   0 UNWIND-AFTER atomic! ;

: UNWIND-TAKE ( ^n -- ) {: at:^ :}
   1 UNWIND-TURN atomic-add 1 + at atomic! ;

: UNWIND-INNER-CLEAN ( -- )
   TASK:PAUSE TASK:PAUSE
   UNWIND-INNER UNWIND-TAKE ;

: UNWIND-THROW-CLEAN ( -- )
   UNWIND-INNER UNWIND-TAKE
   E-TASK-USER throw ;

: UNWIND-AFTER-CATCH ( n -- )
   drop 1 UNWIND-AFTER atomic! ;

: UNWIND-OUTER-CLEAN ( -- )
   UNWIND-OUTER UNWIND-TAKE ;

: UNWIND-INNER-BODY ( -- )
   [: TASK-PAUSER ;] [: UNWIND-INNER-CLEAN ;] finally ;

: UNWIND-NESTED ( -- )
   [: [: UNWIND-INNER-BODY ;] catch UNWIND-AFTER-CATCH ;]
   [: UNWIND-OUTER-CLEAN ;] finally ;

: UNWIND-THROW-BODY ( -- )
   [: TASK-PAUSER ;] [: UNWIND-THROW-CLEAN ;] finally ;

: UNWIND-THROW-NESTED ( -- )
   [: [: UNWIND-THROW-BODY ;] catch UNWIND-AFTER-CATCH ;]
   [: UNWIND-OUTER-CLEAN ;] finally ;

: TASK-TEST-JOIN-HALTED ( -- )
   UNWIND-RESET
   ['] JOIN-MARK JOIN-HALT TASK:AT-EXIT
   ['] UNWIND-NESTED JOIN-HALT TASK:ACTIVATE
   JOIN-HALT TASK:HALT
   JOIN-HALT APP-WAIT-DONE
   s" a halted PAUSE runs the inner finally first, after its pauses" T-LABEL
   UNWIND-INNER atomic@ 1 T=
   s" a halted PAUSE runs the outer finally after the inner" T-LABEL
   UNWIND-OUTER atomic@ 2 T=
   s" the code after a catch the halt passed never runs" T-LABEL
   UNWIND-AFTER atomic@ 0 T=
   s" the AT-EXIT chain runs after the unwind" T-LABEL
   JOIN-HALT TASK-EXIT-MARK TASK:HIS @ 1 T=
   s" a halt is no body error" T-LABEL
   JOIN-HALT TASK:THROW@ 0 T=
   JOIN-HALT TASK:JOIN E-TASK-NO-RESULT JOIN-ERR= ;

: TASK-TEST-HALT-CLEANUP-THROWS ( -- )
   UNWIND-RESET
   ['] UNWIND-THROW-NESTED JOIN-HALT TASK:ACTIVATE
   JOIN-HALT TASK:HALT
   JOIN-HALT APP-WAIT-DONE
   s" the throwing inner cleanup ran first" T-LABEL
   UNWIND-INNER atomic@ 1 T=
   s" the outer finally runs after a cleanup threw during the halt" T-LABEL
   UNWIND-OUTER atomic@ 2 T=
   s" the cleanup's code passes the catch too" T-LABEL
   UNWIND-AFTER atomic@ 0 T=
   s" the cleanup's code is the halted task's error" T-LABEL
   JOIN-HALT TASK:THROW@ E-TASK-USER T=
   JOIN-HALT TASK:JOIN E-TASK-USER JOIN-ERR= ;

: UNWIND-CODE-WAIT ( -- )
   1 UNWIND-PARKED atomic!
   begin TASK:WAIT TASK:HALTED? until
   E-TASK-STATE TASK:HALT-UNWIND ;

: UNWIND-CODE-BODY ( -- )
   [: UNWIND-CODE-WAIT ;] [: UNWIND-THROW-CLEAN ;] finally ;

: TASK-TEST-HALT-UNWIND-KEPT ( -- )
   UNWIND-RESET  0 UNWIND-PARKED atomic!
   ['] UNWIND-CODE-BODY JOIN-HALT TASK:ACTIVATE
   UNWIND-PARKED 1 JOIN-HALT TEST-WAIT:FOR-CELL
   JOIN-HALT TASK:HALT
   JOIN-HALT APP-WAIT-DONE
   s" the throwing cleanup ran during the HALT-UNWIND" T-LABEL
   UNWIND-INNER atomic@ 1 T=
   s" a cleanup's throw keeps the HALT-UNWIND code" T-LABEL
   JOIN-HALT TASK:THROW@ E-TASK-STATE T=
   JOIN-HALT TASK:JOIN E-TASK-STATE JOIN-ERR= ;

: UNWIND-PAUSE-CLEAN ( -- )
   UNWIND-INNER UNWIND-TAKE
   begin TASK:PAUSE again ;

: UNWIND-CLEAN-THROWS ( -- )
   [: [: E-TASK-USER throw ;] [: UNWIND-PAUSE-CLEAN ;] finally ;]
   catch UNWIND-AFTER-CATCH ;

: UNWIND-CLEAN-RETURNS ( -- )
   [: [: ;] [: UNWIND-PAUSE-CLEAN ;] finally ;] catch UNWIND-AFTER-CATCH ;

: HALT-IN-CLEANUP ( [ -- ] -- )
   UNWIND-RESET
   JOIN-HALT TASK:ACTIVATE
   UNWIND-INNER 1 JOIN-HALT TEST-WAIT:FOR-CELL
   JOIN-HALT TASK:HALT
   JOIN-HALT APP-WAIT-DONE ;

: TASK-TEST-HALT-IN-CLEANUP ( -- )
   ['] UNWIND-CLEAN-THROWS HALT-IN-CLEANUP
   s" a halt inside a cleanup passes the catch" T-LABEL
   UNWIND-AFTER atomic@ 0 T=
   s" a halt inside a cleanup keeps the body's error" T-LABEL
   JOIN-HALT TASK:THROW@ E-TASK-USER T=
   JOIN-HALT TASK:JOIN E-TASK-USER JOIN-ERR=
   ['] UNWIND-CLEAN-RETURNS HALT-IN-CLEANUP
   s" a halt inside a returned body's cleanup passes the catch" T-LABEL
   UNWIND-AFTER atomic@ 0 T=
   s" a halt inside a returned body's cleanup is no error" T-LABEL
   JOIN-HALT TASK:THROW@ 0 T=
   JOIN-HALT TASK:JOIN E-TASK-NO-RESULT JOIN-ERR= ;

\ A BODY THAT SWALLOWS EVERY ERROR STILL ENDS ON A HALT: the catch around its
\ PAUSE never resumes with the halt, so TASK:KILL returns. A catch that resumed
\ would loop back to a PAUSE that only yields and KILL would never return.
: SWALLOW-WORK ( -- )
   begin
      [: TASK:PAUSE ;] catch 0 <> if 1 SWALLOW-CAUGHT atomic-add drop then
   again ;

: TASK-TEST-HALT-SWALLOWED ( -- )
   0 SWALLOW-CAUGHT atomic!
   ['] SWALLOW-WORK HALT-SWALLOW TASK:ACTIVATE
   HALT-SWALLOW TASK:HALT
   HALT-SWALLOW APP-WAIT-DONE
   s" a halt ends a body whose catch swallows errors" T-LABEL
   SWALLOW-CAUGHT atomic@ 0 T=
   HALT-SWALLOW TASK:THROW@ 0 T=
   HALT-SWALLOW TASK:KILL ;

TASK-TEST-ALIGN8
variable EXIT-HALT-RUNS
variable EXIT-HALT-IN
variable EXIT-HALT-SENT
variable EXIT-HALT-PAST               \ a cleanup PAUSE began after SENT
variable EXIT-HALT-GO
variable EXIT-HALT-SEEN
TASK:MIN-STACK TASK:TASK EXIT-HALT-TASK

: EXIT-HALT-CLEAN ( -- )
   1 EXIT-HALT-RUNS atomic-add drop
   1 EXIT-HALT-IN atomic!
   begin EXIT-HALT-GO atomic@ 0= while
      EXIT-HALT-SENT atomic@ TASK:PAUSE if 1 EXIT-HALT-PAST atomic! then
   repeat
   TASK:HALTED? if 1 EXIT-HALT-SEEN atomic! then ;

: EXIT-HALT-RESET ( -- )
   0 EXIT-HALT-RUNS atomic!
   0 EXIT-HALT-IN atomic!
   0 EXIT-HALT-SENT atomic!
   0 EXIT-HALT-PAST atomic!
   0 EXIT-HALT-GO atomic!
   0 EXIT-HALT-SEEN atomic! ;

: EXIT-HALT-FINISH ( -- )
   EXIT-HALT-IN 1 EXIT-HALT-TASK TEST-WAIT:FOR-CELL
   EXIT-HALT-TASK TASK:HALT
   1 EXIT-HALT-SENT atomic!
   EXIT-HALT-PAST 1 EXIT-HALT-TASK TEST-WAIT:FOR-CELL
   1 EXIT-HALT-GO atomic!
   EXIT-HALT-TASK APP-WAIT-DONE
   s" a HALT landing in a running cleanup runs the cleanup once" T-LABEL
   EXIT-HALT-RUNS atomic@ 1 T=
   s" TASK:HALTED? is true in a cleanup the HALT landed in" T-LABEL
   EXIT-HALT-SEEN atomic@ 1 T=
   T-LABEL-CLEAR
   EXIT-HALT-TASK TASK:KILL ;

: TASK-TEST-EXIT-HALT ( -- )
   ['] EXIT-HALT-CLEAN EXIT-HALT-TASK TASK:AT-EXIT
   EXIT-HALT-RESET
   [: ;] EXIT-HALT-TASK TASK:ACTIVATE
   EXIT-HALT-FINISH
   EXIT-HALT-RESET
   ['] TASK-PAUSER EXIT-HALT-TASK TASK:ACTIVATE
   EXIT-HALT-TASK TASK:HALT
   EXIT-HALT-FINISH ;

variable HALTREQ-ASKED
variable HALTREQ-IN
variable HALTREQ-GO
TASK:MIN-STACK TASK:TASK HALTREQ-TASK

: HALTREQ-CLEAN ( -- )
   1 HALTREQ-IN atomic!
   begin HALTREQ-GO atomic@ 0= while TASK:PAUSE repeat ;

: HALTREQ-BODY ( -- )
   1 HALTREQ-ASKED atomic!
   TASK-LOCK TASK:GET
   TASK-LOCK TASK:RELEASE
   begin TASK:PAUSE again ;

: HALTREQ-WORK ( -- )
   [: HALTREQ-BODY ;] [: HALTREQ-CLEAN ;] finally ;

\ A task blocked in TASK:GET cannot read its own halt; another thread reads it
\ with TASK:HALT-REQUESTED? from the request through the halted run's cleanup.
: TASK-TEST-HALT-REQUESTED ( -- )
   0 HALTREQ-ASKED atomic!
   0 HALTREQ-IN atomic!
   0 HALTREQ-GO atomic!
   s" TASK:HALT-REQUESTED? is false for main's null" T-LABEL
   TASK:SELF TASK:HALT-REQUESTED? TFALSE
   TASK-LOCK TASK:GET
   ['] HALTREQ-WORK HALTREQ-TASK TASK:ACTIVATE
   HALTREQ-ASKED 1 HALTREQ-TASK TEST-WAIT:FOR-CELL
   s" TASK:HALT-REQUESTED? is false for a blocked task not halted" T-LABEL
   HALTREQ-TASK TASK:HALT-REQUESTED? TFALSE
   HALTREQ-TASK TASK:HALT
   s" TASK:HALT-REQUESTED? is true for a halted task blocked in TASK:GET" T-LABEL
   HALTREQ-TASK TASK:HALT-REQUESTED? TTRUE
   TASK-LOCK TASK:RELEASE
   HALTREQ-IN 1 HALTREQ-TASK TEST-WAIT:FOR-CELL
   s" TASK:HALT-REQUESTED? is true in the halted run's cleanup" T-LABEL
   HALTREQ-TASK TASK:HALT-REQUESTED? TTRUE
   1 HALTREQ-GO atomic!
   HALTREQ-TASK APP-WAIT-DONE
   T-LABEL-CLEAR
   HALTREQ-TASK TASK:KILL ;

\ A join needs a task that has been started: one that was never activated and one
\ that was only prepared have nothing to wait for.
: TASK-TEST-JOIN-REJECTED ( -- )
   [: JOIN-IDLE TASK:JOIN JOIN-DROP ;] E-TASK-JOIN TTHROWSQ
   JOIN-IDLE TASK:PREPARE
   [: JOIN-IDLE TASK:JOIN JOIN-DROP ;] E-TASK-JOIN TTHROWSQ
   JOIN-IDLE TASK:KILL ;

\ Main claims a slot only while no task is live, so the probe throws 1 then and
\ E-TASK-USER otherwise; a probe that claims a slot keeps it.
: NO-TASK-LIVE? ( -- bool )
   s" TASK:+USER NTLS n  1 throw" TEST-EVAL:RC 1 = ;

TASK:MIN-STACK TASK:TASK CLAIM-TASK
TASK:MIN-STACK TASK:TASK CLAIM-A
TASK:MIN-STACK TASK:TASK CLAIM-B
300 constant CLAIM-ROUNDS

TASK-TEST-ALIGN8
variable CLAIM-GO
variable CLAIM-UP
variable CLAIM-WRONG

: CLAIM-STATE@ ( -- n )
   CLAIM-TASK BYTE-VIEW TASK-ABI:STATUS-OFF + CELL-VIEW atomic@ ;

: CLAIM-TAKEN? ( -- bool )
   CLAIM-TASK TASK-ABI:TCB.RELEASER atomic@ 0<> ;

\ A halt ends it in its wait with no answer.
: CLAIM-WORK ( -- )
   [: CLAIM-GO atomic@ 0<> ;] TEST-WAIT:POLL
   JOIN-VALUE-N TASK:RETURN ;

: CLAIM-JOIN-WORK ( -- )
   CLAIM-TASK TASK:JOIN JOIN-UNWRAP {: v:n arm:n :}
   arm 0<> if v throw then
   v TASK:RETURN ;

: TASK-TEST-KILL-JOINED ( -- )
   0 CLAIM-GO !
   ['] CLAIM-WORK CLAIM-TASK TASK:ACTIVATE
   ['] CLAIM-JOIN-WORK CLAIM-A TASK:ACTIVATE
   [: CLAIM-TAKEN? ;] TEST-WAIT:POLL
   s" a KILL of a task another task is joining" T-LABEL
   [: CLAIM-TASK TASK:KILL ;] E-TASK-JOIN TTHROWSQ
   s" the joined task runs on, not halted" T-LABEL
   CLAIM-STATE@ TASK-ABI:RUNNING T=
   1 CLAIM-GO atomic!
   s" the joiner gets its answer" T-LABEL
   CLAIM-A TASK:JOIN JOIN-VALUE-N JOIN-OK=
   CLAIM-STATE@ TASK-ABI:EMPTY T=
   T-LABEL-CLEAR ;

: CLAIM-KILL-WORK ( -- )
   1 CLAIM-UP atomic-add drop
   [: CLAIM-UP atomic@ 1 > ;] TEST-WAIT:POLL
   [: CLAIM-TASK TASK:KILL ;] catch TASK:RETURN ;

: CLAIM-KILL-CODE ( ^n -- n )
   TASK:JOIN JOIN-UNWRAP drop ;

\ 0 for the KILL that released the task or found it EMPTY.
: CLAIM-CODES-OK? ( n n -- bool ) {: a:n b:n :}
   a 0= b 0= or
   a 0= a E-TASK-JOIN = or and
   b 0= b E-TASK-JOIN = or and ;

: CLAIM-KILL-ROUND ( -- )
   0 CLAIM-UP !
   ['] TASK-PAUSER CLAIM-TASK TASK:ACTIVATE
   ['] CLAIM-KILL-WORK CLAIM-A TASK:ACTIVATE
   ['] CLAIM-KILL-WORK CLAIM-B TASK:ACTIVATE
   CLAIM-A CLAIM-KILL-CODE CLAIM-B CLAIM-KILL-CODE CLAIM-CODES-OK?
   CLAIM-STATE@ TASK-ABI:EMPTY = and
   0= if 1 CLAIM-WRONG +! then ;

: TASK-TEST-KILL-TWICE ( -- )
   0 CLAIM-WRONG !
   CLAIM-ROUNDS 0 ?do CLAIM-KILL-ROUND loop
   s" of two KILLs at once one releases the task" T-LABEL
   CLAIM-WRONG @ 0 T=
   NO-TASK-LIVE? TTRUE
   T-LABEL-CLEAR ;

\ A Windows thread's wait on its own handle never ends.
HB-TARGET-WINDOWS? 0= [if]
: CLAIM-SELF-WORK ( -- )
   [: TASK:SELF TASK:KILL ;] catch TASK:RETURN ;

: TASK-TEST-KILL-SELF ( -- )
   ['] CLAIM-SELF-WORK CLAIM-TASK TASK:ACTIVATE
   CLAIM-TASK APP-WAIT-DONE
   s" a task's KILL of itself fails and leaves it to its owner's JOIN" T-LABEL
   CLAIM-TASK TASK:JOIN E-TASK-THREAD JOIN-OK=
   T-LABEL-CLEAR ;
[then]
HB-TARGET-WINDOWS? [if]
: TASK-TEST-KILL-SELF ( -- ) ;
[then]

: TASK-TEST-JOIN-TYPES ( -- )
   s" TASK-JOIN-OK ( ^n -- result<n,n> ) TASK:JOIN"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" TASK-JOIN-RAW ( n -- result<n,n> ) TASK:JOIN"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-JOIN-N ( ^n -- n ) TASK:JOIN"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-RET-OK ( n -- ) TASK:RETURN"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" TASK-RET-PTR ( ^n -- ) TASK:RETURN"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-EXIT-OK ( [ -- ] ^n -- ) TASK:AT-EXIT"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" TASK-EXIT-RAW ( n ^n -- ) TASK:AT-EXIT"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-EXIT-IN ( [ n -- ] ^n -- ) TASK:AT-EXIT"
      CHECK-QUIET-CANDIDATE! 0 T= ;

: TASK-TEST-CALLBACK-TYPES ( -- )
   s" TASK-CB-GOOD ( [ -- ] ^n -- ) TASK:ACTIVATE"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" TASK-CB-RAW ( n ^n -- ) TASK:ACTIVATE"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-CB-INPUT ( [ n -- n ] ^n -- ) TASK:ACTIVATE"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-CB-OUTPUT ( [ -- n ] ^n -- ) TASK:ACTIVATE"
      CHECK-QUIET-CANDIDATE! 0 T= ;

: TASK-TEST-THROW-TYPES ( -- )
   s" TASK-TH-GOOD ( ^n -- n ) TASK:THROW@"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" TASK-TH-RAW ( n -- n ) TASK:THROW@"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-TH-BOOL ( ^n -- bool ) TASK:THROW@"
      CHECK-QUIET-CANDIDATE! 0 T= ;

\ A spin costs the spinning task CPU time, and never more than the wall time
\ the spin spanned, so a clock that never advanced or misread its timespec
\ fails here although it passes every sleep.
: TASK-TEST-SPIN-CPU ( -- )
   mono-ns {: t0:n :}
   TIME:THREAD-CPU-NS {: cpu0:n :}
   t0 SPIN-NS + begin dup mono-ns > while repeat drop
   TIME:THREAD-CPU-NS cpu0 - {: cpu:n :}
   mono-ns t0 - {: wall:n :}
   cpu 0 > TTRUE
   cpu wall CPU-TICK-NS + <= TTRUE ;

: SLEEP-MEASURE ( -- n n )
   TIME:THREAD-CPU-NS {: cpu0:n :}
   mono-ns {: t0:n :}
   SLEEP-MS >MS TASK:SLEEP
   mono-ns t0 -
   TIME:THREAD-CPU-NS cpu0 - ;

: SLEEP-CHECK ( n n -- ) {: elapsed:n cpu:n :}
   elapsed SLEEP-LEAST-NS >= TTRUE
   cpu SLEEP-CPU-NS CPU-TICK-NS + < TTRUE ;

: TASK-TEST-SLEEP-MAIN ( -- )
   SLEEP-MEASURE SLEEP-CHECK ;

: SLEEP-WORKER-BODY ( -- )
   SLEEP-MEASURE SLEEP-W-CPU ! SLEEP-W-NS ! ;

: TASK-TEST-SLEEP-WORKER ( -- )
   0 SLEEP-W-NS ! 0 SLEEP-W-CPU !
   ['] SLEEP-WORKER-BODY SLEEP-WORKER TASK:ACTIVATE
   SLEEP-WORKER APP-WAIT-DONE
   SLEEP-WORKER TASK:THROW@ 0 T=
   SLEEP-WORKER TASK:KILL
   SLEEP-W-NS @ SLEEP-W-CPU @ SLEEP-CHECK ;

\ Runs q until one run is shorter than SLEEP-MS: a loaded host only lengthens a
\ run. A q that always parks that long hangs here.
: UNTIL-SHORT ( [ -- ] -- ) {: q :}
   begin
      mono-ns {: t0:n :}
      q execute
      mono-ns t0 - SLEEP-LEAST-NS <
   until ;

: TASK-TEST-SLEEP-EDGES ( -- )
   [: 0 >MS TASK:SLEEP ;] UNTIL-SHORT ;

: SLEEP-SLEEPER-BODY ( -- )
   begin
      1 SLEEP-GEN atomic-add drop
      SLEEP-MS >MS TASK:SLEEP
      1 SLEEP-GEN atomic-add drop
      SLEEP-SEEN atomic@ 0<>
   until ;

\ A step that starts and ends with SLEEP-GEN at one odd value ran while the
\ sleeper was inside one TASK:SLEEP.
: SLEEP-STEP? ( -- bool )
   SLEEP-GEN atomic@ {: gen:n :}
   TASK:PAUSE
   gen 1 and 0<> SLEEP-GEN atomic@ gen = and ;

: SLEEP-COUNTER-BODY ( -- )
   begin SLEEP-STEP? until
   1 SLEEP-SEEN atomic! ;

\ A sleeping task holds nothing, so the counter steps inside a sleep; the
\ sleeper sleeps again until it has.
: TASK-TEST-SLEEP-CONCURRENT ( -- )
   0 SLEEP-GEN ! 0 SLEEP-SEEN !
   ['] SLEEP-SLEEPER-BODY SLEEP-SLEEPER TASK:ACTIVATE
   ['] SLEEP-COUNTER-BODY SLEEP-COUNTER TASK:ACTIVATE
   SLEEP-SEEN 1 SLEEP-COUNTER TEST-WAIT:FOR-CELL
   SLEEP-SLEEPER APP-WAIT-DONE
   SLEEP-COUNTER APP-WAIT-DONE
   SLEEP-SLEEPER TASK:THROW@ 0 T=
   SLEEP-COUNTER TASK:THROW@ 0 T=
   SLEEP-SLEEPER TASK:KILL
   SLEEP-COUNTER TASK:KILL ;

: SLEEP-HALT-BODY ( -- )
   SLEEP-MS >MS TASK:SLEEP
   begin TASK:PAUSE again ;

\ A sleeping task observes no TASK:HALT until it wakes, so the kill of one
\ blocks for the rest of the sleep and joins it at the TASK:PAUSE after it.
: TASK-TEST-SLEEP-KILL ( -- )
   mono-ns {: t0:n :}
   ['] SLEEP-HALT-BODY SLEEP-KILLED TASK:ACTIVATE
   SLEEP-KILLED TASK:HALT
   SLEEP-KILLED TASK:KILL
   mono-ns t0 - SLEEP-LEAST-NS >= TTRUE ;

\ WAKE is a hint and WAIT waits for one, so every case here re-checks its own
\ cell after the WAIT returns instead of treating the wake-up as the message.
16 constant STOP-ITEM-N

TASK:MIN-STACK TASK:TASK STOP-PROD
TASK:MIN-STACK TASK:TASK STOP-CONS
TASK:MIN-STACK TASK:TASK STOP-EARLY
TASK:MIN-STACK TASK:TASK STOP-HALTED
TASK:MIN-STACK TASK:TASK STOP-WAKER
TASK:MIN-STACK TASK:TASK STOP-IDLE
TASK:MIN-STACK TASK:TASK STOP-ENDED
TASK:MIN-STACK TASK:TASK STOP-MANY
TASK:SEMAPHORE STOP-GATE

TASK-TEST-ALIGN8
variable STOP-SLOT
variable STOP-TAKEN
variable STOP-EARLY-DONE
variable STOP-PARKED
variable STOP-WAKED
variable STOP-HINT                    \ 1 when a run opened with a hint pending
variable STOP-MANY-HINTS
PTR-VARIABLE STOP-MAIN-TCB

: STOP-MAIN-TCB@ ( -- ^n )
   STOP-MAIN-TCB @ ;

HB-TARGET-LINUX? [if]
\ Returns once the task is parked in its wait: blocked in futex(2) on its park.
: TASK-PARKS ( ^n -- )
   [: dup BYTE-VIEW TASK-ABI:PARK-OFF + TASK-ABI:SEMAPHORE-BYTES
      TEST-WAIT:FUTEX-WAITERS 0<> ;] TEST-WAIT:POLL drop ;
[then]
HB-TARGET-LINUX? 0= [if]
\ No reader of the call a thread is blocked in: a grace stands in for it, so
\ the task is likely parked when it ends, never certainly.
5 constant STOP-PARK-MS
: TASK-PARKS ( ^n -- )
   drop  STOP-PARK-MS >MS TASK:SLEEP ;
[then]

: STOP-WAIT-SLOT ( n -- ) {: want:n :}
   begin
      STOP-SLOT atomic@ want = if exit then
      TASK:WAIT
   again ;

: STOP-PROD-WORK ( -- )
   STOP-ITEM-N 1 + 1 ?do
      0 STOP-WAIT-SLOT
      i STOP-SLOT atomic!
      STOP-CONS TASK:WAKE
   loop ;

: STOP-CONS-WORK ( -- )
   STOP-ITEM-N 1 + 1 ?do
      i STOP-WAIT-SLOT
      1 STOP-TAKEN atomic-add drop
      0 STOP-SLOT atomic!
      STOP-PROD TASK:WAKE
   loop ;

: TASK-TEST-STOP-PIPE ( -- )
   0 STOP-SLOT ! 0 STOP-TAKEN !
   ['] STOP-CONS-WORK STOP-CONS TASK:ACTIVATE
   ['] STOP-PROD-WORK STOP-PROD TASK:ACTIVATE
   STOP-PROD APP-WAIT-DONE
   STOP-CONS APP-WAIT-DONE
   STOP-TAKEN @ STOP-ITEM-N T=
   STOP-PROD TASK:THROW@ 0 T=
   STOP-CONS TASK:THROW@ 0 T=
   STOP-PROD TASK:KILL
   STOP-CONS TASK:KILL ;

\ The worker is parked in a SEMAPHORE, not in its WAIT, when the WAKE arrives:
\ the count is what makes the WAIT return without a second WAKE being posted.
: STOP-EARLY-WORK ( -- )
   STOP-GATE TASK:WAIT-SEM
   TASK:WAIT
   1 STOP-EARLY-DONE atomic! ;

: TASK-TEST-STOP-EARLY ( -- )
   0 STOP-EARLY-DONE !
   0 STOP-GATE TASK:SEMAPHORE-INIT
   ['] STOP-EARLY-WORK STOP-EARLY TASK:ACTIVATE
   STOP-EARLY TASK:WAKE
   STOP-GATE TASK:SIGNAL-SEM
   STOP-EARLY-DONE 1 STOP-EARLY TEST-WAIT:FOR-CELL
   STOP-EARLY APP-WAIT-DONE
   STOP-EARLY TASK:THROW@ 0 T=
   STOP-EARLY TASK:KILL
   STOP-GATE TASK:SEMAPHORE-DESTROY ;

3 constant STOP-MANY-N

\ The hints the calling task's park holds, each taken without blocking.
: STOP-HINTS ( -- n )
   0 begin 0 >MS TASK:WAIT-MS while 1 + repeat ;

\ WAKEs of a task waiting elsewhere, here in a SEMAPHORE, leave its park one
\ hint however many arrive, so none can pass SEM_VALUE_MAX.
: STOP-MANY-WORK ( -- )
   STOP-GATE TASK:WAIT-SEM
   STOP-HINTS STOP-MANY-HINTS atomic! ;

: TASK-TEST-STOP-MANY ( -- )
   -1 STOP-MANY-HINTS !
   0 STOP-GATE TASK:SEMAPHORE-INIT
   ['] STOP-MANY-WORK STOP-MANY TASK:ACTIVATE
   STOP-MANY-N 0 ?do STOP-MANY TASK:WAKE loop
   STOP-GATE TASK:SIGNAL-SEM
   STOP-MANY APP-WAIT-DONE
   STOP-MANY-HINTS @ 1 T=
   STOP-MANY TASK:THROW@ 0 T=
   STOP-MANY TASK:KILL
   STOP-GATE TASK:SEMAPHORE-DESTROY ;

\ A WAIT loop that must also answer TASK:HALT pauses in the loop: the halt wakes
\ the task, the WAIT returns, and the PAUSE after it ends the task through the
\ same TASK-END as any other ending - so the cleanup still runs.
: STOP-HALTED-WORK ( -- )
   1 STOP-PARKED atomic!
   begin TASK:WAIT TASK:PAUSE again ;

: TASK-TEST-STOP-HALT ( -- )
   0 STOP-PARKED !
   ['] JOIN-MARK STOP-HALTED TASK:AT-EXIT
   ['] STOP-HALTED-WORK STOP-HALTED TASK:ACTIVATE
   STOP-PARKED 1 STOP-HALTED TEST-WAIT:FOR-CELL
   STOP-HALTED TASK-PARKS
   STOP-HALTED TASK:HALT
   STOP-HALTED APP-WAIT-DONE
   STOP-HALTED TASK:DONE? TTRUE
   STOP-HALTED TASK-EXIT-MARK TASK:HIS @ 1 T=
   STOP-HALTED TASK:KILL ;

\ The main thread has no TCB, so its WAIT parks on package TASK's one main
\ record and the worker wakes it through the null TCB TASK:SELF answers there.
: STOP-WAKER-WORK ( -- )
   1 STOP-WAKED atomic!
   STOP-MAIN-TCB@ TASK:WAKE ;

: TASK-TEST-STOP-MAIN ( -- )
   0 STOP-WAKED !
   TASK:SELF-N 0 T=
   TASK:SELF STOP-MAIN-TCB !
   ['] STOP-WAKER-WORK STOP-WAKER TASK:ACTIVATE
   TASK:WAIT
   STOP-WAKED @ 1 T=
   STOP-WAKER APP-WAIT-DONE
   STOP-WAKER TASK:THROW@ 0 T=
   STOP-WAKER TASK:KILL ;

\ WAKEs of main before its first wait, which makes its park, leave one hint
\ that the wait takes. A child engine: this image's main has waited already.
: STOP-MAIN-FIRST$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK W" SB-APPEND TASK-LF
   s" PTR-VARIABLE MAIN-TCB" SB-APPEND TASK-LF
   s" : WORK ( -- ) 3 0 ?do MAIN-TCB @ TASK:WAKE loop ;" SB-APPEND TASK-LF
   s" : HINTS ( -- n ) 0 begin 0 >MS TASK:WAIT-MS while 1 + repeat ;" SB-APPEND TASK-LF
   s" : JOINED ( result<n,n> -- ) MATCH result ok OF drop ENDOF err OF drop ENDOF ;MATCH ;" SB-APPEND TASK-LF
   s" TASK:SELF MAIN-TCB !" SB-APPEND TASK-LF
   s" ' WORK W TASK:ACTIVATE W TASK:JOIN JOINED HINTS ." SB-APPEND TASK-LF
   SB$ ;

: TASK-TEST-STOP-MAIN-FIRST ( -- )
   STOP-MAIN-FIRST$ 0 TASK-RUN-EXITS {: outu:len erru:len :}
   TASK-OUT outu LEN>N >str S\" 1\n" T$=
   erru LEN>N 0 T= ;

: STOP-HINT-WORK ( -- )
   0 >MS TASK:WAIT-MS if 1 else 0 then STOP-HINT atomic! ;

: STOP-HINT-RUN ( ^n -- ) {: tcb:^ :}
   -1 STOP-HINT !
   ['] STOP-HINT-WORK tcb TASK:ACTIVATE
   tcb APP-WAIT-DONE
   STOP-HINT @ 0 T= ;

: STOP-SELF-HINT-WORK ( -- )
   TASK:SELF TASK:WAKE ;

\ A WAKE of a task that is not running returns and posts nothing; a run that
\ ended with a hint pending leaves none to the next run.
: TASK-TEST-STOP-NO-HINT ( -- )
   STOP-IDLE TASK:WAKE
   STOP-IDLE TASK:PREPARE
   STOP-IDLE TASK:WAKE
   STOP-IDLE TASK:KILL
   ['] STOP-SELF-HINT-WORK STOP-ENDED TASK:ACTIVATE
   STOP-ENDED APP-WAIT-DONE
   STOP-ENDED TASK:WAKE
   STOP-ENDED STOP-HINT-RUN
   STOP-ENDED TASK:KILL ;

: TASK-TEST-STOP-TYPES ( -- )
   s" TASK-STOP-OK ( -- ) TASK:WAIT"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" TASK-STOP-N ( -- n ) TASK:WAIT"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" TASK-WAKE-OK ( ^n -- ) TASK:WAKE"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" TASK-WAKE-RAW ( n -- ) TASK:WAKE"
      CHECK-QUIET-CANDIDATE! 0 T= ;

\ WAIT-MS answers which came first, the hint or the deadline. A hint that
\ arrives must cut the wait short, no hint must hold it to the deadline, and a
\ hint that meets the deadline must be counted exactly once: by this park or by
\ the next.
\ Past any mono-ns plus it the deadline still fits a cell, and no run reaches
\ it: only a wake ends these waits.
CELL-NS-MAX 2 / TIME:NS-PER-MS / constant STOP-FOR-NEVER-MS
8 constant STOP-FOR-EDGE-N           \ wakes timed to land as the deadline passes

TASK:MIN-STACK TASK:TASK STOP-FOR-HALTED
TASK:MIN-STACK TASK:TASK STOP-FOR-WAKER

TASK-TEST-ALIGN8
variable STOP-FOR-READY
variable STOP-FOR-WOKEN
variable STOP-FOR-SEEN

: STOP-FOR-LATE-WORK ( -- )
   SLEEP-MS >MS TASK:SLEEP
   STOP-MAIN-TCB@ TASK:WAKE ;

\ Empties the main park, whatever earlier cases left in it.
: STOP-FOR-DRAIN ( -- )
   begin 0 >MS TASK:WAIT-MS 0= until ;

\ A window of 0 has passed: it answers at once, taking a pending hint; a
\ window without end takes a pending hint at once too.
: STOP-FOR-PASSED ( -- )
   [: 0 >MS TASK:WAIT-MS TFALSE ;] UNTIL-SHORT
   TASK:SELF TASK:WAKE  0 >MS TASK:WAIT-MS TTRUE
   TASK:SELF TASK:WAKE  -1 >MS TASK:WAIT-MS TTRUE ;

: STOP-FOR-FOREVER ( -- )
   TASK:SELF STOP-MAIN-TCB !
   mono-ns {: t0:n :}
   ['] STOP-FOR-LATE-WORK STOP-FOR-WAKER TASK:ACTIVATE
   TIME:FOREVER TASK:WAIT-MS TTRUE
   mono-ns t0 - SLEEP-LEAST-NS >= TTRUE
   STOP-FOR-WAKER APP-WAIT-DONE
   STOP-FOR-WAKER TASK:THROW@ 0 T=
   STOP-FOR-WAKER TASK:KILL ;

: TASK-TEST-STOP-FOR-MAIN ( -- )
   STOP-FOR-DRAIN
   mono-ns {: t0:n :}
   SLEEP-MS >MS TASK:WAIT-MS TFALSE
   mono-ns t0 - SLEEP-LEAST-NS >= TTRUE
   STOP-FOR-PASSED
   1 63 lshift TASK:WAIT-UNTIL TFALSE
   TASK:SELF TASK:WAKE
   STOP-FOR-NEVER-MS >MS TASK:WAIT-MS TTRUE
   STOP-FOR-FOREVER ;

\ The worker's wake and the main thread's deadline fall on the same instant, so
\ some rounds take the wake and some time out with it landing just after. Once
\ the waker has ended, exactly one hint is accounted for: a round that timed
\ out finds it pending at once, a round that took it finds nothing.
: TASK-TEST-STOP-FOR-EDGE ( -- )
   TASK:SELF STOP-MAIN-TCB !
   STOP-FOR-DRAIN
   STOP-FOR-EDGE-N 0 ?do
      ['] STOP-FOR-LATE-WORK STOP-FOR-WAKER TASK:ACTIVATE
      SLEEP-MS >MS TASK:WAIT-MS {: woke:bool :}
      STOP-FOR-WAKER APP-WAIT-DONE
      STOP-FOR-WAKER TASK:THROW@ 0 T=
      STOP-FOR-WAKER TASK:KILL
      0 >MS TASK:WAIT-MS woke if TFALSE else TTRUE then
      0 >MS TASK:WAIT-MS TFALSE
   loop ;

: STOP-FOR-HALT-WORK ( -- )
   1 STOP-FOR-READY atomic!
   STOP-FOR-NEVER-MS >MS TASK:WAIT-MS if 1 STOP-FOR-WOKEN atomic! then
   TASK:HALTED? if 1 STOP-FOR-SEEN atomic! then
   begin TASK:PAUSE again ;

: TASK-TEST-STOP-FOR-HALT ( -- )
   0 STOP-FOR-READY ! 0 STOP-FOR-WOKEN ! 0 STOP-FOR-SEEN !
   ['] STOP-FOR-HALT-WORK STOP-FOR-HALTED TASK:ACTIVATE
   STOP-FOR-READY 1 STOP-FOR-HALTED TEST-WAIT:FOR-CELL
   STOP-FOR-HALTED TASK-PARKS
   STOP-FOR-HALTED TASK:HALT
   STOP-FOR-HALTED APP-WAIT-DONE
   STOP-FOR-WOKEN @ 1 T=
   STOP-FOR-SEEN @ 1 T=
   STOP-FOR-HALTED TASK:KILL ;

HB-TARGET-LINUX? [if]
\ Stops this process, waits until every thread of it has stopped, since a
\ sooner SIGCONT cancels the stop, and continues it.
: SELF-STOP$ ( -- str )
   SB-RESET
   s" kill -STOP $PPID" SB-APPEND TASK-LF
   s" while grep -L '^State:.T' /proc/$PPID/task/*/status | grep -q ." SB-APPEND TASK-LF
   s" do :; done" SB-APPEND TASK-LF
   s" kill -CONT $PPID" SB-APPEND TASK-LF
   SB$ ;

: SELF-STOP ( -- )
   PROC-ARGV-RESET
   s" /bin/sh" SELF-STOP$ TASK-OUT TASK-CAP >LEN TASK-ERR TASK-CAP >LEN
   TIME:FOREVER RUN-ARGV-STDIN-CAPTURE-OUTCOME {: outu:len erru:len oc :}
   SELF-STOP$ TASK-OUT outu LEN>N >str TASK-ERR erru LEN>N >str
   oc 0 T-ENDING-EXITED= ;

\ A task parked with a deadline still counts as parked after a stop.
: TASK-TEST-STOP-FOR-STOPPED ( -- )
   s" a stop leaves a timed park a park" T-LABEL
   ['] STOP-FOR-HALT-WORK STOP-FOR-HALTED TASK:ACTIVATE
   STOP-FOR-HALTED TASK-PARKS
   SELF-STOP
   STOP-FOR-HALTED TASK-PARKS
   STOP-FOR-HALTED TASK:DONE? TFALSE
   STOP-FOR-HALTED TASK:KILL ;
[then]
HB-TARGET-LINUX? 0= [if]
: TASK-TEST-STOP-FOR-STOPPED ( -- ) ;
[then]

10000 constant SEM-UNTIL-FAR-MS        \ a deadline the signal comes well before

TASK:MIN-STACK TASK:TASK SEM-UNTIL-SIGNALER
TASK:SEMAPHORE SEM-UNTIL-SEM

: SEM-UNTIL-SIGNAL-WORK ( -- )
   SLEEP-MS >MS TASK:SLEEP
   SEM-UNTIL-SEM TASK:SIGNAL-SEM ;

: SEM-UNTIL-SIGNALLED ( -- )
   s" WAIT-SEM-UNTIL takes a signal before its deadline" T-LABEL
   ['] SEM-UNTIL-SIGNAL-WORK SEM-UNTIL-SIGNALER TASK:ACTIVATE
   SEM-UNTIL-FAR-MS >MS TIME:DEADLINE {: deadline:n :}
   SEM-UNTIL-SEM deadline TASK:WAIT-SEM-UNTIL TTRUE
   mono-ns deadline < TTRUE
   SEM-UNTIL-SIGNALER APP-WAIT-DONE
   SEM-UNTIL-SIGNALER TASK:THROW@ 0 T=
   SEM-UNTIL-SIGNALER TASK:KILL ;

: SEM-UNTIL-TIMED-OUT ( -- )
   s" WAIT-SEM-UNTIL with no signal answers false at its deadline" T-LABEL
   SLEEP-MS >MS TIME:DEADLINE {: deadline:n :}
   SEM-UNTIL-SEM deadline TASK:WAIT-SEM-UNTIL TFALSE
   mono-ns deadline >= TTRUE ;

\ Deadline 0 has passed for every mono-ns.
: SEM-UNTIL-PASSED ( -- )
   s" WAIT-SEM-UNTIL past its deadline takes only a count there" T-LABEL
   SEM-UNTIL-SEM TASK:SIGNAL-SEM
   SEM-UNTIL-SEM 0 TASK:WAIT-SEM-UNTIL TTRUE
   [: SEM-UNTIL-SEM 0 TASK:WAIT-SEM-UNTIL TFALSE ;] UNTIL-SHORT ;

: TASK-TEST-SEM-UNTIL ( -- )
   0 SEM-UNTIL-SEM TASK:SEMAPHORE-INIT
   SEM-UNTIL-SIGNALLED
   SEM-UNTIL-TIMED-OUT
   SEM-UNTIL-PASSED
   T-LABEL-CLEAR
   SEM-UNTIL-SEM TASK:SEMAPHORE-DESTROY ;

\ The sanctioned teardown - the owner sets a stop flag, the body writes its own
\ "I am finished" flag and returns, the owner KILLs - lands inside the interval
\ in which the task is finishing: that last write precedes TASK-END and the
\ thread entry's own DONE store. The owner's KILL reaches a TCB that still says
\ RUNNING and finds it DONE a moment later, and KILL and HALT must both
\ tolerate it.

TASK:MIN-STACK TASK:TASK KILL-ENDED
TASK:MIN-STACK TASK:TASK HALT-ENDED
TASK:MIN-STACK TASK:TASK HALT-IDLE
TASK:MIN-STACK TASK:TASK KILL-RACE-TASK
TASK:MIN-STACK TASK:TASK ENTRY-RACE-TASK

TASK-TEST-ALIGN8
variable ENDED-RAN
variable KILL-RACE-GO
variable KILL-RACE-ENDING
variable KILL-RACE-THREW
variable KILL-RACE-LEFT
variable ENTRY-RACE-RUNNING
variable ENTRY-RACE-PENDING

3000 constant KILL-RACE-ROUNDS

\ Enough activations for the create window to be hit repeatedly: the window
\ cannot be forced, so the case takes many short rounds instead of one timed one.
400 constant ENTRY-RACE-ROUNDS

: ENDED-WORK ( -- )
   1 ENDED-RAN atomic-add drop ;

: TASK-TEST-KILL-ENDED ( -- )
   0 ENDED-RAN !
   ['] ENDED-WORK KILL-ENDED TASK:ACTIVATE
   KILL-ENDED APP-WAIT-DONE
   KILL-ENDED TASK:DONE? TTRUE
   KILL-ENDED TASK:KILL
   KILL-ENDED TASK:DONE? TFALSE
   NO-TASK-LIVE? TTRUE
   ['] ENDED-WORK KILL-ENDED TASK:ACTIVATE
   KILL-ENDED APP-WAIT-DONE
   KILL-ENDED TASK:KILL
   KILL-ENDED TASK:DONE? TFALSE
   NO-TASK-LIVE? TTRUE
   ENDED-RAN @ 2 T= ;

\ Halting a task that has ended is a no-op, not a throw: it has no PAUSE left to
\ observe the request.
: TASK-TEST-HALT-ENDED ( -- )
   0 ENDED-RAN !
   ['] ENDED-WORK HALT-ENDED TASK:ACTIVATE
   HALT-ENDED APP-WAIT-DONE
   [: HALT-ENDED TASK:HALT ;] catch 0 T=
   HALT-ENDED TASK:DONE? TTRUE
   HALT-ENDED TASK:KILL
   HALT-ENDED TASK:DONE? TFALSE
   ENDED-RAN @ 1 T= ;

\ A task that was never activated and one that is only prepared have no run to
\ halt either, and their state is left alone. The ACTIVATE that follows is what
\ proves it: a HALT-REQ written into either state would reject it.
: TASK-TEST-HALT-IDLE ( -- )
   0 ENDED-RAN !
   [: HALT-IDLE TASK:HALT ;] catch 0 T=
   HALT-IDLE TASK:PREPARE
   [: HALT-IDLE TASK:HALT ;] catch 0 T=
   ['] ENDED-WORK HALT-IDLE TASK:ACTIVATE
   HALT-IDLE APP-WAIT-DONE
   ENDED-RAN @ 1 T=
   HALT-IDLE TASK:KILL ;

: KILL-RACE-WORK ( -- )
   begin KILL-RACE-GO atomic@ 0 <> until
   1 KILL-RACE-ENDING atomic! ;

: KILL-RACE-ROUND ( -- )
   0 KILL-RACE-GO atomic!
   0 KILL-RACE-ENDING atomic!
   ['] KILL-RACE-WORK KILL-RACE-TASK TASK:ACTIVATE
   1 KILL-RACE-GO atomic!
   KILL-RACE-ENDING 1 KILL-RACE-TASK TEST-WAIT:FOR-CELL
   [: KILL-RACE-TASK TASK:KILL ;] catch 0 <> if
      1 KILL-RACE-THREW +!
      exit
   then
   KILL-RACE-TASK TASK:DONE? if 1 KILL-RACE-LEFT +! then ;

: TASK-TEST-KILL-RACE ( -- )
   0 KILL-RACE-THREW !
   0 KILL-RACE-LEFT !
   KILL-RACE-ROUNDS 0 do KILL-RACE-ROUND loop
   KILL-RACE-THREW @ 0 T=
   KILL-RACE-LEFT @ 0 T=
   NO-TASK-LIVE? TTRUE ;

\ From the HALT's return until the DONE store the state must read HALT-REQ or
\ DONE; a RUNNING there is a store that landed after the request. The HALT-REQ
\ reads are counted too, so a case that stopped reading inside the window fails
\ instead of passing whatever the entry writes.
\
\ TASK-STATE@ is private and package TASK seals both its wordlists, so
\ reopening it for a reader dies at load.
: ENTRY-RACE-STATE@ ( -- n )
   ENTRY-RACE-TASK BYTE-VIEW TASK-ABI:STATUS-OFF + CELL-VIEW @ ;

: ENTRY-RACE-ROUND ( -- )
   ['] TASK-PAUSER ENTRY-RACE-TASK TASK:ACTIVATE
   ENTRY-RACE-TASK TASK:HALT
   begin
      ENTRY-RACE-STATE@
      dup TASK-ABI:RUNNING = if 1 ENTRY-RACE-RUNNING +! then
      dup TASK-ABI:HALT-REQ = if 1 ENTRY-RACE-PENDING +! then
      TASK-ABI:DONE = dup 0= if TASK:PAUSE then
   until
   ENTRY-RACE-TASK TASK:KILL ;

: TASK-TEST-ENTRY-RACE ( -- )
   0 ENTRY-RACE-RUNNING !
   0 ENTRY-RACE-PENDING !
   ENTRY-RACE-ROUNDS 0 do ENTRY-RACE-ROUND loop
   ENTRY-RACE-RUNNING @ 0 T=
   ENTRY-RACE-PENDING @ 0 <> TTRUE
   NO-TASK-LIVE? TTRUE ;

\ A task ends by publishing DONE with release ordering or an owner that only
\ polls TASK:DONE? has no edge to the body's writes. ARM emits STLR and x86-64
\ a memory XCHG, whose implicit lock supplies the ordering. The entry's bytes
\ pin that choice; the visibility case below can only fail when the hardware
\ reorders.
\
\ A64 encodings, both with Rn in bits 9:5 and Rt in bits 4:0:
\   STLR Xt,[Xn]         1100 1000 1001 1111 1111 11nn nnnt tttt   (no offset)
\   STR  Xt,[Xn,#imm]    1111 1001 00ii iiii iiii iinn nnnt tttt   (imm scaled by 8)
$FFFFFC00 constant W-STLR-MASK                    \ everything but Rn and Rt
$C89FFC00 constant W-STLR-BITS
$C89FFC00 11 5 lshift or 10 or constant W-STLR-DONE        \ STLR x10,[x11]
$F9000000 TASK-ABI:STATUS-OFF 8 / 10 lshift or 9 5 lshift or 10 or
   constant W-STR-DONE-PLAIN                               \ STR x10,[x9,#STATUS-OFF]
$D65F03C0 constant W-RET

\ x86-64 encodings at TASK-ABI:STATUS-OFF ($50): XCHG [rcx+$50],rax is the
\ release publication; MOV [rcx+$50],rax is its plain-store regression.
$50418748 constant W-XCHG-DONE
$50418948 constant W-MOV-DONE-PLAIN
$C3 constant B-RET

\ The cap is the "this is not the entry" bound, not a measurement: a walk that
\ runs past it read the wrong address.
128 constant ENTRY-WORD-CAP
512 constant ENTRY-BYTE-CAP

: ENTRY-W32@ ( n -- n ) {: a:n :}
   a 4 CODE-BYTES:AT STR:DATA {: p:^ :}
   p c@  p 1+ c@ 8 lshift or  p 2 + c@ 16 lshift or  p 3 + c@ 24 lshift or ;

: ENTRY-B8@ ( n -- n ) {: a:n :}
   a 1 CODE-BYTES:AT STR:DATA c@ ;

variable ENTRY-STLR-ANY               \ release stores of any shape
variable ENTRY-STLR-DONE              \ STLR x10,[x11] - the DONE publication
variable ENTRY-STR-PLAIN              \ STR x10,[x9,#STATUS-OFF] - a plain DONE store, which must not appear
variable ENTRY-WORDS

: ENTRY-SCAN-ARM ( -- )
   0 ENTRY-STLR-ANY !  0 ENTRY-STLR-DONE !  0 ENTRY-STR-PLAIN !  0 ENTRY-WORDS !
   TASK:PTHREAD-ENTRY {: base:n :}
   ENTRY-WORD-CAP 0 do
      base i 4 * + ENTRY-W32@
      dup W-STLR-MASK and W-STLR-BITS = if 1 ENTRY-STLR-ANY +! then
      dup W-STLR-DONE = if 1 ENTRY-STLR-DONE +! then
      dup W-STR-DONE-PLAIN = if 1 ENTRY-STR-PLAIN +! then
      i 1 + ENTRY-WORDS !
      W-RET = if unloop exit then
   loop
   s" task-test: no RET within the pthread entry's bound" EXIT-STATUS:FAILURE die ;

: TASK-TEST-ENTRY-RELEASE-ARM ( -- )
   ENTRY-SCAN-ARM
   s" the pthread entry publishes DONE with STLR x10,[x11]" T-LABEL
   ENTRY-STLR-DONE @ 1 T=
   s" ... and that release is the entry's only one" T-LABEL
   ENTRY-STLR-ANY @ 1 T=
   s" ... so no plain STR puts DONE in the status cell" T-LABEL
   ENTRY-STR-PLAIN @ 0 T=
   s" ... all of it inside the entry's bounded span" T-LABEL
   ENTRY-WORDS @ ENTRY-WORD-CAP < TTRUE ;

variable ENTRY-XCHG-DONE
variable ENTRY-MOV-PLAIN
variable ENTRY-BYTES

: ENTRY-SCAN-X64 ( -- )
   0 ENTRY-XCHG-DONE !  0 ENTRY-MOV-PLAIN !  0 ENTRY-BYTES !
   TASK:PTHREAD-ENTRY {: base:n :}
   ENTRY-BYTE-CAP 3 - 0 do
      base i + ENTRY-W32@ dup W-XCHG-DONE = if 1 ENTRY-XCHG-DONE +! then
      W-MOV-DONE-PLAIN = if 1 ENTRY-MOV-PLAIN +! then
      i 1+ ENTRY-BYTES !
      base i + ENTRY-B8@ B-RET = if unloop exit then
   loop
   s" task-test: no RET within the pthread entry's bound" EXIT-STATUS:FAILURE die ;

: TASK-TEST-ENTRY-RELEASE-X64 ( -- )
   ENTRY-SCAN-X64
   s" the pthread entry publishes DONE with locked XCHG" T-LABEL
   ENTRY-XCHG-DONE @ 1 T=
   s" ... and no plain MOV puts DONE in the status cell" T-LABEL
   ENTRY-MOV-PLAIN @ 0 T=
   s" ... all of it inside the entry's bounded span" T-LABEL
   ENTRY-BYTES @ ENTRY-BYTE-CAP < TTRUE ;

: TASK-TEST-ENTRY-RELEASE ( -- )
   HB-TARGET-X86-64? if TASK-TEST-ENTRY-RELEASE-X64 exit then
   TASK-TEST-ENTRY-RELEASE-ARM ;

TASK:MIN-STACK TASK:TASK DONE-PUB-TASK

TASK-TEST-ALIGN8
variable DONE-PUB-WANT                \ the round's value, staged before the activation
variable DONE-PUB-CELL                \ the worker's payload
variable DONE-PUB-MISSES

\ The payload is a plain cell written with a plain store and read with a plain
\ load: only the release/acquire pair on the status cell carries it from the
\ worker to the owner. The owner never joins before it reads - a join would
\ order the payload by itself and prove nothing.
: DONE-PUB-WORK ( -- )
   DONE-PUB-WANT @ DONE-PUB-CELL ! ;

: DONE-PUB-ROUND ( n -- ) {: want:n :}
   0 DONE-PUB-CELL !
   want DONE-PUB-WANT !
   ['] DONE-PUB-WORK DONE-PUB-TASK TASK:ACTIVATE
   DONE-PUB-TASK APP-WAIT-DONE
   DONE-PUB-CELL @ want <> if 1 DONE-PUB-MISSES +! then
   DONE-PUB-TASK TASK:KILL ;

: TASK-TEST-DONE-PUBLISH ( -- )
   0 DONE-PUB-MISSES !
   ENTRY-RACE-ROUNDS 0 do i 1 + DONE-PUB-ROUND loop
   s" a body's write is visible to an owner that only polled DONE?" T-LABEL
   DONE-PUB-MISSES @ 0 T=
   NO-TASK-LIVE? TTRUE ;

TASK:MIN-STACK TASK:TASK CTX-BUSY

TASK-TEST-ALIGN8
variable CTX-GATE
variable CTX-BUSY-CTX

\ Declare these bare callback entries before the suite starts tasks; callback
\ declarations would make the same table entries and native entries in an FFI
\ consumer.
: TEST-DECLARE-ENTRIES ( -- ) CB-POOL 0 ?do i TASK:DECLARE-CALLBACK loop ;
TEST-DECLARE-ENTRIES

CB-POOL 1 - constant BIND-SLOT
CB-POOL 2 - constant BIND-SLOT-B

: CTX-BUSY-BODY ( -- )
   TASK:SELF-CONTEXT CTX-BUSY-CTX atomic!
   [: CTX-GATE atomic@ 0<> ;] TEST-WAIT:POLL ;

: TASK-TEST-CONTEXT-BINDS ( -- )
   s" CONTEXT-BIND of a running task's region from another task" T-LABEL
   [: CTX-BUSY-CTX atomic@ BIND-SLOT-B TASK:CONTEXT-BIND ;] E-TASK-STATE TTHROWSQ
   s" CONTEXT-BIND of a slot past the pool" T-LABEL
   [: TASK:SELF-CONTEXT CB-POOL TASK:CONTEXT-BIND ;] E-TASK-STATE TTHROWSQ
   s" CONTEXT-BIND of a slot below it" T-LABEL
   [: TASK:SELF-CONTEXT -1 TASK:CONTEXT-BIND ;] E-TASK-STATE TTHROWSQ
   s" CONTEXT-BIND of a number that is no context" T-LABEL
   [: 0 BIND-SLOT TASK:CONTEXT-BIND ;] E-TASK-STATE TTHROWSQ
   TASK:SELF-CONTEXT BIND-SLOT TASK:CONTEXT-BIND
   s" binding a slot to the context it names is a no-op" T-LABEL
   [: TASK:SELF-CONTEXT BIND-SLOT TASK:CONTEXT-BIND ;] catch 0 T=
   s" CONTEXT-BIND of a slot naming another context" T-LABEL
   [: TASK:CALLER-CONTEXT BIND-SLOT TASK:CONTEXT-BIND ;] E-TASK-STATE TTHROWSQ
   s" CONTEXT-UNBIND of a slot past the pool" T-LABEL
   [: CB-POOL TASK:CONTEXT-UNBIND ;] E-TASK-STATE TTHROWSQ
   BIND-SLOT TASK:CONTEXT-UNBIND ;

: TASK-TEST-CONTEXT ( -- )
   0 CTX-GATE atomic!
   0 CTX-BUSY-CTX atomic!
   ['] CTX-BUSY-BODY CTX-BUSY TASK:ACTIVATE
   [: CTX-BUSY-CTX atomic@ 0<> ;] TEST-WAIT:POLL
   TASK-TEST-CONTEXT-BINDS
   1 CTX-GATE atomic!
   CTX-BUSY TASK:KILL ;

HB-TARGET-LINUX? [if]
128 constant CPU-SET-BYTES            \ one cpu_set_t: CPU_SETSIZE 1024 bits
create CPU-SET-SAVED CPU-SET-BYTES allot
create CPU-SET-ONE CPU-SET-BYTES allot

PROCESS-SYMBOLS
FUNCTION: GET-CPU sched_getcpu ( -- i32 ) ;FUNCTION
FUNCTION: GET-AFFINITY sched_getaffinity ( n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SET-AFFINITY sched_setaffinity ( n n ^u8 -- i32 ) ;FUNCTION

: CPU-SET-CURRENT ( -- )
   CPU-SET-BYTES 0 ?do 0 CPU-SET-ONE i + c! loop
   GET-CPU {: cpu:n :}
   1 cpu 8 mod lshift >U8 CPU-SET-ONE cpu 8 / + c! ;

\ A thread starts with the affinity of the thread that starts it.
: ON-ONE-CPU ( [ -- ] -- )
   s" the case moves to one CPU and back" T-LABEL
   0 CPU-SET-BYTES CPU-SET-SAVED GET-AFFINITY 0 T=
   CPU-SET-CURRENT
   0 CPU-SET-BYTES CPU-SET-ONE SET-AFFINITY 0 T=
   [: 0 CPU-SET-BYTES CPU-SET-SAVED SET-AFFINITY 0 T= ;] finally ;
[then]
HB-TARGET-WINDOWS? [if]
16 constant AFFINITY-BYTES            \ the process's and the system's DWORD_PTR masks
TASK-TEST-ALIGN8
create AFFINITY-MASKS AFFINITY-BYTES allot

LIBRARY KERNEL32.dll
FUNCTION: SELF-PROCESS GetCurrentProcess ( -- n ) ;FUNCTION
FUNCTION: GET-PROCESS-AFFINITY GetProcessAffinityMask ( n ^u8 ^u8 -- i32 ) ;FUNCTION
FUNCTION: SET-PROCESS-AFFINITY SetProcessAffinityMask ( n n -- i32 ) ;FUNCTION

\ A new Windows thread takes the process's affinity, not the affinity of the
\ thread that starts it, so the whole process moves, to the lowest CPU its mask
\ allows, and back.
: ON-ONE-CPU ( [ -- ] -- )
   s" the case moves to one CPU and back" T-LABEL
   SELF-PROCESS AFFINITY-MASKS AFFINITY-MASKS CELL + GET-PROCESS-AFFINITY 0 T<>
   AFFINITY-MASKS CELL-VIEW @ {: saved:n :}
   SELF-PROCESS saved dup negate and SET-PROCESS-AFFINITY 0 T<>
   [: SELF-PROCESS saved SET-PROCESS-AFFINITY 0 T<> ;] finally ;
[then]
\ macOS has no affinity call, so the cases run unpinned there: they stay
\ correct, but do not test the preemption one CPU gives.
HB-TARGET-LINUX? HB-TARGET-WINDOWS? or 0= [if]
: ON-ONE-CPU ( [ -- ] -- )
   execute ;
[then]

\ WAKE posts after it reads the state and HALT after its CAS, so KILL can
\ release the task in between; neither may throw.
TASK:MIN-STACK TASK:TASK WAKE-RACE-TASK
TASK:MIN-STACK TASK:TASK WAKE-RACE-PEER
TASK:SEMAPHORE WAKE-RACE-GO           \ the peer's burst may start
TASK:SEMAPHORE WAKE-RACE-BACK         \ the peer's burst has ended
TASK:SEMAPHORE WAKE-RACE-END          \ the run may end

TASK-TEST-ALIGN8
variable WAKE-RACE-ODD                \ any WAKE or HALT throw
variable WAKE-RACE-WOKEN              \ WAITs that returned to a run not halted
variable WAKE-RACE-HALTED             \ runs the peer halted before their KILL
variable WAKE-RACE-POSTS              \ calls this round's burst has made
variable WAKE-RACE-OVER               \ 1 once this round's KILL returned

\ Half the rounds race each word. With the park released along with its run,
\ each of 40 runs of 2,000 rounds threw, WAKE's at least 3 times.
2000 constant WAKE-RACE-ROUNDS
100000 constant WAKE-RACE-BURST       \ the most calls a round makes
100000 constant WAKE-RACE-NAP-NS

: WAKE-RACE-COUNT ( n -- ) {: rc:n :}
   rc 0= if exit then
   1 WAKE-RACE-ODD atomic-add drop ;

: WAKE-RACE-WAKE ( -- )
   WAKE-RACE-TASK TASK:WAKE ;

: WAKE-RACE-HALT ( -- )
   WAKE-RACE-TASK TASK:HALT ;

: WAKE-RACE-POST ( [ -- ] -- ) {: post :}
   WAKE-RACE-BURST 0 ?do
      post catch WAKE-RACE-COUNT
      i 1 + WAKE-RACE-POSTS atomic!
      WAKE-RACE-OVER atomic@ 0<> if leave then
   loop ;

: WAKE-RACE-PEER-BODY ( -- )
   WAKE-RACE-ROUNDS 0 ?do
      WAKE-RACE-GO TASK:WAIT-SEM
      i 2 mod 0= if ['] WAKE-RACE-WAKE else ['] WAKE-RACE-HALT then
      WAKE-RACE-POST
      WAKE-RACE-BACK TASK:SIGNAL-SEM
   loop ;

\ The run outlives its first wake on a semaphore no peer posts, so a burst's
\ later posts wake nobody and the peer never leaves the CPU by itself.
: WAKE-RACE-BODY ( -- )
   TASK:WAIT
   TASK:HALTED? 0= if 1 WAKE-RACE-WOKEN +! then
   WAKE-RACE-END TASK:WAIT-SEM ;

: WAKE-RACE-STATE@ ( -- n )
   WAKE-RACE-TASK BYTE-VIEW TASK-ABI:STATUS-OFF + CELL-VIEW atomic@ ;

\ A release outlasts a thread's exit, so it fits in that gap only while the peer
\ is stopped there: on one CPU the nap's timer stops it anywhere in its burst.
: WAKE-RACE-NAP ( -- )
   begin
      mono-ns WAKE-RACE-NAP-NS + TASK:WAIT-UNTIL drop
      WAKE-RACE-POSTS atomic@ 0<>
   until ;

: WAKE-RACE-ROUND ( -- )
   0 WAKE-RACE-POSTS atomic!
   0 WAKE-RACE-OVER atomic!
   ['] WAKE-RACE-BODY WAKE-RACE-TASK TASK:ACTIVATE
   WAKE-RACE-GO TASK:SIGNAL-SEM
   WAKE-RACE-NAP
   WAKE-RACE-STATE@ TASK-ABI:HALT-REQ = if 1 WAKE-RACE-HALTED +! then
   WAKE-RACE-END TASK:SIGNAL-SEM
   WAKE-RACE-TASK TASK:KILL
   1 WAKE-RACE-OVER atomic!
   WAKE-RACE-BACK TASK:WAIT-SEM ;

: WAKE-RACE-RUN ( -- )
   ['] WAKE-RACE-PEER-BODY WAKE-RACE-PEER TASK:ACTIVATE
   WAKE-RACE-ROUNDS 0 ?do WAKE-RACE-ROUND loop
   WAKE-RACE-PEER TASK:KILL ;

: TASK-TEST-WAKE-RACE ( -- )
   0 WAKE-RACE-ODD atomic!
   0 WAKE-RACE-WOKEN !
   0 WAKE-RACE-HALTED !
   0 WAKE-RACE-GO TASK:SEMAPHORE-INIT
   0 WAKE-RACE-BACK TASK:SEMAPHORE-INIT
   0 WAKE-RACE-END TASK:SEMAPHORE-INIT
   [: WAKE-RACE-RUN ;] ON-ONE-CPU
   WAKE-RACE-GO TASK:SEMAPHORE-DESTROY
   WAKE-RACE-BACK TASK:SEMAPHORE-DESTROY
   WAKE-RACE-END TASK:SEMAPHORE-DESTROY
   s" no WAKE or HALT racing a KILL throws" T-LABEL
   WAKE-RACE-ODD atomic@ 0 T=
   s" the peer's WAKEs woke runs no HALT had reached" T-LABEL
   WAKE-RACE-WOKEN @ 0 <> TTRUE
   s" the peer's HALTs reached runs before their KILL" T-LABEL
   WAKE-RACE-HALTED @ 0 <> TTRUE
   s" the race leaves no task live" T-LABEL
   NO-TASK-LIVE? TTRUE ;

\ HALT's CAS over RUNNING comes before its posts, so the run its post wakes
\ reads the request, and a HALT that returns after the run is released wrote
\ nothing there: the task is EMPTY. A request written later would reject the
\ next ACTIVATE or be read by the next run's TASK:HALTED?.
TASK:MIN-STACK TASK:TASK HALT-RACE-TASK
TASK:MIN-STACK TASK:TASK HALT-RACE-PEER
TASK:SEMAPHORE HALT-RACE-GO           \ the peer may halt this round's run
TASK:SEMAPHORE HALT-RACE-BACK         \ the peer's HALT has returned

TASK-TEST-ALIGN8
variable HALT-RACE-STALE              \ released tasks a request reached
variable HALT-RACE-UNREAD             \ runs woken without their request read
variable HALT-RACE-QUIT               \ 1 once no round follows

50 constant HALT-RACE-ROUNDS
4000000 constant HALT-RACE-SPIN-NS    \ past the peer's time slice

\ On one CPU a peer that has spent its time slice loses the CPU, inside its
\ HALT, to the run that HALT's post wakes; with its slice left it keeps it.
: HALT-RACE-PEER-BODY ( -- )
   begin
      HALT-RACE-GO TASK:WAIT-SEM
      HALT-RACE-QUIT atomic@ 0=
   while
      mono-ns HALT-RACE-SPIN-NS + begin dup mono-ns > while repeat drop
      HALT-RACE-TASK TASK:HALT
      HALT-RACE-BACK TASK:SIGNAL-SEM
   repeat ;

\ Only the peer's HALT posts the run's park, which its start drained.
: HALT-RACE-BODY ( -- )
   TASK:WAIT
   TASK:HALTED? 0= if 1 HALT-RACE-UNREAD +! then ;

: HALT-RACE-STATE@ ( -- n )
   HALT-RACE-TASK BYTE-VIEW TASK-ABI:STATUS-OFF + CELL-VIEW atomic@ ;

\ The run reaches its WAIT before the peer halts it.
: HALT-RACE-ROUND ( -- )
   ['] HALT-RACE-BODY HALT-RACE-TASK TASK:ACTIVATE
   HALT-RACE-TASK TASK-PARKS
   HALT-RACE-GO TASK:SIGNAL-SEM
   HALT-RACE-TASK TASK:JOIN JOIN-DROP
   HALT-RACE-BACK TASK:WAIT-SEM
   HALT-RACE-STATE@ TASK-ABI:EMPTY <> if 1 HALT-RACE-STALE +! then ;

\ A request left on the released task rejects the next ACTIVATE, so the first
\ one ends the rounds.
: HALT-RACE-RUN ( -- )
   ['] HALT-RACE-PEER-BODY HALT-RACE-PEER TASK:ACTIVATE
   HALT-RACE-ROUNDS 0 ?do
      HALT-RACE-ROUND
      HALT-RACE-STALE @ 0<> if leave then
   loop
   1 HALT-RACE-QUIT atomic!
   HALT-RACE-GO TASK:SIGNAL-SEM
   HALT-RACE-PEER TASK:KILL ;

: TASK-TEST-HALT-RACE ( -- )
   0 HALT-RACE-STALE !
   0 HALT-RACE-UNREAD !
   0 HALT-RACE-QUIT atomic!
   0 HALT-RACE-GO TASK:SEMAPHORE-INIT
   0 HALT-RACE-BACK TASK:SEMAPHORE-INIT
   [: HALT-RACE-RUN ;] ON-ONE-CPU
   HALT-RACE-GO TASK:SEMAPHORE-DESTROY
   HALT-RACE-BACK TASK:SEMAPHORE-DESTROY
   s" no HALT that returned after the release left a request" T-LABEL
   HALT-RACE-STALE @ 0 T=
   s" every run the peer's HALT woke read its request" T-LABEL
   HALT-RACE-UNREAD @ 0 T=
   s" the race leaves no task live" T-LABEL
   NO-TASK-LIVE? TTRUE ;

\ CONTEXT-BIND moves the entry to BUSY before it reads it free, so a bind the
\ peer has in flight around the main task's cannot rename the binding that one
\ made: one of the two is rejected.
TASK:MIN-STACK TASK:TASK BIND-PAIR-PEER
TASK:SEMAPHORE BIND-PAIR-GO           \ the peer's burst may start
TASK:SEMAPHORE BIND-PAIR-BACK         \ the peer's burst has ended

TASK-TEST-ALIGN8
variable BIND-PAIR-RC                 \ the peer's last bind
variable BIND-PAIR-POSTS              \ binds this round's burst has made
variable BIND-PAIR-OVER               \ 1 once the main task's bind returned
variable BIND-PAIR-QUIT               \ 1 once no burst follows
variable BIND-PAIR-BOTH               \ rounds in which both binds succeeded
variable BIND-PAIR-PEER-WON
variable BIND-PAIR-MAIN-WON
variable BIND-PAIR-FAIL               \ the code that ended the peer's burst

1000 constant BIND-PAIR-ROUNDS
100000 constant BIND-PAIR-NAP-NS
\ A healthy round takes under 1 ms on Linux and about 16 ms, one timer tick,
\ on Windows: 1,000 rounds take about 0.2 s and 16 s.
10000000000 constant BIND-PAIR-BACK-NS \ 10 s

: BIND-PAIR-TRY ( -- n )
   [: TASK:SELF-CONTEXT BIND-SLOT TASK:CONTEXT-BIND ;] catch ;

\ The answer is stored before OVER is read and the slot freed only after it, so
\ a peer bind that won before the main task's still holds the slot.
: BIND-PAIR-STEP ( n -- bool ) {: posts:n :}
   BIND-PAIR-TRY {: rc:n :}
   rc BIND-PAIR-RC atomic!
   posts BIND-PAIR-POSTS atomic!
   BIND-PAIR-OVER atomic@ 0<> if true exit then
   rc 0= if BIND-SLOT TASK:CONTEXT-UNBIND then
   false ;

: BIND-PAIR-BURST-RUN ( -- )
   0 begin 1+ dup BIND-PAIR-STEP until drop ;

\ A throw ends the peer without its BACK; the code is kept for the main task.
: BIND-PAIR-BURST ( -- )
   ['] BIND-PAIR-BURST-RUN catch {: rc:n :}
   rc 0<> if rc BIND-PAIR-FAIL atomic! rc throw then ;

: BIND-PAIR-PEER-BODY ( -- )
   begin
      BIND-PAIR-GO TASK:WAIT-SEM
      BIND-PAIR-QUIT atomic@ 0=
   while
      BIND-PAIR-BURST
      BIND-PAIR-BACK TASK:SIGNAL-SEM
   repeat ;

\ On one CPU the nap's timer stops the peer anywhere in its burst, inside a
\ bind too, and it stays stopped through the main task's bind.
: BIND-PAIR-NAP ( -- )
   begin
      mono-ns BIND-PAIR-NAP-NS + TASK:WAIT-UNTIL drop
      BIND-PAIR-POSTS atomic@ 0<>
   until ;

\ The case fails naming the code the peer recorded, 0 when it did not throw.
: BIND-PAIR-LATE ( -- )
   SB-RESET s" the peer posts BACK within 10 s; its burst threw " SB-APPEND
   BIND-PAIR-FAIL atomic@ FMT:SB-INT
   SB$ T-LABEL false TTRUE ;

\ True once the peer posted BACK; false, failing the case, when it did not.
: BIND-PAIR-ROUND ( -- bool )
   0 BIND-PAIR-POSTS atomic!
   0 BIND-PAIR-OVER atomic!
   BIND-PAIR-GO TASK:SIGNAL-SEM
   BIND-PAIR-NAP
   BIND-PAIR-TRY {: m:n :}
   1 BIND-PAIR-OVER atomic!
   BIND-PAIR-BACK mono-ns BIND-PAIR-BACK-NS + TASK:WAIT-SEM-UNTIL 0= if
      BIND-PAIR-LATE false exit
   then
   BIND-PAIR-RC atomic@ {: p:n :}
   m 0= p 0= and if 1 BIND-PAIR-BOTH +! then
   m 0= p E-TASK-STATE = and if 1 BIND-PAIR-MAIN-WON +! then
   p 0= m E-TASK-STATE = and if 1 BIND-PAIR-PEER-WON +! then
   BIND-SLOT TASK:CONTEXT-UNBIND
   true ;

: BIND-PAIR-RUN ( -- )
   ['] BIND-PAIR-PEER-BODY BIND-PAIR-PEER TASK:ACTIVATE
   BIND-PAIR-ROUNDS 0 ?do BIND-PAIR-ROUND 0= if leave then loop
   1 BIND-PAIR-QUIT atomic!
   BIND-PAIR-GO TASK:SIGNAL-SEM
   BIND-PAIR-PEER TASK:KILL ;

: TASK-TEST-BIND-PAIR ( -- )
   0 BIND-PAIR-BOTH !
   0 BIND-PAIR-PEER-WON !
   0 BIND-PAIR-MAIN-WON !
   0 BIND-PAIR-FAIL atomic!
   0 BIND-PAIR-QUIT atomic!
   0 BIND-PAIR-GO TASK:SEMAPHORE-INIT
   0 BIND-PAIR-BACK TASK:SEMAPHORE-INIT
   [: BIND-PAIR-RUN ;] ON-ONE-CPU
   BIND-PAIR-GO TASK:SEMAPHORE-DESTROY
   BIND-PAIR-BACK TASK:SEMAPHORE-DESTROY
   s" two binds racing for one free slot never both succeed" T-LABEL
   BIND-PAIR-BOTH @ 0 T=
   s" every round one bind wins and one is rejected E-TASK-STATE" T-LABEL
   BIND-PAIR-ROUNDS BIND-PAIR-BOTH @ -
   BIND-PAIR-PEER-WON @ - BIND-PAIR-MAIN-WON @ - 0 T=
   s" each binder won rounds alone" T-LABEL
   BIND-PAIR-PEER-WON @ 0 <> BIND-PAIR-MAIN-WON @ 0 <> and TTRUE
   s" the race leaves no task live" T-LABEL
   NO-TASK-LIVE? TTRUE ;

\ A bind holds the entry BUSY while it reads the binding it then rejects, and
\ CONTEXT-UNBIND waits that out, so the task whose binding it is unbinds it
\ without fail. Two tasks bind the slot to their own region and unbind it after
\ each bind that won, unpinned, so on several CPUs one's bind and the other's
\ unbind meet on the entry. spec/ContextEntry.tla models the entry.
TASK:MIN-STACK TASK:TASK BIND-UNBIND-PEER

TASK-TEST-ALIGN8
variable BIND-UNBIND-READY            \ 1 once the peer runs
variable BIND-UNBIND-START            \ 1 once both may try
variable BIND-UNBIND-FAIL             \ the first code that ended the tries

100000 constant BIND-UNBIND-TRIES

: BIND-UNBIND-KEEP ( n -- ) {: rc:n :}
   0 rc BIND-UNBIND-FAIL atomic-cas drop ;

\ A bind rejected E-TASK-STATE lost to the other task; one that won is unbound
\ at once. Any other code, an unbind's rejection first, is kept. True when the
\ bind won.
: BIND-UNBIND-TRY ( -- bool )
   [: TASK:SELF-CONTEXT BIND-SLOT TASK:CONTEXT-BIND ;] catch {: rc:n :}
   rc E-TASK-STATE = if false exit then
   rc 0<> if rc BIND-UNBIND-KEEP false exit then
   [: BIND-SLOT TASK:CONTEXT-UNBIND ;] catch {: urc:n :}
   urc 0<> if urc BIND-UNBIND-KEEP then
   true ;

\ Tries until either task kept a code, or until BIND-UNBIND-TRIES are made and
\ one bind won; answers the binds that won. A bind is rejected only while the
\ other task holds the slot, and a task preempted holding it can outlast every
\ try the other makes, so a fixed count of tries can win none. A bind that
\ meets the slot free wins, and a task that ends its tries leaves it free, so
\ each task wins in the end; one that never does hangs, named by its WAIT line.
: BIND-UNBIND-RUN ( -- n )
   0 0
   begin {: won:n tries:n :}
      won tries
      BIND-UNBIND-FAIL atomic@ 0=
      tries BIND-UNBIND-TRIES < won 0= or and
   while
      BIND-UNBIND-TRY if swap 1+ swap then 1+
   repeat
   drop ;

: BIND-UNBIND-PEER-BODY ( -- )
   1 BIND-UNBIND-READY atomic!
   begin BIND-UNBIND-START atomic@ 0= while TASK:PAUSE repeat
   BIND-UNBIND-RUN TASK:RETURN ;

: TASK-TEST-BIND-UNBIND ( -- )
   0 BIND-UNBIND-READY atomic!
   0 BIND-UNBIND-START atomic!
   0 BIND-UNBIND-FAIL atomic!
   ['] BIND-UNBIND-PEER-BODY BIND-UNBIND-PEER TASK:ACTIVATE
   [: BIND-UNBIND-READY atomic@ 0<> ;] TEST-WAIT:POLL
   1 BIND-UNBIND-START atomic!
   BIND-UNBIND-RUN drop
   BIND-UNBIND-PEER TASK:JOIN JOIN-UNWRAP {: theirs:n threw:n :}
   \ Clears a binding main's rejected unbind left; the peer's ended with it.
   BIND-SLOT TASK:CONTEXT-UNBIND
   s" the peer's tries end without a throw (its code)" T-LABEL
   threw 0<> if theirs else 0 then 0 T=
   SB-RESET
   s" no unbind of a won binding is rejected; first code kept: "
   SB-APPEND BIND-UNBIND-FAIL atomic@ FMT:SB-INT
   SB$ T-LABEL
   BIND-UNBIND-FAIL atomic@ 0 T=
   s" the race leaves no task live" T-LABEL
   NO-TASK-LIVE? TTRUE ;

\ A task a worker activated counts in main's live count: with TWW-OUTER killed,
\ only that count keeps the rollback from lowering the code TWW-INNER is running.
: TASK-WORKER-ACTIVATES$ ( -- str )
   SB-RESET
   s" require src/lib/task.f" SB-APPEND TASK-LF
   s" require src/lib/test/wait.f" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK TWW-OUTER" SB-APPEND TASK-LF
   s" TASK:MIN-STACK TASK:TASK TWW-INNER" SB-APPEND TASK-LF
   s" variable TWW-N" SB-APPEND TASK-LF
   s" variable TWW-UP" SB-APPEND TASK-LF
   s" : TWW-WAIT ( -- ) [: TWW-UP atomic@ 0<> ;] TEST-WAIT:POLL ;" SB-APPEND TASK-LF
   S\" : TWW-TRY ( -- n ) [: s\" : TWW-SPIN ( -- ) begin 1 TWW-N +! TASK:PAUSE again ;" SB-APPEND
   s"  : TWW-START ( -- ) ['] TWW-SPIN TWW-INNER TASK:ACTIVATE 1 TWW-UP atomic! ;" SB-APPEND
   s"  ' TWW-START TWW-OUTER TASK:ACTIVATE TWW-WAIT TWW-OUTER TASK:KILL MISSING-WORD" SB-APPEND
   S\" \" evaluate-closed ;] catch ;" SB-APPEND TASK-LF
   s" : TWW-ADVANCE ( -- ) TWW-N atomic@ [: dup TWW-N atomic@ <> ;] TEST-WAIT:POLL drop ;" SB-APPEND TASK-LF
   S\" : TWW-GONE? ( -- bool ) [: s\" ' TWW-SPIN drop\" evaluate-closed ;] catch 0<> ;" SB-APPEND TASK-LF
   s" TWW-TRY 0<> TWW-ADVANCE TWW-GONE? and bool>n ." SB-APPEND TASK-LF
   s" : TWW-F1 ( n -- n ) 3 * 7 + 11 xor 13 and 5 lshift ;" SB-APPEND TASK-LF
   s" : TWW-F2 ( n -- n ) TWW-F1 TWW-F1 TWW-F1 1 + ;" SB-APPEND TASK-LF
   s" : TWW-F3 ( n n -- n ) + 2 * 9 - ;" SB-APPEND TASK-LF
   s" : TWW-F4 ( n -- n ) dup TWW-F2 TWW-F3 ;" SB-APPEND TASK-LF
   s" TWW-ADVANCE 5 TWW-F4 ." SB-APPEND TASK-LF
   SB$ ;

: TASK-TEST-WORKER-ACTIVATES ( -- )
   TASK-WORKER-ACTIVATES$ 0 TASK-RUN-EXITS {: outu:len erru:len :}
   TASK-OUT outu LEN>N >str S\" -1\n771\n" T$=
   TASK-ERR erru LEN>N >str s" error[E-UNDEFINED]: cannot find word `MISSING-WORD`" STR:CONTAINS? TTRUE ;

$30 constant NEW-N                   \ past one pool chunk of 42 records
300 constant NEW-ROUNDS
400 constant NEW-HOLD-N              \ tasks held at once, two AT-EXIT entries each
NEW-HOLD-N 2 * constant NEW-HELD-ENTRIES  \ run entries, past RUN-ENTRIES's first chunks
TASK:SEMAPHORE NEW-GATE
TASK:MIN-STACK TASK:TASK NEW-MAKER
NEW-HOLD-N TYPED-BUFFER NEW-TASKS ^n
NEW-HELD-ENTRIES TYPED-BUFFER NEW-RAN n
200 constant NEW-RACE-ROUNDS         \ enough for a racy TCB claim to fail nearly every run
20 constant NEW-RACE-N               \ tasks each racer holds per round
TASK:MIN-STACK TASK:TASK NEW-RACER-0
TASK:MIN-STACK TASK:TASK NEW-RACER-1
TASK:MIN-STACK TASK:TASK NEW-RACER-2
TASK:MIN-STACK TASK:TASK NEW-RACER-3

TASK-TEST-ALIGN8
variable NEW-UP
variable NEW-FAILED
variable NEW-DIRTY
variable NEW-CLEANED
variable NEW-STRAY

: NEW-WAIT ( [ -- bool ] -- ) TEST-WAIT:POLL ;

: NEW-UP-BODY ( -- )
   1 NEW-UP atomic-add drop
   NEW-GATE TASK:WAIT-SEM
   TASK:SELF-N TASK:RETURN ;

: NEW-INNER-BODY ( -- )
   9 TASK:RETURN ;

: NEW-MAKER-BODY ( -- )
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   ['] NEW-INNER-BODY t TASK:ACTIVATE
   t TASK:JOIN JOIN-UNWRAP drop
   t TASK:FREE
   TASK:RETURN ;

: TASK-TEST-NEW-LIVE ( -- )
   0 NEW-UP !
   0 NEW-GATE TASK:SEMAPHORE-INIT
   NEW-N 0 ?do
      TASK:MIN-STACK TASK:NEW dup i NEW-TASKS !
      ['] NEW-UP-BODY swap TASK:ACTIVATE
   loop
   [: NEW-UP atomic@ NEW-N = ;] NEW-WAIT
   s" TASK:NEW tasks run beside each other" T-LABEL
   NO-TASK-LIVE? TFALSE
   s" a task makes, joins and frees a TASK:NEW task while others run" T-LABEL
   ['] NEW-MAKER-BODY NEW-MAKER TASK:ACTIVATE
   NEW-MAKER TASK:JOIN 9 JOIN-OK=
   NEW-N 0 ?do NEW-GATE TASK:SIGNAL-SEM loop
   s" each TASK:NEW task answers its own TCB" T-LABEL
   NEW-N 0 ?do i NEW-TASKS @ TASK:JOIN i NEW-TASKS @ FFI:>CELL JOIN-OK= loop
   NEW-N 0 ?do i NEW-TASKS @ TASK:FREE loop
   s" giving the tasks back leaves no task live" T-LABEL
   NO-TASK-LIVE? TTRUE
   NEW-GATE TASK:SEMAPHORE-DESTROY ;

: NEW-SELF-BODY ( -- )
   TASK:SELF-N TASK:RETURN ;

: NEW-RACE-WRONG? ( n -- bool ) {: idx:n :}
   idx NEW-TASKS @ TASK:JOIN JOIN-UNWRAP {: v:n arm:n :}
   arm 0<> v idx NEW-TASKS @ FFI:>CELL <> or ;

: NEW-RACE-ROUND ( n -- n ) {: base:n :}
   NEW-RACE-N 0 ?do TASK:MIN-STACK TASK:NEW base i + NEW-TASKS ! loop
   NEW-RACE-N 0 ?do ['] NEW-SELF-BODY base i + NEW-TASKS @ TASK:ACTIVATE loop
   0 NEW-RACE-N 0 ?do base i + NEW-RACE-WRONG? if 1 + then loop
   NEW-RACE-N 0 ?do base i + NEW-TASKS @ TASK:FREE loop ;

: NEW-RACE-RUN ( n -- ) {: k:n :}
   0 NEW-RACE-ROUNDS 0 ?do k NEW-RACE-N * NEW-RACE-ROUND + loop
   TASK:RETURN ;

\ Racers take and give back records at once, so two TCB-TAKEs claiming one
\ record, a TASK:FREE handing out a record still in use or a TCB-GROW losing a
\ push shows as a task answering another's TCB, a rejected FREE or a hang.
: TASK-TEST-NEW-RACE ( -- )
   [: 0 NEW-RACE-RUN ;] NEW-RACER-0 TASK:ACTIVATE
   [: 1 NEW-RACE-RUN ;] NEW-RACER-1 TASK:ACTIVATE
   [: 2 NEW-RACE-RUN ;] NEW-RACER-2 TASK:ACTIVATE
   [: 3 NEW-RACE-RUN ;] NEW-RACER-3 TASK:ACTIVATE
   s" racers making and freeing tasks at once get only their own TCBs" T-LABEL
   NEW-RACER-0 TASK:JOIN 0 JOIN-OK=
   NEW-RACER-1 TASK:JOIN 0 JOIN-OK=
   NEW-RACER-2 TASK:JOIN 0 JOIN-OK=
   NEW-RACER-3 TASK:JOIN 0 JOIN-OK=
   s" the racers leave no task live" T-LABEL
   NO-TASK-LIVE? TTRUE ;

: NEW-CLEAN ( -- )
   1 NEW-CLEANED atomic-add drop ;

: NEW-ROUND ( n -- ) {: r:n :}
   TASK:MIN-STACK TASK:NEW {: t:^ :}
   t TASK:THROW@ 0 <> if 1 NEW-DIRTY +! then
   r 1 and 0= if ['] NEW-CLEAN t TASK:AT-EXIT then
   ['] TASK-THROW-WORK t TASK:ACTIVATE
   t TASK:JOIN JOIN-UNWRAP {: code:n arm:n :}
   arm 1 = code E-TASK-STATE = and if 1 NEW-FAILED +! then
   t TASK:FREE ;

: TASK-TEST-NEW-LOOP ( -- )
   0 NEW-FAILED !
   0 NEW-DIRTY !
   0 NEW-CLEANED !
   NEW-ROUNDS 0 ?do i NEW-ROUND loop
   s" every round's task ran and failed with its own code" T-LABEL
   NEW-FAILED @ NEW-ROUNDS T=
   s" no task TASK:NEW hands out keeps a throw code" T-LABEL
   NEW-DIRTY @ 0 T=
   s" a cleanup runs only for the rounds that registered it" T-LABEL
   NEW-CLEANED @ NEW-ROUNDS 2 / T= ;

: NEW-MARK-BODY ( -- )
   $5A TASK-USER-CELL !
   0 TASK:RETURN ;

: NEW-SLOT-BODY ( -- )
   TASK-USER-CELL @ TASK:RETURN ;

\ A record given back serves the next TASK:NEW at another stack size, and its
\ region reads as a fresh one: the slot its last task wrote is 0.
: TASK-TEST-NEW-REUSE ( -- )
   TASK:MIN-STACK TASK:NEW {: a:^ :}
   a FFI:>CELL {: first:n :}
   ['] NEW-MARK-BODY a TASK:ACTIVATE
   s" a TASK:NEW task that wrote its slot ends" T-LABEL
   a TASK:JOIN 0 JOIN-OK=
   a TASK:FREE
   TASK:MIN-STACK 16 * TASK:NEW {: b:^ :}
   s" TASK:NEW after TASK:FREE hands out the same record" T-LABEL
   b FFI:>CELL first T=
   ['] NEW-SLOT-BODY b TASK:ACTIVATE
   s" a reused record's task at another stack size reads its slot 0" T-LABEL
   b TASK:JOIN 0 JOIN-OK=
   b TASK:FREE ;

TASK:MIN-STACK 2 * constant DEEP-STACK
1024 constant DEEP-LEVELS            \ eight cells each: 64 KiB of data stack

\ Each level leaves eight cells under its call, so n levels hold 8n cells.
: STACK-DEEP ( n -- )
   dup 0= if drop exit then
   1 - dup dup dup dup dup dup dup dup RECURSE
   drop drop drop drop drop drop drop drop ;

\ The runs of touched pages OS-MEMORY:TOUCHED+ answers over the n bytes.
: TOUCHED-RUNS ( ^u8 n -- n ) {: at:^ len:n :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   at len v OS-MEMORY:TOUCHED+
   v VEC:COUNT 2 /
   v VEC:DELETE ;

: SPAN-TOUCHED ( ^u8 n -- n )
   TOUCHED-RUNS 0<> if 1 else 0 then ;

\ How many of the task's data, return and loop stacks hold a touched page.
: STACKS-TOUCHED ( ^n -- n ) {: tcb:^ :}
   tcb TASK-ABI:TCB.STACK @ tcb TASK-ABI:TCB.STACK-U @ SPAN-TOUCHED
   tcb TASK-ABI:TCB.RSTACK @ tcb TASK-ABI:TCB.RSTACK-U @ SPAN-TOUCHED +
   tcb TASK-ABI:TCB.LSTACK @ tcb TASK-ABI:TCB.LSTACK-U @ SPAN-TOUCHED + ;

\ Touches all three stacks: the data stack 64 KiB deep, the return stack by
\ >R, the loop stack by a nested ?DO.
: DEEP-BODY ( -- )
   DEEP-LEVELS STACK-DEEP
   7 >r r> drop
   2 0 ?do 2 0 ?do loop loop
   TASK:SELF STACKS-TOUCHED TASK:RETURN ;

\ A joined task's pooled record keeps its stacks mapped but gives back the
\ pages its run touched, and the next task on it runs as deep. TOUCHED+
\ answers which pages are touched only on Linux (OS-MEMORY): macOS answers
\ the whole range and Windows every committed page.
: TASK-TEST-STACK-CLEAR ( -- )
   DEEP-STACK TASK:NEW {: t:^ :}
   ['] DEEP-BODY t TASK:ACTIVATE
   t TASK:JOIN JOIN-UNWRAP {: seen:n arm:n :}
   s" a task 64 KiB deep touched its three stacks" T-LABEL
   arm 0 T=  seen 3 T=
   HB-TARGET-LINUX? if
      s" once joined, its pooled record's stacks hold no touched page" T-LABEL
      t STACKS-TOUCHED 0 T=
   then
   t TASK:FREE
   DEEP-STACK TASK:NEW {: u:^ :}
   s" the next task of that size gets the record" T-LABEL
   u FFI:>CELL t FFI:>CELL T=
   ['] DEEP-BODY u TASK:ACTIVATE
   s" and runs as deep on its three stacks" T-LABEL
   u TASK:JOIN JOIN-UNWRAP {: again:n arm2:n :}
   arm2 0 T=  again 3 T=
   u TASK:FREE ;

: NEW-SLOT-RAN ( n -- ) {: k:n :}
   TASK:SELF-N {: me:n :}
   NEW-HOLD-N 0 ?do
      i NEW-TASKS @ FFI:>CELL me = if 1 i 2 * k + NEW-RAN +! unloop exit then
   loop
   1 NEW-STRAY +! ;

: NEW-EXIT-A ( -- ) 0 NEW-SLOT-RAN ;
: NEW-EXIT-B ( -- ) 1 NEW-SLOT-RAN ;

\ The first cleanup is registered again after the second; the chain holds it, so
\ it takes no second entry.
: EXIT-HOLD-ROUND ( -- n )
   NEW-HELD-ENTRIES 0 ?do 0 i NEW-RAN ! loop
   0 NEW-STRAY !
   NEW-HOLD-N 0 ?do
      TASK:MIN-STACK TASK:NEW dup i NEW-TASKS !
      ['] NEW-EXIT-A over TASK:AT-EXIT
      ['] NEW-EXIT-B over TASK:AT-EXIT
      ['] NEW-EXIT-A swap TASK:AT-EXIT
   loop
   0
   NEW-HOLD-N 0 ?do
      ['] NEW-SELF-BODY i NEW-TASKS @ TASK:ACTIVATE
      i NEW-RACE-WRONG? if 1 + then
   loop
   NEW-HELD-ENTRIES 0 ?do i NEW-RAN @ 1 <> if 1 + then loop
   NEW-STRAY @ +
   NEW-HOLD-N 0 ?do i NEW-TASKS @ TASK:FREE loop ;

: TASK-TEST-EXIT-GROW ( -- )
   s" tasks holding many AT-EXIT entries run each cleanup once" T-LABEL
   EXIT-HOLD-ROUND 0 T=
   s" entries given back serve the next round" T-LABEL
   EXIT-HOLD-ROUND 0 T= ;

: NEW-HELD ( -- ^n )
   0 NEW-TASKS @ ;

: NEW-FREE-HELD ( -- )
   NEW-HELD TASK:FREE ;

: TASK-TEST-FREE-REJECTED ( -- )
   s" TASK:NEW below TASK:MIN-STACK" T-LABEL
   [: TASK:MIN-STACK 1 - TASK:NEW drop ;] E-TASK-SIZE TTHROWSQ
   TASK:MIN-STACK TASK:NEW 0 NEW-TASKS !
   NEW-HELD TASK:PREPARE
   s" TASK:FREE of a prepared task never activated" T-LABEL
   [: NEW-FREE-HELD ;] E-TASK-STATE TTHROWSQ
   s" a prepared task TASK:FREE rejected still runs" T-LABEL
   ['] NEW-SELF-BODY NEW-HELD TASK:ACTIVATE
   NEW-HELD TASK:JOIN NEW-HELD FFI:>CELL JOIN-OK=
   s" a prepared task TASK:FREE rejected is given back after its run" T-LABEL
   [: NEW-FREE-HELD ;] catch 0 T=
   0 NEW-GATE TASK:SEMAPHORE-INIT
   TASK:MIN-STACK TASK:NEW 0 NEW-TASKS !
   ['] NEW-UP-BODY NEW-HELD TASK:ACTIVATE
   s" TASK:FREE of a running task" T-LABEL
   [: NEW-FREE-HELD ;] E-TASK-STATE TTHROWSQ
   NEW-GATE TASK:SIGNAL-SEM
   [: NEW-HELD TASK:DONE? ;] NEW-WAIT
   s" TASK:FREE of a task that ended and was not joined" T-LABEL
   [: NEW-FREE-HELD ;] E-TASK-STATE TTHROWSQ
   NEW-HELD TASK:JOIN NEW-HELD FFI:>CELL JOIN-OK=
   NEW-FREE-HELD
   s" a second TASK:FREE" T-LABEL
   [: NEW-FREE-HELD ;] E-TASK-STATE TTHROWSQ
   s" TASK:FREE of a defined task" T-LABEL
   [: NEW-MAKER TASK:FREE ;] E-TASK-STATE TTHROWSQ
   s" TASK:FREE of the null TCB" T-LABEL
   [: TASK:SELF TASK:FREE ;] E-TASK-STATE TTHROWSQ
   NEW-GATE TASK:SEMAPHORE-DESTROY ;

HB-TARGET-LINUX? [if]
PROCESS-SYMBOLS
FUNCTION: EPOLL-WAIT-CALL epoll_wait ( n ^u8 n n -- i32 ) ;FUNCTION

\ epoll_event is 12 bytes on x86-64 (packed) and 16 on arm64; its u64 data
\ follows the u32 events at 4 or 8.
: EPOLL-DATA-OFF ( -- n )
   HB-TARGET-X86-64? if 4 else 8 then ;

variable QUEUE-A1
variable QUEUE-A2
variable QUEUE-B1
TASK:MIN-STACK TASK:TASK QUEUE-TASK-A
TASK:MIN-STACK TASK:TASK QUEUE-TASK-B

: QUEUE-A-WORK ( -- )
   TASK:QUEUE QUEUE-A1 !
   TASK:QUEUE QUEUE-A2 ! ;

: QUEUE-B-WORK ( -- )
   TASK:QUEUE QUEUE-B1 ! ;

: TASK-TEST-QUEUE-SAME ( -- )
   ['] QUEUE-A-WORK QUEUE-TASK-A TASK:ACTIVATE
   ['] QUEUE-B-WORK QUEUE-TASK-B TASK:ACTIVATE
   QUEUE-TASK-A APP-WAIT-DONE
   QUEUE-TASK-B APP-WAIT-DONE
   TASK:QUEUE {: main:n :}
   s" TASK:QUEUE answers one descriptor twice in a task" T-LABEL
   QUEUE-A1 @ QUEUE-A2 @ T=
   s" TASK:QUEUE answers one descriptor twice on the main thread" T-LABEL
   TASK:QUEUE main T=
   s" two tasks' queues differ" T-LABEL
   QUEUE-A1 @ QUEUE-B1 @ T<>
   s" a task's queue is not the main thread's" T-LABEL
   QUEUE-A1 @ main T<>
   QUEUE-TASK-A TASK:KILL
   QUEUE-TASK-B TASK:KILL ;

variable WAKE-READY
variable WAKE-RC
variable WAKE-DATA
create WAKE-EVENT 2 cells allot
TASK:MIN-STACK TASK:TASK WAKE-OWNER

: WAKE-OWNER-WORK ( -- )
   TASK:QUEUE {: q:n :}
   -1 WAKE-EVENT EPOLL-DATA-OFF + !
   1 WAKE-READY atomic!
   q WAKE-EVENT 1 1000 EPOLL-WAIT-CALL WAKE-RC !
   WAKE-EVENT EPOLL-DATA-OFF + @ WAKE-DATA ! ;

: TASK-TEST-QUEUE-WAKE ( -- )
   0 WAKE-READY !  -1 WAKE-RC !  -1 WAKE-DATA !
   TEST-WAIT:WAIT-BLOCKED {: blocked:n :}
   ['] WAKE-OWNER-WORK WAKE-OWNER TASK:ACTIVATE
   WAKE-READY 1 WAKE-OWNER TEST-WAIT:FOR-CELL
   blocked 1+ WAKE-OWNER TEST-WAIT:FOR-WAIT-BLOCKED
   WAKE-OWNER TASK:QUEUE-WAKE
   WAKE-OWNER APP-WAIT-DONE
   s" TASK:QUEUE-WAKE ends the owner's epoll_wait inside 1 s" T-LABEL
   WAKE-RC @ 1 T=
   s" the wake's event data is 0" T-LABEL
   WAKE-DATA @ 0 T=
   WAKE-OWNER TASK:KILL ;

variable HALT-Q-READY
variable HALT-Q-CLEAN
create HALT-Q-EVENT 2 cells allot
TASK:MIN-STACK TASK:TASK HALT-Q-TASK

\ Blocks with no timeout, so only a post to its queue ends a wait.
: HALT-Q-WAIT ( -- )
   TASK:QUEUE {: q:n :}
   1 HALT-Q-READY atomic!
   begin
      0 TASK:HALT-UNWIND
      q HALT-Q-EVENT 1 -1 EPOLL-WAIT-CALL drop
   again ;

: HALT-Q-CLEAN-UP ( -- )
   1 HALT-Q-CLEAN atomic! ;

: HALT-Q-BODY ( -- )
   [: HALT-Q-WAIT ;] [: HALT-Q-CLEAN-UP ;] finally ;

: TASK-TEST-QUEUE-HALT ( -- )
   0 HALT-Q-READY !  0 HALT-Q-CLEAN !
   TEST-WAIT:WAIT-BLOCKED {: blocked:n :}
   ['] HALT-Q-BODY HALT-Q-TASK TASK:ACTIVATE
   HALT-Q-READY 1 HALT-Q-TASK TEST-WAIT:FOR-CELL
   blocked 1+ HALT-Q-TASK TEST-WAIT:FOR-WAIT-BLOCKED
   HALT-Q-TASK TASK:HALT
   HALT-Q-TASK APP-WAIT-DONE
   s" TASK:HALT ends a wait on the task's queue and runs its finally" T-LABEL
   HALT-Q-CLEAN atomic@ 1 T=
   HALT-Q-TASK TASK:JOIN E-TASK-NO-RESULT JOIN-ERR= ;

variable FORK-Q-READY
variable FORK-Q-GO
variable FORK-Q-RC
create FORK-Q-EVENT 2 cells allot
TASK:MIN-STACK TASK:TASK FORK-Q-TASK

: FORK-Q-WORK ( -- )
   TASK:QUEUE {: q:n :}
   1 FORK-Q-READY atomic!
   [: FORK-Q-GO atomic@ 0<> ;] TEST-WAIT:POLL
   q FORK-Q-EVENT 1 0 EPOLL-WAIT-CALL FORK-Q-RC ! ;

: FORK-Q-CHILD ( -- )
   [: FORK-Q-TASK TASK:QUEUE-WAKE ;] catch 0<> if s" " 2 die then
   s" " 0 die ;

\ A forked child's wake of a record whose run is the parent's posts nothing.
: TASK-TEST-QUEUE-FORK ( -- )
   0 FORK-Q-READY !  0 FORK-Q-GO !  -1 FORK-Q-RC !
   ['] FORK-Q-WORK FORK-Q-TASK TASK:ACTIVATE
   FORK-Q-READY 1 FORK-Q-TASK TEST-WAIT:FOR-CELL
   PROC-FORK:CHECKED {: pid:pid :}
   pid PID>N 0= if FORK-Q-CHILD then
   s" a forked child's TASK:QUEUE-WAKE of a task record"
   s" " s" " pid PROCESS:WAIT PROCESS:STATUS>ENDING 0 T-ENDING-EXITED=
   1 FORK-Q-GO atomic!
   FORK-Q-TASK APP-WAIT-DONE
   s" a forked child's wake of a task record does not reach the parent's task"
   T-LABEL
   FORK-Q-RC @ 0 T=
   FORK-Q-TASK TASK:JOIN JOIN-DROP ;

100 constant CLOSE-Q-N
variable CLOSE-Q-FDS
CLOSE-Q-N TYPED-BUFFER CLOSE-Q-TASKS ^n

: CLOSE-Q-FD ( str -- )
   drop 1 CLOSE-Q-FDS +! ;

: CLOSE-Q-FD-COUNT ( -- n )
   0 CLOSE-Q-FDS !
   s" /proc/self/fd" [: CLOSE-Q-FD ;] FS-LIST:EACH
   CLOSE-Q-FDS @ ;

: CLOSE-Q-WORK ( -- )
   TASK:QUEUE drop ;

: CLOSE-Q-RUN ( n -- ) {: idx:n :}
   TASK:MIN-STACK TASK:NEW dup idx CLOSE-Q-TASKS !
   ['] CLOSE-Q-WORK over TASK:ACTIVATE
   TASK:JOIN JOIN-DROP ;

\ 100 kept records' joins close their queues; unclosed, 200 descriptors stay open.
: TASK-TEST-QUEUE-CLOSE ( -- )
   CLOSE-Q-FD-COUNT {: before:n :}
   CLOSE-Q-N 0 ?do i CLOSE-Q-RUN loop
   s" 100 joined runs that each opened a queue leave no descriptor" T-LABEL
   CLOSE-Q-FD-COUNT before T=
   CLOSE-Q-N 0 ?do i CLOSE-Q-TASKS @ TASK:FREE loop ;

: TASK-TEST-QUEUE ( -- )
   TASK-TEST-QUEUE-SAME
   TASK-TEST-QUEUE-WAKE
   TASK-TEST-QUEUE-HALT
   TASK-TEST-QUEUE-FORK
   TASK-TEST-QUEUE-CLOSE ;
[then]
HB-TARGET-LINUX? 0= [if]
: TASK-TEST-QUEUE ( -- ) ;
[then]

HB-TARGET-WINDOWS? 0= [if]
variable CHILD-CODE
variable CHILD-PID
TASK:MIN-STACK TASK:TASK CHILD-TASK

: CHILD-WORK ( -- )
   PROC-FORK:CHECKED PID>N {: pid:n :}
   pid 0<> if pid CHILD-PID ! exit then
   CHILD-CODE @ dup 0<> if throw then drop ;

\ A child of CHILD-TASK whose body throws code, or returns at 0, exits with status.
: CHILD-ENDS ( n n -- ) {: code:n status:n :}
   code CHILD-CODE !  0 CHILD-PID !
   ['] CHILD-WORK CHILD-TASK TASK:ACTIVATE
   CHILD-TASK TASK:JOIN JOIN-DROP
   s" a child a task forked ends as a program does" T-LABEL
   s" " s" " s" " CHILD-PID @ >PID PROCESS:WAIT PROCESS:STATUS>ENDING status T-ENDING-EXITED= ;

: TASK-TEST-CHILD-END ( -- )
   0 0 CHILD-ENDS
   7 7 CHILD-ENDS
   E-TASK-NO-RESULT EXIT-STATUS:UNCAUGHT CHILD-ENDS ;
[then]
HB-TARGET-WINDOWS? [if]
: TASK-TEST-CHILD-END ( -- ) ;
[then]

: TASK-TEST-RUN ( -- )
   T-RESET
   TASK-TEST-CALLBACK-TYPES
   TASK-TEST-THROW-TYPES
   TASK-TEST-SEM-TYPES
   TASK-TEST-TRY-WAIT-TYPES
   TASK-TEST-JOIN-TYPES
   0 TASK-COUNT !
   0 TASK-READY-A !
   0 TASK-READY-B !
   0 TASK-SELF-A !
   0 TASK-SELF-B !
   99 TASK-USER-CELL !
   99 1 TASK-USER-CELLS !
   TASK-LOCK TASK:FACILITY-INIT
   TASK-TEST-FACILITY-SWIFT
   ['] TASK-WORK-A WORKER-A TASK:ACTIVATE
   ['] TASK-WORK-B WORKER-B TASK:ACTIVATE
   TASK-READY-A 1 WORKER-A TEST-WAIT:FOR-CELL
   TASK-READY-B 1 WORKER-B TEST-WAIT:FOR-CELL
   TASK-USER-CELL @ 99 T=
   WORKER-A TASK-USER-CELL TASK:HIS @ 11 T=
   WORKER-B TASK-USER-CELL TASK:HIS @ 22 T=
   1 TASK-USER-CELLS @ 99 T=
   WORKER-A 1 TASK-USER-CELLS TASK:HIS @ 11 T=
   WORKER-B 1 TASK-USER-CELLS TASK:HIS @ 22 T=
   WORKER-A TASK-USER-TEXT TASK:HIS @ 1 >str s" a" T$=
   WORKER-B TASK-USER-TEXT TASK:HIS @ 1 >str s" b" T$=
   WORKER-A TASK-USER-PAIR TASK:HIS TASK-PAIR-FIRST @ 11 T=
   WORKER-A TASK-USER-PAIR TASK:HIS TASK-PAIR-SECOND @ 12 T=
   WORKER-B TASK-USER-PAIR TASK:HIS TASK-PAIR-FIRST @ 22 T=
   WORKER-B TASK-USER-PAIR TASK:HIS TASK-PAIR-SECOND @ 23 T=
   TASK-SELF-A @ WORKER-A FFI:>CELL T=
   TASK-SELF-B @ WORKER-B FFI:>CELL T=
   WORKER-A TASK:KILL
   WORKER-B TASK:KILL
   TASK-COUNT @ 2 T=
   ['] TASK-PAUSER WORKER-A TASK:ACTIVATE
   WORKER-A TASK:HALT
   WORKER-A TASK:KILL
   WORKER-A TASK:DONE? TFALSE
   TASK-TEST-MAIN-COMPILES
   TASK-TEST-TASK-COMPILES
   TASK-TEST-FRAMED-COMPILES
   TASK-TEST-SIGNAL-PAST-MAX
   TASK-TEST-TASK-CREATES
   TASK-TEST-TASK-ALLOTS
   TASK-TEST-TYPES-WL
   TASK-TEST-ROLLBACK-LIVE
   TASK-TEST-SCOPED-LIVE
   TASK-TEST-APP-SOAK
   TASK-TEST-USER-SLOTS
   TASK-TEST-ROLLBACK-SLOT
   TASK-TEST-USER-REEXPORT
   TASK-TEST-BUILDERS
   TASK-TEST-WORKER-DIE
   TASK-TEST-WORKER-THROW
   TASK-TEST-THROW-CLEARED
   TASK-TEST-SEM-PIPE
   TASK-TEST-SEM-COUNT
   TASK-TEST-SEM-NEGATIVE
   TASK-TEST-SEM-POOL
   TASK-TEST-SEM-POOL-USE
   TASK-TEST-JOIN-VALUE
   TASK-TEST-ACTIVATE-WITH
   TASK-TEST-JOIN-THROW
   TASK-TEST-JOIN-TEXT
   TASK-TEST-JOIN-SILENT
   TASK-TEST-JOIN-CLEANUP
   TASK-TEST-JOIN-CLEANUP-THROWS
   TASK-TEST-EXIT-CHAIN
   TASK-TEST-EXIT-SAME
   TASK-TEST-EXIT-CHAIN-THROWS
   TASK-TEST-EXIT-NESTED
   TASK-TEST-EXIT-REDO
   TASK-TEST-EXIT-TWICE
   TASK-TEST-EXIT-MIXED
   TASK-TEST-EXIT-BOTH
   TASK-TEST-HALTED
   TASK-TEST-HALT-DUE
   TASK-TEST-JOIN-HALTED
   TASK-TEST-HALT-CLEANUP-THROWS
   TASK-TEST-HALT-UNWIND-KEPT
   TASK-TEST-HALT-IN-CLEANUP
   TASK-TEST-HALT-SWALLOWED
   TASK-TEST-EXIT-HALT
   TASK-TEST-HALT-REQUESTED
   TASK-TEST-JOIN-REJECTED
   TASK-TEST-KILL-JOINED
   TASK-TEST-KILL-TWICE
   TASK-TEST-KILL-SELF
   TASK-TEST-SPIN-CPU
   TASK-TEST-SLEEP-MAIN
   TASK-TEST-SLEEP-WORKER
   TASK-TEST-SLEEP-EDGES
   TASK-TEST-SLEEP-CONCURRENT
   TASK-TEST-SLEEP-KILL
   TASK-TEST-STOP-TYPES
   TASK-TEST-STOP-PIPE
   TASK-TEST-STOP-EARLY
   TASK-TEST-STOP-MANY
   TASK-TEST-STOP-HALT
   TASK-TEST-STOP-MAIN
   TASK-TEST-STOP-MAIN-FIRST
   TASK-TEST-STOP-NO-HINT
   TASK-TEST-STOP-FOR-MAIN
   TASK-TEST-STOP-FOR-EDGE
   TASK-TEST-STOP-FOR-HALT
   TASK-TEST-STOP-FOR-STOPPED
   TASK-TEST-SEM-UNTIL
   TASK-TEST-KILL-ENDED
   TASK-TEST-HALT-ENDED
   TASK-TEST-HALT-IDLE
   TASK-TEST-KILL-RACE
   TASK-TEST-ENTRY-RACE
   TASK-TEST-ENTRY-RELEASE
   TASK-TEST-DONE-PUBLISH
   TASK-TEST-CONTEXT
   TASK-TEST-WAKE-RACE
   TASK-TEST-HALT-RACE
   TASK-TEST-BIND-PAIR
   TASK-TEST-BIND-UNBIND
   TASK-TEST-NEW-LIVE
   TASK-TEST-NEW-RACE
   TASK-TEST-NEW-LOOP
   TASK-TEST-NEW-REUSE
   TASK-TEST-STACK-CLEAR
   TASK-TEST-EXIT-GROW
   TASK-TEST-FREE-REJECTED
   TASK-TEST-QUEUE
   TASK-TEST-CHILD-END
   TASK-TEST-WORKER-ACTIVATES
   T-REPORT ;

TASK-TEST-RUN

;package
