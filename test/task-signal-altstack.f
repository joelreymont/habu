\ task-signal-altstack.f - a runtime alternate signal stack belongs to each
\ Habu OS thread, and profiler arming must keep that thread's stack installed.
\ The x86-64 task entry registers its own band below the task's pushes, so a
\ worker answers a signal stack other than its creator's. The worker's failure
\ exits the process by name before its creator can join.
require src/core/exit-status.f
require src/lib/test/suite.f
require src/lib/task.f
require src/lib/ffi-abi.f
require src/habu/stack-abi.f
require src/habu/profiler.f
require src/lib/adt/result.f

package TASK-ALT-TEST

24 constant SS-BYTES
STACK-ABI:SIGNAL-BYTES constant SS-SIZE
2 constant SS-DISABLE

create SS-ROW SS-BYTES allot
variable SS-BEFORE
variable SS-MAIN

PROCESS-SYMBOLS
FUNCTION: SIGALTSTACK-CALL sigaltstack ( ^u8 ^u8 -- i32 )
;FUNCTION

: READ-SS ( -- )
   NULL-PTR SS-ROW SIGALTSTACK-CALL 0 <> if
      s" task-altstack: cannot query signal stack" EXIT-STATUS:SYSTEM die
   then ;

: CHECK-SS ( -- )
   READ-SS
   SS-ROW CELL-VIEW @ 0= if
      s" task-altstack: no signal stack" EXIT-STATUS:FAILURE die
   then
   SS-ROW CELL + CELL-VIEW @ SS-DISABLE and 0 <> if
      s" task-altstack: disabled signal stack" EXIT-STATUS:FAILURE die
   then
   SS-ROW 2 CELL * + CELL-VIEW @ SS-SIZE <> if
      s" task-altstack: wrong signal stack size" EXIT-STATUS:FAILURE die
   then ;

: CHECK-PROF ( -- )
   CHECK-SS
   SS-ROW CELL-VIEW @ SS-BEFORE !
   0 prof-on
   CHECK-SS
   prof-off
   SS-ROW CELL-VIEW @ SS-BEFORE @ <> if
      s" task-altstack: profiler replaced signal stack" EXIT-STATUS:FAILURE die
   then ;

TASK:MIN-STACK TASK:TASK WORKER

: CHECK-WORKER ( -- )
   CHECK-SS
   SS-ROW CELL-VIEW @ SS-MAIN @ = if
      s" task-altstack: worker shares its creator's signal stack" EXIT-STATUS:FAILURE die
   then
   CHECK-PROF
   0 TASK:RETURN ;

: RUN ( -- )
   HB-TARGET-LINUX? HB-TARGET-X86-64? and if
      READ-SS  SS-ROW CELL-VIEW @ SS-MAIN !
      ['] CHECK-WORKER WORKER TASK:ACTIVATE
      WORKER TASK:JOIN MATCH result
         ok OF drop ENDOF
         err OF drop s" task-altstack: worker failed" EXIT-STATUS:FAILURE die ENDOF
      ;MATCH
      CHECK-PROF
   then
   s" test: ok" type cr ;

RUN
;package
