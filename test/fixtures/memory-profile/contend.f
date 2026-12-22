\ Eight tasks under `hb --memory-profile` each take and free a heap block in a
\ loop, every event under the profile's one lock. test/memory-profile.f runs it
\ pinned to one CPU.
require src/lib/memory.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/task.f
require src/lib/adt/result.f

package MEMORY-PROFILE-CONTEND
private

8 constant TASKS
1000 constant ROUNDS
TASKS TYPED-BUFFER WORKERS ^n

: CHURN ( -- )
   ROUNDS 0 ?do HEAP:ALLOCATOR dup 64 ALLOC:BYTES drop ALLOC:FREE loop
   0 TASK:RETURN ;

public

\ Ends 0 once every task has churned, else 1.
: RUN ( -- )
   TASKS 0 ?do TASK:MIN-STACK TASK:NEW i WORKERS ! loop
   TASKS 0 ?do ['] CHURN i WORKERS @ TASK:ACTIVATE loop
   0 TASKS 0 ?do
      i WORKERS @ TASK:JOIN MATCH result
         ok OF drop ENDOF
         err OF drop 1+ ENDOF
      ;MATCH
   loop
   TASKS 0 ?do i WORKERS @ TASK:FREE loop
   0<> if s" contend: a task failed" 1 die then ;

;package
MEMORY-PROFILE-CONTEND:RUN
