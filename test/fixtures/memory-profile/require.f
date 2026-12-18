\ Under `hb --memory-profile`: a task started before main requires require-a.f
\ first sees a word, then main requires require-b.f, which requires
\ require-a.f and calls its word. The run ends 0, as it does without the flag.
\ test/memory-profile.f runs it.
require src/lib/task.f
require src/lib/adt/result.f

package MEMORY-PROFILE-REQUIRE
private

TASK:SEMAPHORE GO       \ main has required require-a.f
TASK:SEMAPHORE SEEN     \ the task has taken through SIGHTED
TASK:MIN-STACK TASK:TASK SIGHTER

\ A word the profiler first sees on the task.
: SIGHTED ( -- ) 4096 map-anon drop drop ;

: SIGHT ( -- ) GO TASK:WAIT-SEM  SIGHTED  SEEN TASK:SIGNAL-SEM ;

public

: START ( -- )
   0 GO TASK:SEMAPHORE-INIT  0 SEEN TASK:SEMAPHORE-INIT
   ['] SIGHT SIGHTER TASK:ACTIVATE ;

\ Returns once the task has taken through SIGHTED.
: SIGHT-SEEN ( -- ) GO TASK:SIGNAL-SEM  SEEN TASK:WAIT-SEM ;

: END ( -- )
   SIGHTER TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF drop ENDOF
   ;MATCH
   GO TASK:SEMAPHORE-DESTROY  SEEN TASK:SEMAPHORE-DESTROY ;

;package
MEMORY-PROFILE-REQUIRE:START
require test/fixtures/memory-profile/require-a.f
MEMORY-PROFILE-REQUIRE:SIGHT-SEEN
require test/fixtures/memory-profile/require-b.f
MEMORY-PROFILE-REQUIRE:END
