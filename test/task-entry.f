\ Starting and restarting workers must not append process code to the image.
require src/lib/test/assert.f
require src/lib/task.f
require src/lib/test/wait.f

package TASK-ENTRY-TEST
private

TASK:MIN-STACK TASK:TASK WORKER
variable CALLS

: STEP ( -- ) 1 CALLS atomic-add drop ;

: RUN-STABLE ( -- )
   cp@ {: before:n :}
   ['] STEP WORKER TASK:ACTIVATE
   [: WORKER TASK:DONE? ;] TEST-WAIT:POLL
   WORKER TASK:KILL
   cp@ before T= ;

: RUN ( -- )
   T-RESET
   s" : RAW-TASK-ENTRY ( -- n ) task-entry ;" CHECK-QUIET-CANDIDATE! 0 T=
   0 CALLS atomic!
   RUN-STABLE
   RUN-STABLE
   RUN-STABLE
   CALLS atomic@ 3 T=
   T-REPORT ;

RUN
;package
