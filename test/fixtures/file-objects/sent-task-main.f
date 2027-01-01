\ The three ways a rejection reaches the descriptor count independently,
\ including the task's region. One real build observes all three before
\ deciding that its top-level action has sent rejections.
require src/lib/task.f
require src/lib/test/wait.f

package FILE-OBJECTS-SENT
TASK:MIN-STACK TASK:TASK SENDER
: SEND ( -- ) s" E-SENT-TASK" REJECTION:OPEN  s" a task sent it" REJECTION:EMIT-STR  REJECTION:KEEP ;
: GO ( -- ) [: SEND ;] SENDER TASK:ACTIVATE
   [: SENDER TASK:DONE? ;] TEST-WAIT:POLL  SENDER TASK:KILL ;
: UNCAUGHT ( -- ) [: 12345 throw ;] catch {: rc:n :} rc 0<> if rc ERROR:UNCAUGHT then ;
: RELEASED ( -- )
   REJECTION:CAPTURE
   s" E-SENT-RELEASE" REJECTION:OPEN  s" released" REJECTION:EMIT-STR  REJECTION:KEEP
   REJECTION:RELEASE ;
: ONCE ( [ -- ] -- ) {: q :}
   REJECTION:SENT {: old:n :}
   q execute
   REJECTION:SENT old 1+ <> if 12346 throw then ;
public
: RUN ( -- ) ['] GO ONCE ['] UNCAUGHT ONCE ['] RELEASED ONCE ;
;package
FILE-OBJECTS-SENT:RUN
: MAIN ( -- ) ;
