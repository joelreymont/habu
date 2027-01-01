\ capture-stop-child.f - a program that answers SIGTERM from inside a capture,
\ as PROCESS:STOP's comment says: it captures test/check-signal-subject.f with
\ no deadline, and its answer ends the capture's tree and dies of the signal.

require src/lib/engine-candidate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/signal.f
require src/lib/time.f

package CAPTURE-STOP-CHILD

64 constant CAP

create OUT-BUF CAP allot
create ERR-BUF CAP allot

: DIE ( n -- ) {: sig:n :}
   PROCESS:KILL-CAPTURE
   s" capture-stop-child: signal" sig SIGNAL:DIE-OF ;

: ANSWER ( -- )
   SIGNAL:TAKE MATCH SIGNAL:signal-result
      signal OF DIE ENDOF
      timeout OF ENDOF
   ;MATCH ;

: CATCH-TERM ( -- )
   SIGNAL:INIT
   SIGNAL:SIGTERM SIGNAL:CATCH
   SIGNAL:FD FD>N PROCESS:STOP-FD !
   [: ANSWER ;] is PROCESS:STOP ;

public

: MAIN ( -- )
   CATCH-TERM
   \ With no child yet it kills nothing: a kill of pid 0 is this process's group.
   PROCESS:KILL-CAPTURE
   PROC-ARGV-ENV-RESET
   s" --load" PROC-ARGV+
   s" test/check-signal-subject.f" PROC-ARGV+
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$ OUT-BUF CAP >LEN ERR-BUF CAP >LEN
   TIME:FOREVER RUN-ARGV-ENV-CAPTURE-OUTCOME drop 2drop ;

;package

CAPTURE-STOP-CHILD:MAIN
