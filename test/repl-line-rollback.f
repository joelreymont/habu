\ A failed REPL line rolls back at the tty line boundary, not through
\ evaluate-closed's separate recovery.
require src/lib/test/assert.f
require src/lib/pty-harness.f
require src/lib/engine-candidate.f
require src/lib/test/ending.f

package REPL-LINE-ROLLBACK
using PTY-HARNESS

\ The first prompt of a fresh child is the only one a plain wait may take: after
\ a line the editor has already echoed "🐍> " ahead of the answer, so the
\ prompt that proves the child holds the terminal raw again is the one AFTER
\ the answer. ^D sent on the echoed prompt lands
\ in the cooked window and is read as a NUL, never as the end of file STOP means.
: PROMPT ( -- ) s" 🐍> " WAIT-FOR TTRUE ;
: PROMPT-AFTER ( str -- ) s" 🐍> " WAIT-AFTER TTRUE ;
: STEP ( str -- )
   BUF-CLEAR SEND-LINE WAIT-ANSWER TTRUE ;
\ The terminal carries both of the child's streams, so BUF$ is its stdout and
\ there is no stderr apart from it.
: STOP ( -- )
   4 SEND-BYTE
   REAP {: oc :}
   ENGINE-CANDIDATE:PATH$ BUF$ s" " oc 0 T-ENDING-EXITED=
   CLOSE-MASTER ;

\ A failed line's definition loses its name, which can be defined again, and
\ the variable it claimed stays claimed: the next one lies two cells below PA.
: FAILED-LINE-CASE ( -- )
   ENGINE-CANDIDATE:PATH$ SPAWN-ON-PTY PROMPT
   \ The first line fails inside a definition it opened, so the recovery
   \ starts with the code region writable.
   s" TRUSTED: SINK ( -- ) drop ; immediate" STEP
   BUF-CLEAR s" : DROPPED ( -- n n ) 1 2 ; : UNDER ( -- ) SINK ;" SEND-LINE
   s" error[E-UNDERFLOW]" s" `SINK`" WAIT-AFTER TTRUE
   s" `SINK`" PROMPT-AFTER
   s" : DROPPED ( -- n ) 7 ;" STEP
   s" DROPPED ." STEP
   s" 7" IN-BUF? TTRUE
   s" require src/lib/task.f" STEP
   s" TASK:MIN-STACK TASK:TASK W" STEP
   s" TASK:+USER PA n" STEP
   BUF-CLEAR s" TASK:+USER PB n NOSUCH-WORD" SEND-LINE
   s" error[E-UNDEFINED]" s" `NOSUCH-WORD`" WAIT-AFTER TTRUE
   s" `NOSUCH-WORD`" PROMPT-AFTER
   s" create JUNK 111 , 222 , 333 , 444 , 555 ," STEP
   s" TASK:+USER PC n" STEP
   S\" : SLOT-NEXT? ( -- ) W PA TASK:HIS W PC TASK:HIS - 2 cells - 0= if .\" slot-next-pass\" then ;"
   STEP
   s" SLOT-NEXT?" STEP
   s" slot-next-pass" IN-BUF? TTRUE
   STOP ;

: RUN ( -- )
   T-RESET
   FAILED-LINE-CASE
   T-REPORT ;
RUN
;using
;package
