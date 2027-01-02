\ A failed REPL line rolls back at the tty line boundary, not through
\ evaluate-closed's separate recovery: it empties the stack and leaves the
\ code region unwritable. A 64 KiB line runs whole and is recalled.
require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/pty-harness.f
require src/lib/engine-candidate.f
require src/lib/test/ending.f

package REPL-LINE-ROLLBACK
using PTY-HARNESS

TYPED-VARIABLE LONG ^VEC:vector<u8>

\ `1`, 16383 times ` 1 +` and ` .`: 65535 bytes that print 16384.
: LONG-LINE ( -- str )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   v LONG !
   s" 1" v VEC:APPEND
   16383 0 ?do s"  1 +" v VEC:APPEND loop
   s"  ." v VEC:APPEND
   v VEC:BYTES ;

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

\ A line typed as a terminal pastes it, reading the echo of each 4 KiB before
\ the next: a pty holds about 20 KB of unread echo, past which the child's
\ echo and a whole-line write block each other.
: PASTE ( str -- ) {: line:str :}
   line STR:LEN 0 ?do
      line STR:DATA i +  line STR:LEN i - 4096 min  >str {: part:str :}
      BUF-CLEAR part SEND part WAIT-FOR TTRUE
   4096 +loop
   s" " STEP ;

\ The up arrow n times, then the line it recalled entered.
: RECALL ( n -- )
   BUF-CLEAR
   0 ?do 27 SEND-BYTE 91 SEND-BYTE 65 SEND-BYTE loop
   s" " SEND-LINE WAIT-ANSWER TTRUE ;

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
   s" a failed definition's recovery leaves the code region unwritable" T-LABEL
   BUF-CLEAR s" TRUSTED: RLR-POKE ( -- ) 0 CODE:START ! ; RLR-POKE" SEND-LINE
   s" error[E-MEMORY-FAULT]" s" = address:" WAIT-AFTER TTRUE
   s" = address:" PROMPT-AFTER
   s" : DROPPED ( -- n ) 7 ;" STEP
   s" DROPPED ." STEP
   s" 7" IN-BUF? TTRUE
   s" require src/lib/task.f" STEP
   s" TASK:MIN-STACK TASK:TASK W" STEP
   s" TASK:+USER PA n" STEP
   \ Two cells a line left stay for the next line, until a line fails.
   s" 5 6" STEP
   BUF-CLEAR s" TASK:+USER PB n NOSUCH-WORD" SEND-LINE
   s" error[E-UNDEFINED]" s" `NOSUCH-WORD`" WAIT-AFTER TTRUE
   s" `NOSUCH-WORD`" PROMPT-AFTER
   s" a failed line empties the stack the lines before it left" T-LABEL
   s" depth 1 + 7 * ." STEP
   S\" \r\n7\r\n" IN-BUF? TTRUE
   s" create JUNK 111 , 222 , 333 , 444 , 555 ," STEP
   s" TASK:+USER PC n" STEP
   S\" : SLOT-NEXT? ( -- ) W PA TASK:HIS W PC TASK:HIS - 2 cells - 0= if .\" slot-next-pass\" then ;"
   STEP
   s" SLOT-NEXT?" STEP
   s" slot-next-pass" IN-BUF? TTRUE
   STOP ;

\ A line of 64 KiB runs whole once and is recalled whole.
: LONG-CASE ( -- )
   ENGINE-CANDIDATE:PATH$ SPAWN-ON-PTY PROMPT
   s" 7 7 * ." STEP
   s" a line of 65535 bytes runs whole once" T-LABEL
   LONG-LINE {: line:str :}
   line STR:LEN 65535 T=
   line PASTE
   BUF$ s" 16384" STR:COUNT-SUB 1 T=
   16 0 ?do s" 0 drop" STEP loop
   s" seventeen up arrows recall the line of 65535 bytes whole" T-LABEL
   17 RECALL
   BUF$ s" 16384" STR:COUNT-SUB 1 T=
   s" nineteen up arrows recall the first of nineteen lines" T-LABEL
   19 RECALL
   S\" \r\n49\r\n" IN-BUF? TTRUE
   STOP
   LONG @ VEC:DELETE ;

: RUN ( -- )
   T-RESET
   FAILED-LINE-CASE
   LONG-CASE
   T-REPORT ;
RUN
;using
;package
