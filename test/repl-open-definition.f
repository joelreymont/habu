\ A definition held open across tty lines. The line reader is compiled code
\ that runs between the lines, and the open definition holds the compile
\ loop's bands RW; its end of input is a rejection, rc 70, since no input
\ remains for the REPL to recover into. An output that takes no byte ends the
\ session with the throw's record and the terminal's mode as it was.
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/process.f
require src/lib/pty-harness.f
require src/lib/engine-candidate.f
require src/lib/fs.f
require src/lib/os-file.f

package REPL-OPEN-DEF-TEST
using PTY-HARNESS

\ Only the prompt after an answer shows the child reading raw again, so a step
\ waits for that one and ^D goes only after a step that saw it.
: STEP ( str -- bool )
   BUF-CLEAR SEND-LINE WAIT-ANSWER ;

: OPEN ( -- bool )
   ENGINE-CANDIDATE:PATH$ SPAWN-ON-PTY
   s" 🐍> " WAIT-FOR ;

\ Reap the child and assert it exited with code want. The terminal carries both
\ streams, and its buffer holds what the reap drained; a signal fails the case.
: EXIT= ( n -- )
   {: want:n :}
   REAP {: oc :}
   ENGINE-CANDIDATE:PATH$ BUF$ s" " oc want T-ENDING-EXITED=
   CLOSE-MASTER ;

\ The body of the definition SPAN-CASE opened, on its own line, defines a
\ word that runs.
: SPAN-LINES ( -- )
   s" 4321 ;" STEP TTRUE
   s" SPAN-X ." STEP TTRUE
   s" 4321" IN-BUF? TTRUE ;

\ A branch opened on one line resolves on the next.
: BRANCH-LINES ( -- )
   s" : SPAN-W ( n -- n )" STEP TTRUE
   s" dup 0 > if 100 +" STEP TTRUE
   s" else 100 - then ;" STEP TTRUE
   s" 7 SPAN-W ." STEP TTRUE
   s" 107" IN-BUF? TTRUE
   s" -7 SPAN-W ." STEP TTRUE
   s" -107" IN-BUF? TTRUE ;

: SPAN-CASE ( -- )
   OPEN dup TTRUE if
      s" : SPAN-X ( -- n )" STEP dup TTRUE if
         SPAN-LINES
         BRANCH-LINES
         4 SEND-BYTE
      then
   then
   0 EXIT= ;

\ A body line: 1400 of them pass the first chunk the REPL keeps its lines in.
: FILL-LINE$ ( -- str )
   s" 1 drop 1 drop 1 drop 1 drop 1 drop 1 drop" ;

\ ^D with the definition still open, its name on a line an older chunk keeps,
\ underlines the whole name and exits 70.
: EOF-CASE ( -- )
   OPEN dup TTRUE if
      s" : EOF-Y ( -- )" STEP dup TTRUE if
         true 1400 0 do FILL-LINE$ STEP and loop TTRUE
         4 SEND-BYTE
      then
   then
   70 EXIT=
   s" error[E-VS-UNTERMINATED-DEFINITION]" s" `EOF-Y`" AFTER? TTRUE
   s" error[E-VS-UNTERMINATED-DEFINITION]" s" |   ^^^^^ never closed"
   AFTER? TTRUE ;

\ ^D with a declaration still open names it and exits 70.
: DECL-EOF-CASE ( -- )
   OPEN dup TTRUE if
      s" BEGIN-STRUCTURE EOF-REC" STEP dup TTRUE if
         4 SEND-BYTE
      then
   then
   70 EXIT=
   s" error[E-UNCLOSED]" s" `BEGIN-STRUCTURE`" AFTER? TTRUE
   s" error[E-UNCLOSED]" s" error[E-UNCLOSED]" AFTER? TFALSE ;

\ A definition opened and closed on later lines leaves the declaration's
\ record on the line that opened it.
: DECL-LINES-CASE ( -- )
   OPEN dup TTRUE if
      s" BEGIN-STRUCTURE EOF-REC2" STEP TTRUE
      s" : EOF-FOO ( -- )" STEP TTRUE
      s" 1 2 + drop ;" STEP dup TTRUE if
         4 SEND-BYTE
      then
   then
   70 EXIT=
   s" error[E-UNCLOSED]" s" `BEGIN-STRUCTURE`" AFTER? TTRUE
   s" error[E-UNCLOSED]" s" | BEGIN-STRUCTURE EOF-REC2" AFTER? TTRUE
   s" error[E-UNCLOSED]" s" error[E-UNCLOSED]" AFTER? TFALSE ;

\ A `FUNCTION:` left open is rejected, its opener spelled as typed and its
\ record placed on the line that opened it, when a later line opens another.
: FN-LINES-CASE ( -- )
   OPEN dup TTRUE if
      s" require src/lib/ffi-abi.f" STEP TTRUE
      s" PROCESS-SYMBOLS" STEP TTRUE
      s" FUNCTION: FNL-PID getpid ( -- n )" STEP TTRUE
      BUF-CLEAR s" 1 drop FUNCTION: FNL-PPID getppid ( -- n )" SEND-LINE
      s" E-UNCLOSED" WAIT-FOR TTRUE
      s" E-UNCLOSED" s" 🐍> " WAIT-AFTER TTRUE
      s" error[E-UNCLOSED]" s" `FUNCTION:` is still open" AFTER? TTRUE
      s" error[E-UNCLOSED]" s" | FUNCTION: FNL-PID getpid ( -- n )" AFTER? TTRUE
      s" error[E-UNCLOSED]" s" error[E-UNCLOSED]" AFTER? TFALSE
      4 SEND-BYTE
   then
   0 EXIT= ;

\ A definition still open inside an open declaration is reported, on its own
\ line, and the declaration is not.
: DEF-AFTER-DECL-CASE ( -- )
   OPEN dup TTRUE if
      s" BEGIN-STRUCTURE EOF-REC3" STEP TTRUE
      s" : EOF-BAR ( -- )" STEP dup TTRUE if
         4 SEND-BYTE
      then
   then
   70 EXIT=
   s" error[E-VS-UNTERMINATED-DEFINITION]" s" | : EOF-BAR ( -- )" AFTER? TTRUE
   s" error[E-UNCLOSED]" IN-BUF? TFALSE ;

\ A failed definition must unwind through the line savepoint, then accept a
\ new definition.
: REJECT-CASE ( -- )
   OPEN dup TTRUE if
      BUF-CLEAR s" : REJECT-X ( -- ) NO-SUCH-WORD ;" SEND-LINE
      s" E-UNDEFINED" WAIT-FOR TTRUE
      s" E-UNDEFINED" s" 🐍> " WAIT-AFTER
      {: resumed:bool :}
      resumed TTRUE
      resumed if
         s" : AFTER-REJECT ( -- n ) 55 ;" STEP TTRUE
         s" AFTER-REJECT ." STEP TTRUE
         s" 55" IN-BUF? TTRUE
         4 SEND-BYTE
      then
   then
   0 EXIT= ;

\ A line whose throw computes 0 still fails: it answers `?`, and a definition
\ on the next line works. The REPL reads every line into one buffer, so
\ `included` on the line after a path literal is placed at itself, not at that
\ literal.
: ZERO-THROW-CASE ( -- )
   OPEN dup TTRUE if
      s" 5 5 - throw" STEP TFALSE
      s\" ?\r\n\r\x1B[K🐍> " IN-BUF? TTRUE
      s" : AFTER-ZERO ( -- n ) 56 ;" STEP TTRUE
      s" AFTER-ZERO ." STEP TTRUE
      s" 56" IN-BUF? TTRUE
      s\" s\" nofile.f\"" STEP TTRUE
      BUF-CLEAR s" included   " SEND-LINE
      s" E-MISSING-SOURCE" WAIT-FOR TTRUE
      s" E-MISSING-SOURCE" s" 🐍> " WAIT-AFTER TTRUE
      s" --> <input>:1:1" IN-BUF? TTRUE
      4 SEND-BYTE
   then
   0 EXIT= ;

\ Once EOF ends the session, a throwing exit hook is an uncaught exit, not a
\ jump back into the reader's retired REPL savepoint: on both targets the
\ hook's throw ends the process with its code.
: HOOK-CASE ( -- )
   OPEN dup TTRUE if
      s" require src/lib/at-exit.f" STEP TTRUE
      S\" : RV-HOOK ( -- ) s\" HOOK\" type cr 91 throw ;" STEP TTRUE
      s" ' RV-HOOK AT-EXIT:ADD" STEP TTRUE
      4 SEND-BYTE
   then
   91 EXIT=
   s" HOOK" IN-BUF? TTRUE
   s" E-STACK-BOUNDS" IN-BUF? TFALSE ;

\ The same hook armed while `die` runs inside a `catch`. A tty REPL recovers an
\ otherwise uncaught throw at its prompt, and the program's catch would return
\ from `die`; `die` disarms both before the hook runs, so the hook's throw ends
\ the process with its code and no prompt follows die's message.
: DIE-HOOK-CASE ( -- )
   OPEN dup TTRUE if
      s" require src/lib/at-exit.f" STEP TTRUE
      s" : CHILD-HOOK ( -- ) 9 throw ;" STEP TTRUE
      s" ' CHILD-HOOK AT-EXIT:ADD" STEP TTRUE
      S\" : CHILD-DIE ( n -- ) 0< if s\q neg\q 3 die then ;" STEP TTRUE
      s" : CHILD-MAIN ( -- n ) [: -1 CHILD-DIE ;] catch ;" STEP TTRUE
      BUF-CLEAR s" CHILD-MAIN" SEND-LINE
   then
   9 EXIT=
   s" neg" IN-BUF? TTRUE
   s" neg" s" 🐍> " AFTER? TFALSE ;

\ A using opened on one line remains active after an unrelated rejected line; a
\ rejected line that closed it and filled its slot with another puts both back.
: USING-CASE ( -- )
   ENGINE-CANDIDATE:PATH$ SPAWN-ON-PTY
   s" 🐍> " WAIT-FOR TTRUE
   s" package REPL-PERSIST public : TWICE ( n -- n ) 2 * ; ;package" STEP TTRUE
   s" using REPL-PERSIST" STEP TTRUE
   s" 21 TWICE ." STEP TTRUE
   s" 42" IN-BUF? TTRUE
   s" 33" STEP TTRUE
   s" ." STEP TTRUE
   s" 33" IN-BUF? TTRUE
   BUF-CLEAR s" 5 NO-SUCH-WORD" SEND-LINE
   s" error[E-UNDEFINED]" s" `NO-SUCH-WORD`" WAIT-AFTER TTRUE
   s" `NO-SUCH-WORD`" s" 🐍> " WAIT-AFTER TTRUE
   s" depth ." STEP TTRUE
   s" 0" IN-BUF? TTRUE
   s" 22 TWICE ." STEP TTRUE
   s" 44" IN-BUF? TTRUE
   s" ;using" STEP TTRUE
   s" package RA public : AW ( -- n ) 11 ; ;package" STEP TTRUE
   s" package RB public : AW ( n -- n ) 22 + ; : BW ( -- n ) 33 ; ;package" STEP TTRUE
   s" using RA" STEP TTRUE
   s" ;using using RB NO-SUCH-WORDX" STEP TFALSE
   s" `NO-SUCH-WORDX`" IN-BUF? TTRUE
   s" AW . cr" STEP TTRUE
   s" 11" IN-BUF? TTRUE
   s" BW . cr" STEP TFALSE
   s" error[E-UNDEFINED]" s" `BW`" AFTER? TTRUE
   s" ;using" STEP TTRUE
   4 SEND-BYTE
   0 EXIT= ;

\ Linux's TCGETS, the offset of c_lflag, and ICANON with ECHO in it. Asked of
\ the master, TCGETS answers the slave's mode.
$5401 constant TCGETS
12 constant LFLAG
$A constant COOKED
create TERMIOS 80 SCRATCH-ALLOT

: COOKED? ( -- bool )
   MASTER-FD FD>N TCGETS TERMIOS ioctl 0 T=
   TERMIOS LFLAG + c@ COOKED and COOKED = ;

\ The ioctl primitive asked of a regular file answers -1 and leaves ENOTTY in
\ FS:ERRNO.
: FILE-IOCTL-CASE ( -- )
   s\" /proc/self/exe\z" STR:DATA OS-FILE:OPEN-RD {: fd:n :}
   fd 0< TFALSE
   fd TCGETS TERMIOS ioctl -1 T=
   FS:ERRNO OS-FILE:ENOTTY T=
   fd OS-FILE:CLOSE ;

\ Points the child's standard output at /dev/full, whose every write is ENOSPC;
\ its diagnostics stay on the terminal. The rest of the line follows.
: FULL-OUTPUT ( str -- )
   {: rest:str :}
   s" require src/lib/fd.f" STEP TTRUE
   BUF-CLEAR
   S\" s\\\" /dev/full\\z\" STR:DATA 1 0 open >FD FD:STDOUT! " SEND
   rest SEND-LINE ;

60000 constant END-MS

\ The session's ending; one that outlives END-MS is killed and answers a timeout.
: ENDED ( -- PROCESS:ending )
   CHILD-PID END-MS >MS PROCESS:WAIT-BOUNDED MATCH PROCESS:ending
      exited OF PROCESS-ENDING:EXITED ENDOF
      signaled OF PROCESS-ENDING:SIGNALED ENDOF
      timeout OF
         CHILD-PID PROCESS:KILL-TREE  CHILD-PID PROCESS:WAIT drop
         PROCESS-ENDING:TIMEOUT
      ENDOF
   ;MATCH ;

\ The session ended with the record of E-FS-IO, the terminal cooked again.
: OUTPUT-LOST ( -- )
   s" error[E-FS-IO]: " WAIT-FOR TTRUE
   ENDED {: oc :}
   COOKED? TTRUE
   ENGINE-CANDIDATE:PATH$ BUF$ s" " oc EXIT-STATUS:UNCAUGHT T-ENDING-EXITED=
   CLOSE-MASTER ;

\ The line succeeds, so its ` ok` is the first write lost.
: LOST-OK-CASE ( -- )
   OPEN TTRUE
   s" " FULL-OUTPUT
   OUTPUT-LOST ;

\ A rejected line says no ` ok`: the first write lost is the editor's, its
\ terminal raw.
: LOST-ECHO-CASE ( -- )
   OPEN TTRUE
   COOKED? TFALSE
   s" NO-SUCH-WORD" FULL-OUTPUT
   OUTPUT-LOST
   s" error[E-UNDEFINED]" s" error[E-FS-IO]: " AFTER? TTRUE ;

public

: RUN ( -- )
   T-RESET
   SPAN-CASE
   EOF-CASE
   DECL-EOF-CASE
   DECL-LINES-CASE
   FN-LINES-CASE
   DEF-AFTER-DECL-CASE
   REJECT-CASE
   ZERO-THROW-CASE
   USING-CASE
   HOOK-CASE
   DIE-HOOK-CASE
   HB-TARGET-LINUX? if LOST-OK-CASE LOST-ECHO-CASE then   \ only Linux has /dev/full
   HB-TARGET-LINUX? if FILE-IOCTL-CASE then             \ TCGETS is Linux's
   T-REPORT ;

;using
;package

REPL-OPEN-DEF-TEST:RUN
