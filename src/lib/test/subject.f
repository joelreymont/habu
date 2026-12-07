\ subject.f - isolated evaluation of the running test subject (package SUBJECT).
\ RUN evaluates one counted source in a fork child, its own process root
\ (ERROR:CHILD-TOP), captures its whole stdout and stderr, enforces a deadline
\ and answers the outcome. Copy-on-write keeps the child's changes from the
\ parent; `evaluate-closed` fails a source leaving cells.
\ STORAGE CLASS. PROCESS-WIDE: growing buffers; one task runs a subject at a time.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/error.f
require src/lib/string.f
require src/lib/process.f
require src/lib/process-fork.f
require src/lib/fd.f
require src/lib/test/subject-report.f
require src/lib/time.f

package SUBJECT

PTR-VARIABLE SRC-A
variable SRC-U
DYNAMIC-BUFFER OUT-BYTES u8
DYNAMIC-BUFFER ERR-BYTES u8
variable OUT-U
variable ERR-U

\ RUN is synchronous in the parent. The child inherits these cells by COW and
\ exits before the next RUN, so no source state is shared across cases.

: SRC! ( str -- )
   dup STR:LEN SRC-U !
   STR:DATA SRC-A ! ;

: SRC$ ( -- str )
   SRC-A @
   SRC-U @ LEN>N >str ;

: DUP2! ( fd n -- ) {: fd:fd dst:n :}
   fd FD>N dst dup2 dup 0 < if
      drop E-PROC-OUTPUT throw
   then
   drop ;

: CHILD-FDS ( -- )
   PROCESS:OUT-R PROCESS:CLOSE-CELL
   PROCESS:ERR-R PROCESS:CLOSE-CELL
   PROCESS:OUT-W @ >FD FD:STDOUT FD>N DUP2!
   PROCESS:ERR-W @ >FD FD:STDERR FD>N DUP2!
   PROCESS:OUT-W PROCESS:CLOSE-CELL
   PROCESS:ERR-W PROCESS:CLOSE-CELL ;

\ The child's diagnostics are its stderr, whatever buffer its parent printed
\ rejections into.
: EVAL ( -- )
   REJECTION:BUFFER-OFF
   SRC$ evaluate-closed ;

\ The child leads a process group of its own, as a spawned one does, so a kill
\ of its tree reaches what it forked and left. Both sides set it: the child
\ before it forks anything, the parent before it can kill the tree.
: LEAD ( -- )
   0 0 setpgid 0 < if E-PROC-SPAWN throw then ;

: CHILD ( -- )
   [: LEAD CHILD-FDS EVAL ;] ERROR:CHILD-TOP ;

\ The parent's setpgid fails only after the child's LEAD, once it has exec'd
\ or made a session of its own, so its answer is not read.
: SPAWN ( -- )
   [: PROC-FORK:RAW dup PID>N 0= if CHILD then ;]
   PROCESS:CAPTURE-ADOPT-SPAWN
   PROCESS:PID @ dup setpgid drop ;

\ The capture's sinks: room for n bytes of stdout or stderr, the bytes captured
\ so far kept.
: OUT-ROOM ( n -- ^u8 ) OUT-BYTES-RESERVE 0 OUT-BYTES ;
: ERR-ROOM ( n -- ^u8 ) ERR-BYTES-RESERVE 0 ERR-BYTES ;

public

\ The last RUN's stdout, valid until the next RUN.
: OUT$ ( -- str ) 0 OUT-BYTES OUT-U @ >str ;

\ The last RUN's stderr, valid until the next RUN.
: ERR$ ( -- str ) 0 ERR-BYTES ERR-U @ >str ;

\ The child's stdout and stderr, valid until the next RUN, and how it ended.
: RUN ( str ms -- str str PROCESS:ending ) {: src:str timeout:ms :}
   src SRC!
   timeout PROCESS:CAPTURE-BEGIN
   SPAWN
   s" " [: OUT-ROOM ;] [: ERR-ROOM ;]
   PROCESS:RUN-STDIN-GROWING-BOTH-CAPTURE-ENDING-LOOP
   PROCESS:CAPTURE-FINISH-ENDING {: outu:len erru:len oc :}
   outu LEN>N OUT-U !  erru LEN>N ERR-U !
   OUT$ ERR$ oc ;

private

\ A signal is not an exit.
: STATUS ( str n -- str str bool )
   {: src:str want:n :}
   src TIME:FOREVER RUN {: out:str err:str oc :}
   out err
   oc MATCH PROCESS:ending
      exited OF want = ENDOF
      signaled OF drop false ENDOF
      timeout OF
         src out err TIMED-OUT
      ENDOF
   ;MATCH ;

public

\ The capture is kept only for this answer; a case that reads the child's
\ streams runs RUN itself, or REJECTED for stderr when stdout stays empty.
: EXITED? ( str n -- bool )
   STATUS {: out:str err:str exited:bool :} exited ;

\ src's stderr, valid until the next run, and whether src, run as the subject,
\ exited with code want and wrote nothing to stdout.
: REJECTED ( str n -- str bool )
   STATUS {: out:str err:str exited:bool :}
   err  exited out STR:LEN 0= and ;

\ Whether src, run as the subject, exited with code want, wrote nothing to
\ stdout and named why on stderr: a rejection the engine or the checker reports
\ before anything runs.
: REJECTED? ( str n str -- bool )
   {: why:str :}
   REJECTED {: err:str ok:bool :}
   ok  err why STR:CONTAINS? and ;

;package
