\ subject.f - isolated evaluation of a test subject (package SUBJECT).
\ RUN starts this engine afresh on src/lib/test/subject-child.f, which evaluates
\ one source given on its standard input, closed: a source leaving cells fails.
\ The child has this process's environment and directory, knows only what the
\ source requires and leads a process group of its own. RUN captures its whole
\ stdout and stderr, enforces a deadline and answers the outcome.
\ STORAGE CLASS. PROCESS-WIDE: growing buffers; one task runs a subject at a time.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/error.f
require src/lib/string.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/test/subject-report.f
require src/lib/time.f

package SUBJECT

DYNAMIC-BUFFER OUT-BYTES u8
DYNAMIC-BUFFER ERR-BYTES u8
variable OUT-U
variable ERR-U

\ Found under the engine's source root, as a library's own requires are, so
\ neither the test's directory nor its root matters.
: CHILD-PATH$ ( -- str )
   SOURCE-ROOT:ENGINE$ s" src/lib/test/subject-child.f" SOURCE-ROOT:JOIN ;

: REQUEST ( -- PROCESS:request )
   PROCESS:OWN-PATH PROCESS:NEW
   s" --load" PROCESS:ARG
   CHILD-PATH$ PROCESS:ARG
   0 >FD PROCESS:IN-R @ >FD PROCESS:FD
   1 >FD PROCESS:OUT-W @ >FD PROCESS:FD
   2 >FD PROCESS:ERR-W @ >FD PROCESS:FD ;

: SPAWN ( -- )
   [: REQUEST PROCESS:SPAWN ;] PROCESS:CAPTURE-ADOPT-SPAWN ;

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
   timeout PROCESS:STDIN-CAPTURE-BEGIN
   SPAWN
   src [: OUT-ROOM ;] [: ERR-ROOM ;]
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

\ Prints the last RUN, src's, unless it ended as the caller expected.
: EXPECTED ( bool str -- bool )
   {: ok:bool src:str :}
   ok 0= if src OUT$ ERR$ SHOW then
   ok ;

public

\ The capture is kept only for this answer; a case that reads the child's
\ streams runs RUN itself, or REJECTED for stderr when stdout stays empty.
: EXITED? ( str n -- bool )
   {: src:str want:n :}
   src want STATUS {: out:str err:str exited:bool :}
   exited src EXPECTED ;

\ src's stderr, valid until the next run, and whether src, run as the subject,
\ exited with code want and wrote nothing to stdout.
: REJECTED ( str n -- str bool )
   STATUS {: out:str err:str exited:bool :}
   err  exited out STR:LEN 0= and ;

\ Whether src, run as the subject, exited with code want, wrote nothing to
\ stdout and named why on stderr: a rejection the engine or the checker reports
\ before anything runs.
: REJECTED? ( str n str -- bool )
   {: src:str want:n why:str :}
   src want REJECTED {: err:str ok:bool :}
   ok  err why STR:CONTAINS? and  src EXPECTED ;

;package
