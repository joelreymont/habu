\ subject-report.f - reports of a test subject's run (package SUBJECT).
\ SHOW prints a program and its captured streams; TIMED-OUT and RC-TIMED-OUT
\ print them for an expired deadline and throw E-PROC-TIMEOUT. Nothing here
\ starts a process, so a test that only reports loads on every platform.
\ STORAGE CLASS. CALLER-OWNED: no module state.

require src/lib/error.f

package SUBJECT
public

: SHOW ( str str str -- )
   {: src:str out:str err:str :}
   s" program:" type cr src type cr
   s" stdout:" type cr out type cr
   s" stderr:" type cr err type cr ;

\ The capture is the only evidence of where a child stopped before its deadline,
\ so the timeout arm prints the program and its streams, then throws
\ E-PROC-TIMEOUT so the test still reports a timeout.
: TIMED-OUT ( str str str -- )
   {: src:str out:str err:str :}
   s" timeout: the child passed its deadline" type cr
   src out err SHOW
   E-PROC-TIMEOUT throw ;

\ A throw code cannot cross a process boundary, so a child that met a deadline
\ exits 124. Its parent passes the program, the captured stdout and
\ stderr and the exit code; on that code TIMED-OUT prints them and throws
\ E-PROC-TIMEOUT. Any other code is the caller's to assert.
: RC-TIMED-OUT ( str str str n -- )
   {: src:str out:str err:str rc:n :}
   rc 124 = if src out err TIMED-OUT then ;

;package
