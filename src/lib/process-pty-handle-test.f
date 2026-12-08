\ process-pty-handle-test.f - PTY authority lifecycle coverage.

\ Off on Windows: the module is built for macOS and Linux only.
HB-TARGET-WINDOWS? 0= [if]
require src/lib/process-pty-handle.f
require src/lib/test/assert.f
require src/lib/fd.f
require src/lib/process.f
require src/lib/process-argv.f

package PROCESS-PTY

variable TARGET-PID-V
variable WAIT-R
variable WAIT-W

: CLOSE-BAD ( fd -- n ) {: fd:fd :}
   fd FD>N 0 < if 0 exit then
   fd FD>N close-rc 0 <> if 1 exit then
   0 ;

: CLOSE-OK ( fd -- )
   CLOSE-BAD 0 T= ;

\ cat holds only the read end of its input, so it lives until WAIT-W closes.
: SETUP-PID ( -- )
   FD:PIPE-PAIR WAIT-W ! WAIT-R !
   PROC-ARGV-RESET
   s" /bin/cat" WAIT-R @ >FD -1 >FD -1 >FD PROC-SPAWN-ARGV-IO TARGET-PID-V ! ;

: TEARDOWN-PID ( -- )
   WAIT-W @ >FD CLOSE-OK
   TARGET-PID-V @ >PID PROCESS:WAIT PROCESS:STATUS>RC RC>N 0 T=
   WAIT-R @ >FD CLOSE-OK ;

: TARGET-PID ( -- pid )
   TARGET-PID-V @ >PID ;

: MAKE-FDS ( -- fd fd fd )
   FD:PIPE-PAIR {: master:fd done:fd :}
   FD:PIPE-PAIR {: watch:fd spare:fd :}
   spare CLOSE-OK
   master done watch ;

: MAKE ( -- process-pty-handle )
   RESERVE dup TARGET-PID MAKE-FDS COMMIT >HANDLE ;

: RETIRE-TEARDOWN ( process-pty-teardown -- )
   TEARDOWN-MASTER-TAKE CLOSE-BAD >r
   TEARDOWN-DONE-TAKE CLOSE-BAD r> + >r
   TEARDOWN-WATCH-TAKE CLOSE-BAD r> +
   swap TEARDOWN-DONE
   0 T= ;

: RETIRE ( process-pty-handle -- )
   HANDLE> TAKE-RAW RETIRE-TEARDOWN ;

: CHECK-PID ( -- )
   MAKE HANDLE-TARGET@ PID>N TARGET-PID PID>N T= RETIRE ;

: CHECK-TAKE ( -- )
   MAKE
   HANDLE-REC PTY-TARGET-DONE FD-TAKE CLOSE-OK
   HANDLE-REC PTY-TARGET-DONE FD-TAKE FD>N -1 T=
   RETIRE ;

: PRIVATE? ( str -- )
   XREF-FIND MATCH nullable
      none OF true ENDOF
      some OF drop false ENDOF
   ;MATCH TTRUE ;

: CHECK-PRIVATE ( -- )
   s" PROCESS-PTY:>HANDLE" PRIVATE?
   s" PROCESS-PTY:HANDLE>" PRIVATE?
   s" PROCESS-PTY:>TEARDOWN" PRIVATE?
   s" PROCESS-PTY:TEARDOWN>" PRIVATE?
   s" PROCESS-PTY:RESERVE" PRIVATE?
   s" PROCESS-PTY:COMMIT" PRIVATE?
   s" PROCESS-PTY:TEARDOWN-DONE" PRIVATE? ;

: RUN ( -- )
   T-RESET
   SETUP-PID
   CHECK-PID
   CHECK-TAKE
   CHECK-PRIVATE
   TEARDOWN-PID
   T-REPORT
   s" process-pty-handle-test: ok" type cr ;

RUN

;package
[then]
