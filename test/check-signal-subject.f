\ check-signal-subject.f - the program test/check-signal-test.f has check.f
\ check (in its run stage's child) and test/capture-tree-test.f captures. It
\ starts a SLEEPER (/bin/sh becoming `sleep 20`, in its own process group as
\ every spawn is), reports its pid on the FIFO CHECK_SIGNAL_FIFO names, writes
\ LINE$ and waits for the sleeper.

\ With CHECK_SIGNAL_HOLD naming a FIFO, the sleeper is /bin/sh reading a line
\ from it instead: it ends when it is killed or when the FIFO's last writer
\ closes, and at once if the FIFO has none, so a test that holds the write end
\ knows a sleeper that ended under it was killed, and one it leaves ends with
\ the test.

\ With CHECK_SIGNAL_CLOSED set, the subject closes stdout and stderr first and
\ the sleeper starts without them, so the capture reads end of file on both
\ while the subject runs: the capture then waits for its exit alone.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/fs.f
require src/lib/os-file.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/test/fifo.f

package CHECK-SIGNAL-SUBJECT

create REPORT 1 cells allot

: REPORT-PID ( fd -- ) {: w:fd :}
   getpid REPORT !
   w FD>N REPORT 1 cells >str write 1 cells <> if
      s" check-signal-subject: report rejected" EXIT-STATUS:IOERR die
   then ;

: CLOSED? ( -- bool )
   s" CHECK_SIGNAL_CLOSED" GETENV drop STR:LEN 0<> ;

: HOLD$ ( -- str )
   s" CHECK_SIGNAL_HOLD" GETENV drop ;

\ The held FIFO's read end, opened without waiting for a writer and then made
\ blocking: a read of it waits while a writer holds the FIFO and answers end
\ of file once none does. -1 with no FIFO named.
: HOLD-END ( -- fd )
   HOLD$ STR:LEN 0= if -1 >FD exit then
   HOLD$ FS:>PATHZ FS:O-NONBLOCK 0 open {: rd:n :}
   rd 0 < if E-FS-OPEN throw then
   rd false OS-FILE:NONBLOCK! 0 < if E-FS-IO throw then
   rd >FD ;

\ It opens that FIFO's write end first (src/lib/test/fifo.f) and maps it into
\ the sleeper, so end of file means nothing the subject ran is left. The held
\ FIFO's read end, when there is one, is the sleeper's stdin.
: SLEEPER ( fd fd -- pid ) {: w:fd hold:fd :}
   PROC-ARGV-ENV-RESET
   s" -c" PROC-ARGV+
   hold FD>N 0 < if s" exec sleep 20" else s" read x" then PROC-ARGV+
   PROC-ENV-INHERIT-MISSING
   s" /bin/sh" hold -1 >FD -1 >FD w TEST-FIFO:SPAWN ;

: LINE$ ( -- str )
   s\" check-signal-subject: up\n" ;

public

: MAIN ( -- )
   s" CHECK_SIGNAL_FIFO" TEST-FIFO:WRITER {: w:fd :}
   HOLD-END {: hold:fd :}
   CLOSED? if 1 close 2 close then
   w hold SLEEPER {: sleeper:pid :}
   hold FD>N 0 >= if hold FD>N close then
   w REPORT-PID
   CLOSED? 0= if LINE$ type then
   sleeper PROCESS:WAIT drop ;

;package

CHECK-SIGNAL-SUBJECT:MAIN
