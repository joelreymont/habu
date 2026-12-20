\ process-command-reaped-fixture.f - the program src/lib/process-command-test.f
\ builds stripped and kills. With no argument it runs itself as `cmd` under
\ CMD:REAPED, its stdout the command's fd 3, and waits for the run. As `cmd` it
\ spawns a sleeper in its group and one in a session of its own, writes its
\ pid and theirs on fd 3, one line in one write each, and waits. What nothing
\ kills ends within 30 s.

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fd.f
require src/lib/time.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/process-command.f

package PROCESS-COMMAND-REAPED-FIXTURE
private

3 constant REPORT-FD

: LINE ( n -- )
   SB-RESET FMT:SB-INT $0A SB-APPEND-C
   REPORT-FD >FD SB$ FD:WRITE-FULL ;

: SLEEPER ( -- PROCESS:request )
   s" /bin/sleep" PROCESS:NEW s" 30" PROCESS:ARG ;

: CMD-CHILD ( -- )
   SLEEPER PROCESS:WITH-CALLER PROCESS:SPAWN {: g:pid :}
   SLEEPER PROCESS:DETACHED PROCESS:SPAWN {: s:pid :}
   getpid LINE
   g PID>N LINE
   s PID>N LINE
   g PROCESS:WAIT drop ;

: REAPED-RUN ( CMD:command -- CMD:command )
   CMD:REAPED
   s" cmd" CMD:ARG+
   REPORT-FD >FD FD:STDOUT CMD:FD+
   PROCESS:OWN-PATH TIME:FOREVER CMD:RUN-OUTCOME drop ;

public

: RUN ( -- )
   SCRIPT-ARGC 0= if [: REAPED-RUN ;] CMD:WITH-COMMAND exit then
   CMD-CHILD ;

;package

: MAIN ( -- ) PROCESS-COMMAND-REAPED-FIXTURE:RUN ;
