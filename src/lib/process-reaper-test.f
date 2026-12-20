\ process-reaper-test.f - a reaper kills what its pool spawned REAPED, a
\ grandchild leading its own group included, when the pool dies by SIGKILL or
\ stops it; REAPER-STOP names a reaper that did not exit 0; a program started
\ with the reaper's mark in a group it does not lead kills nothing; a REAPED
\ child that catches SIGHUP receives it; a reaper still kills its group after a
\ terminal stop signal or a SIGTERM to the whole group. A test reads the reaper's pid as the
\ group a REAPED child reports. The pool that dies is the fixture built stripped
\ outside any tree, so its reaper is that program's. A stripped program that
\ never starts a reaper links no REAPER-ENTRY.

require src/lib/error.f
require src/lib/string.f
require src/lib/ffi-abi.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/task.f
require src/lib/engine-candidate.f
require src/lib/test/assert.f
require src/lib/test/runner.f
require src/lib/test/wait.f
require src/lib/process.f
require src/lib/process-reaper.f
require src/lib/signal.f
require src/lib/spawn.f
require src/lib/process-tree.f

package PROCESS-REAPER-TEST
private

4 constant REPORTS                   \ the fixture's: reaper, two children, a grandchild
$1000 constant CAP
$0A constant LF-BYTE
$20000 constant MAP-CAP              \ an empty program's map, with room

CAP BUFFER: OUT
PATH-CAP BUFFER: IMAGE-BUF
PATH-CAP BUFFER: SRC-BUF
PATH-CAP BUFFER: OUT-BUF
PATH-CAP BUFFER: MAP-BUF
MAP-CAP BUFFER: MAP
variable IMAGE-U
variable OUT-LEN
REPORTS TYPED-BUFFER PIDS n
variable PID-N
variable ACC

: LINES ( -- n )
   0 OUT-LEN @ 0 ?do OUT i + c@ LF-BYTE = if 1+ then loop ;

\ Reads on until OUT holds n lines or the writers are gone.
: READ-ON ( fd n -- )
   {: r:fd want:n :}
   begin LINES want < OUT-LEN @ CAP < and while
      r FD>N OUT OUT-LEN @ + CAP OUT-LEN @ - SPAN:MAKE read
      dup 0 <= if drop exit then
      OUT-LEN +!
   repeat ;

\ Reads until n lines have come or the writers are gone, then closes r.
: READ-LINES ( fd n -- )
   {: r:fd want:n :}
   0 OUT-LEN !
   r want READ-ON
   r FD>N close ;

: DIGIT ( n -- )
   {: c:n :}
   c [char] 0 >= c [char] 9 <= and if
      ACC @ 10 * c [char] 0 - + ACC !
   then ;

: PID+ ( -- )
   PID-N @ REPORTS < if ACC @ PID-N @ PIDS ! 1 PID-N +! then
   0 ACC ! ;

\ The numbers OUT holds, one a line, into PIDS.
: PARSE ( -- )
   0 PID-N !
   0 ACC !
   OUT-LEN @ 0 ?do
      OUT i + c@ dup LF-BYTE = if drop PID+ else DIGIT then
   loop ;

: ALIVE? ( n -- bool ) >PID PROCESS:ALIVE? ;

: ALIVE ( -- n )
   0 PID-N @ 0 ?do i PIDS @ ALIVE? if 1+ then loop ;

: ALL-GONE ( -- )
   [: ALIVE 0= ;] TEST-WAIT:POLL ;

: RC ( pid -- n ) PROCESS:WAIT PROCESS:STATUS>RC RC>N ;

: IMAGE$ ( -- str ) IMAGE-BUF IMAGE-U @ >str ;

\ The temporary directory's file name, its path held in dst.
: AT ( str ^u8 -- str )
   {: name:str dst:^ :}
   dst  name dst GT-PATH  >str ;

\ hb-build's rc, linking source stripped into out.
: LINK ( str str -- n )
   {: src:str out:str :}
   ENGINE-CANDIDATE:PATH$ PROCESS:NEW
   s" --load" PROCESS:ARG
   s" tools/hb-build.f" PROCESS:ARG
   s" --" PROCESS:ARG
   src PROCESS:ARG
   s" -o" PROCESS:ARG
   out PROCESS:ARG
   PROCESS:SPAWN RC ;

\ A stripped program starts at its own entry, with no engine or tree to run
\ its reaper from, so the fixture is built as one, once for every pool.
: BUILD ( -- )
   s" process-reaper" GT-START
   s" pool" IMAGE-BUF GT-PATH IMAGE-U !
   s" src/lib/process-reaper-fixture.f" IMAGE$ LINK
   s" hb-build links the fixture stripped" T-LABEL
   0 T= ;

\ The stripped pool, run in the temporary directory.
: FIXTURE ( fd -- PROCESS:request )
   {: w:fd :}
   IMAGE$ PROCESS:NEW
   GT-ROOT PROCESS:CWD
   1 >FD w PROCESS:FD ;

\ A pool's SIGKILL closes the write end only it held.
: POOL-DEATH ( fd fd pid str -- )
   {: r:fd w:fd p:pid label:str :}
   w FD>N close
   r REPORTS READ-LINES
   PARSE
   s" the pool reported its reaper, two children and a grandchild" T-LABEL
   PID-N @ REPORTS T=
   p PROCESS:SIGKILL PROCESS:KILL-RAW drop
   s" the pool died of SIGKILL" T-LABEL
   p RC 137 T=
   ALL-GONE
   label T-LABEL
   ALIVE 0 T= ;

\ 1
: TEST-POOL-DEATH ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r w w FIXTURE PROCESS:SPAWN
   s" every process the pool reported is gone after its death"
   POOL-DEATH ;

\ A child that runs 30 s.
HB-TARGET-WINDOWS? 0= [if]
: SLEEPER ( -- PROCESS:request )
   s" /bin/sleep" PROCESS:NEW s" 30" PROCESS:ARG ;
[then]
HB-TARGET-WINDOWS? [if]
PATH-CAP BUFFER: PING-BUF
variable PING-U

: PING+ ( str -- ) {: s:str :}
   s STR:DATA PING-BUF PING-U @ + s STR:LEN BYTE-COPY
   s STR:LEN PING-U +! ;

\ ping.exe waits a second between its 31 echoes.
: SLEEPER ( -- PROCESS:request )
   0 PING-U !
   s" SystemRoot" GETENV drop PING+  s" \System32\ping.exe" PING+
   PING-BUF PING-U @ >str PROCESS:NEW
   s" -n" PROCESS:ARG s" 31" PROCESS:ARG s" 127.0.0.1" PROCESS:ARG ;
[then]

\ 2
: TEST-STOP ( -- )
   s" REAPER-STOP kills a REAPED child still running" T-LABEL
   PROCESS:REAPER-START {: rp :}
   SLEEPER
   rp PROCESS:REAPED PROCESS:SPAWN {: c:pid :}
   rp PROCESS:REAPER-STOP
   c RC 137 T= ;

\ 3: the child reports the reaper's pid and exits; the reaper's SIGKILL leaves
\ the group with nobody to kill it.
: TEST-STOP-KILLED ( -- )
   PROCESS:REAPER-START {: rp :}
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" /bin/sh" PROCESS:NEW
   s" -c" PROCESS:ARG
   s" ps -o pgid= -p $$" PROCESS:ARG
   1 >FD w PROCESS:FD
   rp PROCESS:REAPED PROCESS:SPAWN {: c:pid :}
   w FD>N close
   r 1 READ-LINES
   PARSE
   s" a REAPED child reports one group" T-LABEL
   PID-N @ 1 T=
   0 PIDS @ {: g:n :}
   g 1 > if g >PID PROCESS:SIGKILL PROCESS:KILL-RAW drop then
   c RC 0 T=
   s" REAPER-STOP after the reaper's SIGKILL throws E-PROC-WAIT" T-LABEL
   [: rp PROCESS:REAPER-STOP ;] E-PROC-WAIT TTHROWSQ ;

\ 4: the pool's death orphans the reaper's group with a member stopped, so the
\ kernel sends the group SIGHUP, which every member starts with blocked.
: TEST-POOL-DEATH-STOPPED ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r w
   w FIXTURE s" stopped" PROCESS:ARG PROCESS:SPAWN
   s" with a member stopped, every process the pool reported is gone"
   POOL-DEATH ;

\ bash, which leads its own group, runs the fixture as a reaper in a subshell:
\ a member of bash's group, not its leader, with fd 3 closed.
: FAKE-REAPER ( -- str )
   s\" (exec -a habu-reaper \"$0\" 3<&- 2>/dev/null); printf %s $?" ;

\ 5: a reaper that leads no group kills nothing and exits with its error.
: TEST-NO-LEADER ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" /bin/bash" PROCESS:NEW
   s" -c" PROCESS:ARG
   FAKE-REAPER PROCESS:ARG
   IMAGE$ PROCESS:ARG
   1 >FD w PROCESS:FD
   PROCESS:SPAWN {: c:pid :}
   w FD>N close
   r 1 READ-LINES
   s" a reaper leading no group exits 85 and leaves bash alive" T-LABEL
   OUT OUT-LEN @ >str s" 85" T$=
   c RC 0 T= ;

\ 6: the child starts with SIGHUP blocked.
: TEST-CATCH-HUP ( -- )
   PROCESS:REAPER-START {: rp :}
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FIXTURE s" catch" PROCESS:ARG
   rp PROCESS:REAPED PROCESS:SPAWN {: c:pid :}
   w FD>N close
   0 OUT-LEN !
   r 1 READ-ON
   c PID>N SIGNAL:SIGHUP kill drop
   r 2 READ-ON
   r FD>N close
   s" a REAPED child that catches SIGHUP receives it" T-LABEL
   OUT OUT-LEN @ >str s\" 0\n1\n" T$=
   c RC 0 T=
   rp PROCESS:REAPER-STOP ;

HB-TARGET-WINDOWS? 0= [if]
2 constant WUNTRACED                 \ waitpid's flag on Linux and macOS
$7F constant STOP-MARK               \ a stop report's low status byte
variable STOP-STATUS

PROCESS-SYMBOLS
FUNCTION: WAITPID-CALL waitpid ( n ^u8 n -- i32 )
;FUNCTION

\ Waits until the child stops or ends; an ending reaps it.
: STOPPED? ( pid -- bool )
   {: c:pid :}
   0 STOP-STATUS !
   begin
      c PID>N STOP-STATUS BYTE-VIEW WUNTRACED WAITPID-CALL
      -1 = FFI:ERRNO FD:EINTR# = and
   while repeat
   STOP-STATUS @ $FF and STOP-MARK = ;

\ The child sends its whole group, the reaper included, the named signal.
: GROUP-STOP ( str -- )
   {: sig:str :}
   PROCESS:REAPER-START {: rp :}
   s" /bin/sh" PROCESS:NEW
   s" -c" PROCESS:ARG
   s\" kill -s \"$0\" 0" PROCESS:ARG
   sig PROCESS:ARG
   rp PROCESS:REAPED PROCESS:SPAWN {: c:pid :}
   s" the child is stopped by its signal to the group" T-LABEL
   c STOPPED? TTRUE
   rp PROCESS:REAPER-STOP
   s" REAPER-STOP kills a child its group's stop signal stopped" T-LABEL
   c RC 137 T= ;

\ 7: what the kernel sends a background group that uses the terminal, and ^Z.
: TEST-GROUP-STOP ( -- )
   s" TTIN" GROUP-STOP
   s" TTOU" GROUP-STOP
   s" TSTP" GROUP-STOP ;

\ 8: a member that ignores SIGTERM sends its whole group SIGTERM and exits;
\ the reaper lives through it and kills the sleeper the member left.
: TEST-GROUP-TERM ( -- )
   PROCESS:REAPER-START {: rp :}
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" /bin/sh" PROCESS:NEW
   s" -c" PROCESS:ARG
   s" trap '' TERM; /bin/sleep 30 >/dev/null & kill -s TERM 0; ps -o pgid= -p $$"
   PROCESS:ARG
   1 >FD w PROCESS:FD
   rp PROCESS:REAPED PROCESS:SPAWN {: c:pid :}
   w FD>N close
   r 1 READ-LINES
   PARSE
   c RC 0 T=
   s" a reaper its group sent SIGTERM stops with exit 0" T-LABEL
   [: rp PROCESS:REAPER-STOP ;] catch 0 T=
   s" the reaper killed what the SIGTERM left in its group" T-LABEL
   0 PIDS @ PROC-TREE:GROUP-LIVE? TFALSE ;
[then]

\ 9
: TEST-NO-REAPER ( -- )
   s" idle.f" SRC-BUF AT {: src:str :}
   src s\" : MAIN ( -- ) ;\n" FS:WRITE-ALL
   s" hb-build links the empty program stripped" T-LABEL
   src  s" idle" OUT-BUF AT  LINK 0 T=
   s" idle.map" MAP-BUF AT  MAP MAP-CAP FS:READ-ALL {: n:n :}
   s" a program that starts no reaper links no REAPER-ENTRY" T-LABEL
   MAP n >str s" REAPER-ENTRY" STR:CONTAINS? TFALSE ;

HB-TARGET-WINDOWS? 0= [if]
: CASES ( -- )
   BUILD
   TEST-POOL-DEATH
   TEST-STOP
   TEST-STOP-KILLED
   TEST-POOL-DEATH-STOPPED
   TEST-NO-LEADER
   TEST-CATCH-HUP
   TEST-GROUP-STOP
   TEST-GROUP-TERM
   TEST-NO-REAPER ;
[then]
\ Windows has no process groups or signals, and the fixture runs /bin/sh, ps
\ and /bin/sleep: the pool-death, killed-reaper, no-leader, caught-SIGHUP
\ and group-stop cases are off.
HB-TARGET-WINDOWS? [if]
: CASES ( -- )
   s" process-reaper" GT-START
   TEST-STOP
   TEST-NO-REAPER ;
[then]

public

: PROCESS-REAPER-TEST-MAIN ( -- )
   [: CASES ;] [: GT-CLEANUP ;] finally
   T-REPORT
   s" process-reaper-test: ok" type cr ;

;package

PROCESS-REAPER-TEST:PROCESS-REAPER-TEST-MAIN
