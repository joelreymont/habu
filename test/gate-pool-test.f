\ gate-pool-test.f - what the pool promises the tests it runs: no child waits
\ for the main thread, a reported child has left nothing running, a child held
\ after its exit is named, while the pool ends too, and a red child's report names
\ its code, its output's tail and its captures.

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fd.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/task.f
require src/lib/time.f
require src/lib/test/assert.f
require src/lib/test/fifo.f
require src/lib/test/runner.f
require src/lib/test/wait.f
require test/gate-pool.f

package GATE-POOL-TEST
private

1048576 constant FLOOD                   \ the bytes the flood writes to each stream

create OUT-PATH PATH-CAP allot
create ERR-PATH PATH-CAP allot
create FIFO-PATH PATH-CAP allot
create LATE-PATH PATH-CAP allot
create GO-PATH PATH-CAP allot
variable OUT-U
variable ERR-U
variable GO-U
TASK:MIN-STACK TASK:TASK RESUMER

: OUT$ ( -- str )  OUT-PATH OUT-U @ >str ;
: ERR$ ( -- str )  ERR-PATH ERR-U @ >str ;

\ Stages a shell script; its arguments, `$1` on, follow with PROC-ARGV+.
: SCRIPT ( str -- ) {: s:str :}
   PROC-ARGV-ENV-RESET
   s" -c" PROC-ARGV+
   s PROC-ARGV+
   s" sh" PROC-ARGV+ ;

\ Starts the staged script and keeps its captures' paths, which hold until it is
\ reported red.
: START ( str -- ) {: label:str :}
   PROC-ENV-INHERIT-MISSING
   s" /bin/sh" label GT-POOL-START
   GT-POOL-SEQ @ s" -out.log" GT-POOL-CAPTURE-NAME OUT-PATH GT-PATH OUT-U !
   GT-POOL-SEQ @ s" -err.log" GT-POOL-CAPTURE-NAME ERR-PATH GT-PATH ERR-U ! ;

: BEGIN-CASE ( -- )
   GT-POOL-RESET
   GT-POOL-RED-RESET ;

\ The bytes the action printed on each stream, and its throw.
: CAPTURED ( [ -- ] -- len len n )
   GT-ROOT [: GT-OUT-ROOM ;] [: GT-ERR-ROOM ;] GT-CAPTURE-ACTION ;

\ ---- a child runs to its end with the main thread away ------------------------

: FLOOD$ ( -- str )
   s\" head -c \"$1\" /dev/zero; head -c \"$1\" /dev/zero >&2" ;

\ The scratch is made before the stderr capture, so one there with the scratch
\ gone means removed, not yet to be made.
: FINISHED? ( -- bool )
   ERR$ FS:EXISTS? 0= if false exit then
   0 >IDX GT-POOL-TMP$ FS:EXISTS? 0= ;

: FLOOD-CASE ( -- )
   BEGIN-CASE
   FLOOD$ SCRIPT
   FLOOD FMT:INT$ PROC-ARGV+
   s" flood" START
   [: FINISHED? ;] TEST-WAIT:POLL
   GT-POOL-DRAIN
   s" a child that fills both streams passes" T-LABEL
   GT-POOL-RED# 0 T=
   s" its stdout capture holds every byte" T-LABEL
   OUT$ FS:FILE-SIZE FLOOD T=
   s" its stderr capture holds every byte" T-LABEL
   ERR$ FS:FILE-SIZE FLOOD T= ;

\ ---- a reported child has left nothing running --------------------------------

\ `$1` is the FIFO both processes hold; the one left behind makes `$2` if it
\ outlives its child's report by a minute.
: LEAVE$ ( -- str )
   s\" exec 9>\"$1\"; (exec >/dev/null 2>&1; sleep 60; : >\"$2\") & exit 0" ;

: LEAVE-CASE ( -- )
   BEGIN-CASE
   GT-ROOT FIFO-PATH TEST-FIFO:MAKE {: fifo-u:n rd:fd :}
   s" late" LATE-PATH GT-PATH {: late-u:n :}
   LEAVE$ SCRIPT
   FIFO-PATH fifo-u >str PROC-ARGV+
   LATE-PATH late-u >str PROC-ARGV+
   s" leave" START
   GT-POOL-DRAIN
   s" a child that leaves a process behind passes" T-LABEL
   GT-POOL-RED# 0 T=
   rd TIME:FOREVER MS>N TEST-FIFO:EOF-WITHIN {: ended:n :}
   rd FD>N close
   s" every process it left has ended" T-LABEL
   ended 1 T=
   s" the pool ended them, not their own time" T-LABEL
   LATE-PATH late-u >str FS:EXISTS? TFALSE ;

\ ---- a child held after its exit is named -------------------------------------

\ Stops its reaper, the leader of its group, so its task waits after the exit. The
\ process left behind resumes the reaper once `$1` is there.
: HOLD$ ( -- str )
   SB-RESET
   s\" (until [ -e \"$1\" ]; do sleep 0.01; done; kill -CONT 0) & " SB-APPEND
   s" kill -STOP $(ps -o pgid= -p $$)" SB-APPEND
   SB$ ;

: HELD? ( -- bool )
   0 >IDX GT-POOL-CHILD PHASE:ENDED GT-POOL-PHASE? ;

: RESUME ( -- )
   GO-PATH GO-U @ >str s" " FS:WRITE-ALL ;

\ Only the wait for the held child prints before its reaper goes on.
: PRINTED? ( -- bool )
   FD:STDOUT FS:FD-STAMP nip nip 0 > ;

: RESUMER-RUN ( -- )
   [: [: PRINTED? ;] TEST-WAIT:POLL ;] [: RESUME ;] finally ;

\ Runs captured, so stdout is an empty file as the task starts.
: END-HELD ( -- )
   ['] RESUMER-RUN RESUMER TASK:ACTIVATE
   [: GT-POOL-KILL-ALL ;] [: RESUMER TASK:KILL ;] finally ;

: HELD-LINE ( str -- ) {: text:str :}
   s" a WAIT line names the held child" T-LABEL
   text s" WAIT: held (" STR:STARTS-WITH? TTRUE
   s" it gives the phase that holds it" T-LABEL
   text s"  ms, ended)" STR:CONTAINS? TTRUE ;

: HELD-RUN ( -- )
   HOLD$ SCRIPT
   GO-PATH GO-U @ >str PROC-ARGV+
   s" held" START
   [: HELD? ;] TEST-WAIT:POLL
   [: GT-POOL-LIVE-REPORT ;] CAPTURED
   {: out-u:len err-u:len code:n :}
   s" the live report ends" T-LABEL
   code 0 T=
   0 GT-OUT-BYTES out-u LEN>N >str HELD-LINE
   [: END-HELD ;] CAPTURED
   {: end-u:len end-err-u:len end-code:n :}
   s" the pool ends once the reaper goes on" T-LABEL
   end-code 0 T=
   0 GT-OUT-BYTES end-u LEN>N >str HELD-LINE
   s" the held child passes" T-LABEL
   GT-POOL-RED# 0 T= ;

: HELD-CASE ( -- )
   BEGIN-CASE
   s" go" GO-PATH GT-PATH GO-U !
   [: HELD-RUN ;] [: RESUME ;] finally ;

\ ---- a red child's report ----------------------------------------------------

\ 40000 bytes of stdout: 7232 past GT-POOL-TAIL-CAP.
: RED$ ( -- str )
   s\" head -c 40000 /dev/zero | tr '\\0' x; echo trouble >&2; exit 3" ;

: REPORT ( -- )
   GT-POOL-DRAIN
   GT-POOL-RED-REPORT ;

: RED-CASE ( -- )
   BEGIN-CASE
   RED$ SCRIPT
   s" red" START
   [: REPORT ;] CAPTURED
   {: out-u:len err-u:len code:n :}
   GT-POOL-RED-DIR$ FS:CLEANUP-TREE+
   0 GT-OUT-BYTES out-u LEN>N >str {: text:str :}
   s" the report ends" T-LABEL
   code 0 T=
   s" it names the exit code" T-LABEL
   text s" outcome: exit code: 3" STR:CONTAINS? TTRUE
   s" it says how much of stdout it left out" T-LABEL
   text s" [tail truncated 7232 bytes; full capture: " STR:CONTAINS? TTRUE
   s" it shows stderr" T-LABEL
   text s" trouble" STR:CONTAINS? TTRUE
   s" it names the stdout capture, whole" T-LABEL
   text 0 GT-POOL-RED-OUT$ STR:CONTAINS? TTRUE
   0 GT-POOL-RED-OUT$ FS:FILE-SIZE 40000 T=
   s" it names the stderr capture" T-LABEL
   text 0 GT-POOL-RED-ERR$ STR:CONTAINS? TTRUE
   GT-POOL-RED-RESET ;

: CASES ( -- )
   FLOOD-CASE
   LEAVE-CASE
   HELD-CASE
   RED-CASE ;

public

: MAIN ( -- )
   T-RESET
   s" gate-pool" GT-START
   [: CASES ;] [: GT-POOL-CLEANUP ;] finally
   T-REPORT
   s" gate-pool-test: ok" type cr ;

;package

GATE-POOL-TEST:MAIN
