\ gate-pool-test.f - focused tests for test/gate-pool.f: a suite item with a
\ 200-byte name runs through the pool, and its failure is reported under the
\ whole name.
\ Run: bin/hb --load test/gate-pool-test.f

require src/core/exit-status.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/engine-candidate.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/test/runner.f
require src/lib/test/suite.f
require test/gate-pool.f

package GATE-POOL-TEST
private

200 constant LONG-U
LONG-U BUFFER: LONG
create SCRIPT PATH-CAP allot
variable SCRIPT-U

: LONG-FILL ( -- )
   LONG-U 0 ?do  i 26 mod [char] a + >U8  LONG i + c!  loop ;

: LONG$ ( -- str )
   LONG LONG-U >str ;

: SCRIPT$ ( -- str )
   SCRIPT SCRIPT-U @ >str ;

\ The item's one file, which fails.
: RED-SRC$ ( -- str )
   SB-RESET
   s\" require src/core/exit-status.f\n" SB-APPEND
   s\" s\" gate-pool-test: red on purpose\" EXIT-STATUS:FAILURE die\n" SB-APPEND
   SB$ ;

: REGISTRY$ ( -- str )
   SB-RESET
   s" TEST:SUITE " SB-APPEND LONG$ SB-APPEND
   s"  " SB-APPEND SCRIPT$ SB-APPEND
   s"  TEST:;SUITE" SB-APPEND
   SB$ ;

\ As test/gate-stdlib-lib.f's runner starts an item, without its engine checks.
: RUN-ITEM ( str -- ) {: label:str :}
   PROC-ENV-RESET
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$ label GT-POOL-START ;

: HOOKS ( -- )
   [: GT-POOL-RESET ;] TEST:SETUP!
   [: drop ;] TEST:TEARDOWN!
   [: GT-POOL-DRAIN ;] TEST:DRAIN!
   [: PROC-ARGV-RESET s" --load" PROC-ARGV+ ;] TEST:ARGS-BEGIN!
   [: PROC-ARGV+ ;] TEST:ARG+!
   [: RUN-ITEM ;] TEST:RUNNER! ;

: RUN-SUITE ( -- )
   TEST:RUN
   GT-POOL-RED-REPORT ;

: HAS? ( str -- bool )
   GT-OUT$ swap STR:CONTAINS? ;

: FAIL-LINE$ ( -- str )
   SB-RESET s" FAIL: " SB-APPEND LONG$ SB-APPEND 10 SB-APPEND-C SB$ ;

: RED-LINE$ ( -- str )
   SB-RESET s" RED: " SB-APPEND LONG$ SB-APPEND s"  kind=" SB-APPEND SB$ ;

: MAIN ( -- )
   T-RESET
   LONG-FILL
   s" habu-gate-pool-test" GT-START
   s" red.f" SCRIPT GT-PATH SCRIPT-U !
   SCRIPT$ RED-SRC$ FS:WRITE-ALL
   TEST:RESET
   REGISTRY$ TEST-EVAL:RC 0 T=
   HOOKS
   [: RUN-SUITE ;] GT-ROOT [: GT-OUT-ROOM ;] [: GT-ERR-ROOM ;] GT-CAPTURE-ACTION
   {: outu:len erru:len rc:n :}
   GT-POOL-RED# 0 > if GT-POOL-RED-DIR$ FS:REMOVE-TREE then
   GT-POOL-CLEANUP
   outu LEN>N GT-OUT-U !
   s" the item with a 200-byte name runs and goes red under its whole name" T-LABEL
   rc 0 T=
   TEST:ITEMS-RUN 1 T=
   GT-POOL-RED# 1 T=
   FAIL-LINE$ HAS? TTRUE
   RED-LINE$ HAS? TTRUE
   T-REPORT ;

MAIN

;package
