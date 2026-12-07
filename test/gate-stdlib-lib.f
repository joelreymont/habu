\ gate-stdlib-lib.f - adapter from the native suite registry to bin/hb.

require src/core/exit-status.f
require src/lib/string.f
require src/lib/test/suite.f
require src/lib/test/runner.f
require src/lib/process-argv.f
require src/lib/process-env.f
require test/gate-pool.f
require test/load-graph.f
require test/gate-entry-guard.f
require src/lib/process.f

package STDLIB-GATE

: SUITE-USAGE ( -- )
   s" usage: bin/hb --load test/run.f [-- test-name ...]" EXIT-STATUS:USAGE die ;

: SUITE-CHECK-ARGS ( -- )
   ARGC 3 > if 3 SCRIPT-SEP? 0= if SUITE-USAGE then then
   SCRIPT-ARGC 0 ?do
      i SCRIPT-ARGV$ {: a:str :}
      a TEST:ONLY 0= if
         2 s" test/run.f: no test named " write drop
         2 a write drop
         2 S\" \n" write drop
         SUITE-USAGE
      then
   loop ;

\ A scratch directory inside the source tree is the tree's: the loader takes a
\ test's scratch file for one of the tree's, and the tests of files outside the
\ tree fail.
: SUITE-CHECK-TMPDIR ( -- )
   s" TMPDIR" GETENV {: t:str :}
   t STR:LEN 0= if exit then
   SOURCE-ROOT:ENGINE$ {: e:str :}
   t SOURCE-ROOT:CANONICAL drop {: c:str :}
   c e STR:STARTS-WITH? 0= if exit then
   c STR:LEN e STR:LEN > if c STR:DATA e STR:LEN + c@ [char] / <> if exit then then
   2 s" test/run.f: TMPDIR `" write drop  2 c write drop
   2 s" ` lies inside the source tree `" write drop  2 e write drop
   2 S\" `: tests of files outside the tree would find their scratch files inside it\n" write drop
   s" set TMPDIR to a directory outside the source tree" EXIT-STATUS:USAGE die ;

\ The spawn path is relative, as the gate runs in the checkout; the variable is
\ absolute: ENGINE-CANDIDATE:PATH$ joins a relative one to its reader's own CWD.
: PRODUCT-SPAWN$ ( -- str )
   s" bin/hb" ;

: PRODUCT-ENGINE$ ( -- str )
   PROCESS:OWN-PATH ;

\ HABU_UNDER_TEST (read first by src/lib/engine-candidate.f) names the product engine to an
\ item's children, and HABU_LOG_LEVEL info keeps the runner's level from their
\ logs; both set before the inherit, which skips a name already present.
: SUITE-ENV ( -- )
   PROC-ENV-RESET
   s" HABU_UNDER_TEST" PRODUCT-ENGINE$ PROC-ENV+
   s" HABU_LOG_LEVEL" s" info" PROC-ENV+
   PROC-ENV-INHERIT-MISSING ;

\ The registry feeds a suite's argv right before it offers the suite (src/lib/test/suite.f
\ ITEM-RUN-FILE), so the tokens are staged as they come. Every argv entry goes
\ through as written, so a suite measures what `bin/hb --load <file>` measures.
: SUITE-ARGS-BEGIN ( -- )
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+ ;

: SUITE-ARG+ ( str -- )
   PROC-ARGV+ ;

: SUITE-HB-RUN ( str -- ) {: label:str :}
   SUITE-ENV
   PRODUCT-SPAWN$ label GT-POOL-START ;

: SUITE-HB-RUN-STDIN ( str str -- ) {: in:str label:str :}
   SUITE-ENV
   PRODUCT-SPAWN$ label in GT-POOL-START-STDIN ;

\ The entry guard walks the load graph LOAD-GRAPH:READ read and rejects the
\ registry before anything starts: this hook runs outside the catch around the
\ suites.
: SUITE-SETUP ( -- )
   SUITE-CHECK-ARGS
   SUITE-CHECK-TMPDIR
   LOAD-GRAPH:READ
   ENTRY-GUARD:CHECK
   GT-POOL-CATCH-SIGNALS
   s" habu-native-suite" GT-START
   GT-POOL-RESET ;

: SUITE-DRAIN ( -- )
   GT-POOL-DRAIN-SOFT ;

\ The pool drains softly between groups, so every suite runs whatever went red
\ before it; the red set is reported once here, with exit codes, and decides the
\ exit status. Cleanup runs before the red die ends the process, else each red
\ run leaves its pool root in /tmp; every red suite's output and capture names are
\ already on stdout. A throwing cleanup is named GT-POOL-CLEANUP.
: SUITE-FINISH ( n -- ) {: rc:n :}
   s" suites: ran " type TEST:ITEMS-RUN GT-U-TYPE
   s"  of " type TEST:ITEMS-REGISTERED GT-U-TYPE cr
   GT-POOL-RED-REPORT
   GT-POOL-CLEANUP
   GT-POOL-SIGNAL-CHECK
   rc 0 <> if exit then                 \ the body threw: the framework rethrows that code
   GT-POOL-RED# 0 > if s" test pool failed" EXIT-STATUS:FAILURE die then ;

: SUITE-INSTALL-HOOKS ( -- )
   [: SUITE-SETUP ;] TEST:SETUP!
   [: SUITE-FINISH ;] TEST:TEARDOWN!
   [: SUITE-DRAIN ;] TEST:DRAIN!
   [: SUITE-ARGS-BEGIN ;] TEST:ARGS-BEGIN!
   [: SUITE-ARG+ ;] TEST:ARG+!
   [: SUITE-HB-RUN ;] TEST:RUNNER!
   [: SUITE-HB-RUN-STDIN ;] TEST:STDIN-RUNNER! ;

public

: MAIN ( -- )
   SUITE-INSTALL-HOOKS
   TEST:RESET ;

;package
