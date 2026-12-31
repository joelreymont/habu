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
require tools/lint/text.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/content-key.f
require src/lib/time.f

package STDLIB-GATE

TYPED-VARIABLE ANY-ENGINE bool         \ `--any-engine` came first: no engine check

: SUITE-USAGE ( -- )
   s" usage: bin/hb --load test/run.f [-- [--any-engine] test-name ...]" EXIT-STATUS:USAGE die ;

: SUITE-CHECK-ARGS ( -- )
   ARGC 3 > if 3 SCRIPT-SEP? 0= if SUITE-USAGE then then
   SCRIPT-ARGC 0 > if 0 SCRIPT-ARGV$ s" --any-engine" STR:= else false then ANY-ENGINE !
   SCRIPT-ARGC  ANY-ENGINE @ if 1 else 0 then ?do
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
   s" TMPDIR" GETENV drop {: t:str :}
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

\ A run stops before any suite when a file `bin/hb --sources` lists has another
\ SHA-256 now, naming both digests and the first file that differs.
create TREE-SUM 64 allot
create FILE-HEX 64 allot
create FILE-DG 32 allot
create FILE-CTX SHA256-FILE-CTX-BYTES allot

\ The line at the offset in the text: its SHA-256, its path and the next line's offset.
: LINE-AT ( str n -- str str n ) {: t:str at:n :}
   t 10 at STR:SPLIT-NEXT drop {: line:str next:n :}
   line STR:LEN 65 > if
      line 0 64 STR:SLICE  line 65 line STR:LEN 65 - STR:SLICE
   else  line STR:DATA 0 >str  line  then
   next ;

\ Each listed path with its bytes' digest, into the fold.
: TREE-FOLD ( CONTENT-KEY:fold str n -- CONTENT-KEY:fold ) {: t:str first:n :}
   first begin dup t STR:LEN < while
      t swap LINE-AT {: _hex:str path:str next:n :}
      FILE-CTX path FILE-DG SHA256-FILE-IN dup 0<> if throw then drop
      path CONTENT-KEY:TEXT+  FILE-DG CONTENT-KEY:DIGEST+
      next
   repeat drop ;

\ The checkout's digest into TREE-SUM; false when a file cannot be read.
: TREE-SUM? ( str n -- bool ) {: t:str first:n :}
   [: [: t first TREE-FOLD TREE-SUM CONTENT-KEY:FINAL-HEX ;] CONTENT-KEY:WITH-FOLD ;]
   catch 0= ;

\ The first file whose SHA-256 in the checkout is not the line's, or cannot be read.
: FIRST-DIFFERING ( str n -- str bool ) {: t:str first:n :}
   first begin dup t STR:LEN < while
      t swap LINE-AT {: hex:str path:str next:n :}
      FILE-CTX path FILE-HEX SHA256-FILE-HEX-IN 0<> if path true exit then
      FILE-HEX 64 >str hex STR:= 0= if path true exit then
      next
   repeat drop
   t STR:DATA 0 >str false ;

: ERR ( str -- ) 2 swap write drop ;

: ENGINE-HELP ( -- )
   s" build bin/hb from this checkout (docs/bootstrap.md), or put --any-engine before the test names to run the suites on it as it is"
   EXIT-STATUS:DATAERR die ;

: NO-SOURCES ( -- )
   s\" test/run.f: `bin/hb --sources` gives no sources digest: bin/hb was built by an hb that records no sources, or is no engine\n" ERR
   s" build bin/hb again with the bin/hb built from this checkout (a second stage), or put --any-engine before the test names to run the suites on it as it is"
   EXIT-STATUS:DATAERR die ;

: SAME-SOURCES ( str -- ) {: out:str :}
   out 10 0 STR:SPLIT-NEXT drop {: sum:str first:n :}
   sum STR:LEN 64 <> if NO-SOURCES then
   out first FIRST-DIFFERING {: path:str differs:bool :}
   differs 0= if exit then
   out first TREE-SUM? {: read:bool :}
   s\" test/run.f: bin/hb was not built from this checkout's sources\n  bin/hb's sources digest: " ERR
   sum ERR
   s\" \n  the checkout's digest:  " ERR
   read if TREE-SUM 64 >str else s" none, a file cannot be read" then ERR
   s\" \n  the first file that differs: " ERR  path ERR
   s\" \n" ERR
   ENGINE-HELP ;

: ENGINE-ASK ( CMD:command -- CMD:command )
   s" --sources" CMD:ARG+
   PRODUCT-SPAWN$ TIME:FOREVER CMD:RUN-OUTCOME
   MATCH PROCESS:ending
      exited OF 0= if CMD:OUT$ SAME-SOURCES else NO-SOURCES then ENDOF
      signaled OF drop NO-SOURCES ENDOF
      timeout OF NO-SOURCES ENDOF
   ;MATCH ;

: SUITE-CHECK-ENGINE ( -- )
   ANY-ENGINE @ if exit then
   [: ENGINE-ASK ;] CMD:WITH-COMMAND ;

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

\ The text runs tools/hb-build.f or holds its builder.
: BUILDER? ( str -- bool ) {: t:str :}
   t s\" s\" tools/hb-build.f\"" STR:CONTAINS?
   t s" require tools/hb-build-core.f" STR:CONTAINS? or ;

\ A file a chosen suite loads builds.
: BUILDS? ( -- bool )
   LOAD-GRAPH:FILE-COUNT 0 ?do
      i LOAD-GRAPH:FILE$ LINT-SOURCE:LOAD
      LINT-SOURCE:TEXT BUILDER? if unloop true exit then
   loop
   false ;

create FILL-EXE PATH-CAP allot

\ Compiles Habu's own files into the run's out root, which suites that start
\ together would each compile. Into a root that holds them it only links.
: FILL ( CMD:command -- CMD:command )
   s" fill" FILL-EXE GT-PATH {: u:n :}
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   s" test/fixtures/file-objects/bare-main.f" CMD:ARG+
   s" -o" CMD:ARG+  FILL-EXE u >str CMD:ARG+
   PRODUCT-ENGINE$ TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N
   0= if exit then
   CMD:OUT$ ERR  CMD:ERR$ ERR
   s" test/run.f: the build that fills the run's out root failed" EXIT-STATUS:FAILURE die ;

\ The entry guard walks the load graph LOAD-GRAPH:READ read and rejects the
\ registry before anything starts: this hook runs outside the catch around the
\ suites.
: SUITE-SETUP ( -- )
   SUITE-CHECK-ARGS
   SUITE-CHECK-TMPDIR
   SUITE-CHECK-ENGINE
   LOAD-GRAPH:READ
   ENTRY-GUARD:CHECK
   GT-POOL-CATCH-SIGNALS
   s" habu-native-suite" GT-START
   GT-POOL-RESET
   BUILDS? if [: FILL ;] CMD:WITH-COMMAND then ;

: SUITE-DRAIN ( -- )
   GT-POOL-DRAIN ;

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
   [: SUITE-HB-RUN ;] TEST:RUNNER! ;

public

: MAIN ( -- )
   SUITE-INSTALL-HOOKS
   TEST:RESET ;

;package
