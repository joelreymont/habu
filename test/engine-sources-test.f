\ engine-sources-test.f - test/run.f's setup stops a run whose bin/hb was not
\ built from the checkout's sources, naming the first file that differs, and
\ `--any-engine` runs it. A copy of the checkout's src/ and tools/, with the
\ candidate as its bin/hb, runs test/run.f's adapter on a one-suite registry
\ (test/engine-sources-root.f); then a source of the copy is edited. Each run is
\ a process of its own: the setup under test runs once per run. Last, the copy's
\ engine build is rejected once a source's stamp moves after the build read it.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/tree-copy.f
require src/lib/time.f

package ENGINE-SOURCES-TEST
private

PATH-CAP BUFFER: ROOT     variable ROOT-U
PATH-CAP BUFFER: JOINED
create SUM 64 allot                       \ the copy's engine's sources digest

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;

\ The path of name under the test's directory, in JOINED.
: AT$ ( str -- str ) {: s:str :}
   ROOT$ s JOINED FS:JOIN-PATH {: ju:n :}
   JOINED ju >str ;

: SHOW ( CMD:command n -- CMD:command ) {: rc:n :}
   s" engine-sources: exited " type rc .
   s" stdout: " type CMD:OUT$ type cr  s" stderr: " type CMD:ERR$ type cr ;

\ The copy's engine runs the argv staged after the program, in the copy, and
\ answers its status.
: RUN-IN-COPY ( CMD:command -- CMD:command n )
   s" TMPDIR" s" tmp" AT$ CMD:ENV+
   s" tree" AT$ CMD:CWD!
   s" tree/bin/hb" AT$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

\ The copy's root runs, with the argument after `--` when there is one.
: RUN-ROOT ( CMD:command str -- CMD:command n ) {: arg:str :}
   CMD:RESET
   s" --load" CMD:ARG+  s" test/engine-sources-root.f" CMD:ARG+
   arg STR:LEN 0 > if s" --" CMD:ARG+  arg CMD:ARG+ then
   RUN-IN-COPY ;

: TAKE-SUM ( CMD:command -- CMD:command )
   CMD:RESET  s" --sources" CMD:ARG+
   RUN-IN-COPY {: rc:n :}
   rc 0<> if rc SHOW then
   CMD:OUT$ {: out:str :}
   out STR:LEN 64 min {: n:n :}
   out STR:DATA SUM n BYTE-COPY ;

: RUN-BUILD ( CMD:command -- CMD:command n )
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   s" --engine" CMD:ARG+  s" -o" CMD:ARG+  s" built-hb" AT$ CMD:ARG+
   s" HABU_OUT" s" out" AT$ CMD:ENV+
   RUN-IN-COPY ;

\ The copy's tools/hb-build-lib.f, which the engine build loads after
\ src/habu/runtime.f, changes runtime.f's mode, which moves its stamp.
: MOVE-STAMP ( -- )
   s" tree/tools/hb-build-lib.f" AT$
   s\" \nrequire src/lib/fs-mutate.f\ns\" src/habu/runtime.f\" FS:CHMOD-X\n" FS:APPEND-FILE ;

: RAN? ( CMD:command -- CMD:command bool )
   CMD:OUT$ s" suites: ran 1 of 1" STR:CONTAINS? ;

: CASES ( CMD:command -- CMD:command )
   TAKE-SUM
   s" the copy's engine runs the copy's suite" T-LABEL
   s" " RUN-ROOT {: rc:n :}
   rc 0<> if rc SHOW then
   rc 0 T=  RAN? TTRUE
   s" tree/src/habu/main.f" AT$ s\" \n\\ engine-sources\n" FS:APPEND-FILE
   s" an edited source stops the run before its suite, naming the file and both digests" T-LABEL
   s" " RUN-ROOT {: stale:n :}
   stale EXIT-STATUS:DATAERR <> if stale SHOW then
   stale EXIT-STATUS:DATAERR T=  RAN? TFALSE
   CMD:ERR$ s" the first file that differs: src/habu/main.f" STR:CONTAINS? TTRUE
   CMD:ERR$ SUM 64 >str STR:CONTAINS? TTRUE
   CMD:ERR$ s" the checkout's digest:  " STR:CONTAINS? TTRUE
   s" --any-engine runs the edited copy's suite" T-LABEL
   s" --any-engine" RUN-ROOT {: any:n :}
   any 0<> if any SHOW then
   any 0 T=  RAN? TTRUE
   s" a source whose stamp moves after the engine build read it rejects the build" T-LABEL
   MOVE-STAMP
   RUN-BUILD {: moved:n :}
   moved EXIT-STATUS:DATAERR <> if moved SHOW then
   moved EXIT-STATUS:DATAERR T=
   CMD:ERR$ s" `src/habu/runtime.f` changed after the build read it" STR:CONTAINS? TTRUE ;

: COPY-ADAPTER ( str -- ) s" tree" AT$ TREE-COPY:FILE ;

: CHECKS ( -- )
   s" tree" AT$ TREE-COPY:BUILD-SOURCES
   s" test/gate-stdlib-lib.f" COPY-ADAPTER
   s" test/gate-pool.f" COPY-ADAPTER
   s" test/gate-entry-guard.f" COPY-ADAPTER
   s" test/load-graph.f" COPY-ADAPTER
   s" test/load-refs.f" COPY-ADAPTER
   s" test/engine-sources-root.f" COPY-ADAPTER
   s" test/engine-sources-row.f" COPY-ADAPTER
   s" tree/bin" AT$ FS:MAKE-DIRS
   ENGINE-CANDIDATE:PATH$ s" tree/bin/hb" AT$ FS:COPY-FILE-STREAM
   s" tree/bin/hb" AT$ FS:CHMOD-X
   s" tmp" AT$ FS:MAKE-DIRS
   [: CASES ;] CMD:WITH-COMMAND ;

: REMOVE-ROOT ( -- ) ROOT$ FS:REMOVE-TREE ;

public

: RUN ( -- )
   T-RESET
   s" habu-engine-sources" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA ROOT d STR:LEN BYTE-COPY  d STR:LEN ROOT-U !
   ['] CHECKS ['] REMOVE-ROOT finally
   T-REPORT ;

;package

ENGINE-SOURCES-TEST:RUN
