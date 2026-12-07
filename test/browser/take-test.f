\ take-test.f - test/browser/take.f's module under bun: a delivery a turn takes
\ with BROWSER-EVENT:TAKE (src/lib/browser/event.f) outlives the turn, and the
\ module frees it in a later one. The module is built by tools/hb-build.f and
\ validated by wasm-tools; test/wasm/device.f runs it.

require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/test/assert.f
require test/wasm/harness.f
require test/browser/memory.f
require src/lib/time.f

package BROWSER-TAKE-TEST
private

4096 constant CAP
CAP BUFFER: OUT
CAP BUFFER: ERR
variable OUT-U
variable ERR-U
PATH-CAP BUFFER: EXE
PATH-CAP BUFFER: DIR
variable DIR-U
PATH-CAP BUFFER: MOD
variable MOD-U

: ARG+ ( str -- ) PROC-ARGV+ ;

: SPAWN ( str -- n )
   OUT CAP >LEN ERR CAP >LEN TIME:FOREVER
   RUN-ARGV-CAPTURE-OUTCOME PROCESS:ENDING>RC RC>N
   {: outu:len erru:len rc:n :}
   outu LEN>N OUT-U ! erru LEN>N ERR-U ! rc ;

: SETUP ( -- )
   s" browser-take" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY d STR:LEN DIR-U !
   s" browser take: module in " type d type cr
   d s" take.wasm" MOD FS:JOIN-PATH MOD-U ! ;

: BUILD ( -- n )
   s" test/browser/take.f" MOD MOD-U @ >str WASM-HARNESS:BUILD ;

\ host-cli.mjs on the module with the typed texts, run by bun.
: HOST ( str str -- n )
   {: a:str b:str :}
   PROC-ARGV-RESET
   s" src/lib/browser/host-cli.mjs" ARG+ MOD MOD-U @ >str ARG+
   s" --typed" ARG+ a ARG+  s" --typed" ARG+ b ARG+
   s" bun" EXE RESOLVE-EXECUTABLE {: u:n :}
   EXE u >str SPAWN ;

\ taken: typed "take" answers the text in its taken pages after its run, with
\ DELIVERY and the event's fields as they were before TAKE; the next typed turn,
\ whose delivery HANDLE frees, reads "take" back from those pages.
: TAKEN-CASE ( -- )
   s" take" s" next" HOST {: rc:n :}
   s" taken: the taken pages answer its text after the run and in the next turn" T-LABEL
   OUT OUT-U @ >str S\" hello\ntext take\ntext held take\n" T$=
   s" taken: DELIVERY and the event's fields read the same after TAKE" T-LABEL
   ERR ERR-U @ >str s" " T$=
   rc 0 T= ;

\ thrown: typed "boom" takes its delivery and throws 93; the next turn still
\ reads "boom" from it.
: THROWN-CASE ( -- )
   s" boom" s" next" HOST {: rc:n :}
   s" thrown: a turn that throws after TAKE leaves its delivery taken" T-LABEL
   OUT OUT-U @ >str S\" hello\ntext held boom\n" T$=
   ERR ERR-U @ >str S\" throw 93\n" T$=
   rc 1 T= ;

public

\ freed: four take-then-free cycles end with the memory one does, so the taken
\ pages are freed and a turn after a take frees its own delivery.
: RUN ( -- )
   T-RESET SETUP
   s" browser take fixture builds" T-LABEL
   BUILD {: rc:n :}
   rc 0 T=
   rc 0<> if ERR ERR-U @ >str type cr T-REPORT exit then
   s" browser take fixture validates" T-LABEL
   MOD MOD-U @ >str WASM-HARNESS:VALID? TTRUE
   TAKEN-CASE
   THROWN-CASE
   s" four take-then-free cycles end with the memory one does"
      MOD MOD-U @ >str [: s" --typed" ARG+ s" take" ARG+ s" --typed" ARG+ s" next" ARG+ ;]
      BROWSER-MEMORY-TEST:FREED
   T-REPORT ;

;package

BROWSER-TAKE-TEST:RUN
