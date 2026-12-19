\ A checker probe a program's build-time code calls runs in hb's checker. A
\ program build compiles its own copy of the checker, whose state is never
\ opened, so that copy's CHECK!, CHECK-CANDIDATE! and CHECK-QUIET-CANDIDATE!
\ hand the probe to the checker that owns the source
\ (CHECKER-OWNER-ABI:PROBE-OFF). A copy that runs the probe itself reads hb's
\ records against its own base, and the build stops at a false
\ E-BAD-STORED-SIGNATURE for `dup`. The program builds for the host, whose
\ build runs the tree's code in hb's process, and for one other target, whose
\ build runs a copy compiled apart, each in a fresh output directory, since a
\ warm build does not run the program's top level again; each build prints the
\ verdicts its probes gave and stops at nothing.
require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/process.f
require src/lib/time.f

package PROBE-OWNER
private

PATH-CAP BUFFER: ROOT  variable ROOT-U
PATH-CAP BUFFER: DIR  variable DIR-U
PATH-CAP BUFFER: SOURCE  variable SOURCE-U
PATH-CAP BUFFER: EXE  variable EXE-U

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: SOURCE$ ( -- str ) SOURCE SOURCE-U @ >str ;
: EXE$ ( -- str ) EXE EXE-U @ >str ;

\ One probe of each kind: an accepted candidate, a rejected quiet candidate and
\ an accepted CHECK!.
: PROGRAM-SRC ( -- str )
   s\" : T ( -- ) s\" X ( n -- n n ) dup\" CHECK-CANDIDATE! . s\" Y ( n -- n n n ) dup\" CHECK-QUIET-CANDIDATE! . s\" Z ( n -- n n ) dup\" CHECK! . ;\nT\n: MAIN ( -- ) ;\n" ;

\ The target's directory under the root, which holds its source, its program
\ and its HABU_OUT.
: CASE-DIR! ( str -- ) {: target:str :}
   ROOT$ target DIR FS:JOIN-PATH DIR-U !
   DIR$ FS:MAKE-DIRS
   DIR$ s" program.f" SOURCE FS:JOIN-PATH SOURCE-U !
   DIR$ s" program" EXE FS:JOIN-PATH EXE-U ! ;

\ Builds the program for the target, "" for the host, and answers the build's
\ status.
: BUILD ( CMD:command str -- CMD:command n ) {: target:str :}
   target STR:LEN 0= if s" host" else target then CASE-DIR!
   SOURCE$ PROGRAM-SRC FS:WRITE-ALL
   CMD:RESET
   s" --load" CMD:ARG+ s" tools/hb-build.f" CMD:ARG+ s" --" CMD:ARG+
   target STR:LEN 0 > if s" --target" CMD:ARG+ target CMD:ARG+ then
   SOURCE$ CMD:ARG+ s" -o" CMD:ARG+ EXE$ CMD:ARG+
   s" HABU_OUT" DIR$ CMD:ENV+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

\ The build printed the verdicts first, wrote its program and said nothing on
\ stderr.
: CLEAN ( CMD:command n -- CMD:command ) {: rc:n :}
   DIR$ T-LABEL
   CMD:OUT$ s\" -1\n0\n-1\n" STR:STARTS-WITH? TTRUE
   CMD:OUT$ s" hb-build OK: " STR:CONTAINS? TTRUE
   CMD:ERR$ s" " T$=
   rc 0 T= ;

: TARGET ( CMD:command str -- CMD:command ) {: target:str :}
   target BUILD CLEAN ;

: CHECK ( -- )
   [: s" " TARGET
      HB-TARGET-WINDOWS? if s" linux-x86-64" else s" windows-x86-64" then TARGET ;]
   CMD:WITH-COMMAND ;

public
: RUN ( -- )
   T-RESET
   s" habu-probe-owner" FS:MKTEMP-DIR {: dir:str :}
   dir STR:DATA ROOT dir STR:LEN BYTE-COPY
   dir STR:LEN ROOT-U !
   ['] CHECK [: ROOT$ FS:REMOVE-TREE ;] finally
   T-REPORT ;

;package

PROBE-OWNER:RUN
