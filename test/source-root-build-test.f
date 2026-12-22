\ source-root-build-test.f - hb-build runs a program file's top level as `hb
\ --load` does when SOURCE-ROOT:PUSHPATH saves its root, FILE-ROOT! moves to a
\ sibling tree, a require loads from there and POPPATH restores the root for the
\ next require. The program is built cold, then warm after the file required
\ from the sibling tree changes, so the build compiles again the part that
\ request ends (src/core/include.f SAVED-MISS). hb-build is a CLI, so each build
\ is a process of its own.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/time.f

package SOURCE-ROOT-BUILD-TEST
private

PATH-CAP BUFFER: ROOT     variable ROOT-U
PATH-CAP BUFFER: TMP      variable TMP-U
PATH-CAP BUFFER: OUTR     variable OUTR-U   \ the builds' out root, one so the second is warm
PATH-CAP BUFFER: NAMED    variable NAMED-U

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;

\ The path under the root, until the next UNDER.
: UNDER ( str -- str ) {: rel:str :}
   ROOT$ rel NAMED FS:JOIN-PATH NAMED-U !  NAMED NAMED-U @ >str ;

: SHOW ( CMD:command n -- CMD:command ) {: rc:n :}
   s" source-root-build: exited " type rc .
   s" stdout: " type CMD:OUT$ type cr  s" stderr: " type CMD:ERR$ type cr ;

: RUN ( CMD:command str -- CMD:command n ) {: path:str :}
   s" TMPDIR" TMP TMP-U @ >str CMD:ENV+
   s" HABU_OUT" OUTR OUTR-U @ >str CMD:ENV+
   path TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

\ The program saves its root, requires src/o.f from other/, restores its root
\ and requires its own src/m.f, which other/ does not have.
: WRITE-PROGRAM ( -- )
   s" main/src" UNDER FS:MAKE-DIRS  s" other/src" UNDER FS:MAKE-DIRS
   s" main/prog.f" UNDER {: prog:str :}
   prog S\" SOURCE-ROOT:PUSHPATH\ns\" ../other\" SOURCE-ROOT:FILE-ROOT!\n" FS:ATOMIC-WRITE-FILE
   prog S\" require src/o.f\nSOURCE-ROOT:POPPATH\nrequire src/m.f\n" FS:APPEND-FILE
   prog S\" : MAIN ( -- ) OTHER-WORD . MAIN-WORD . ;\n" FS:APPEND-FILE
   s" main/src/m.f" UNDER S\" : MAIN-WORD ( -- n ) 5 ;\n" FS:ATOMIC-WRITE-FILE
   s" other/src/o.f" UNDER S\" : OTHER-WORD ( -- n ) 7 ;\n" FS:ATOMIC-WRITE-FILE ;

\ main/prog.f built and run, with the label for each: what it printed, empty
\ when the build failed.
: BUILT ( CMD:command str str -- CMD:command str ) {: built:str ran:str :}
   built T-LABEL
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   s" main/prog.f" UNDER CMD:ARG+  s" -o" CMD:ARG+  s" main/prog" UNDER CMD:ARG+
   ENGINE-CANDIDATE:PATH$ RUN {: rc:n :}
   rc 0<> if rc SHOW then
   rc 0 T=
   rc 0<> if s" " exit then
   ran T-LABEL
   CMD:RESET  s" main/prog" UNDER RUN {: rc2:n :}
   rc2 0<> if rc2 SHOW then
   rc2 0 T=
   CMD:OUT$ ;

: CASES ( CMD:command -- CMD:command )
   s" a build runs PUSHPATH, FILE-ROOT!, a require, POPPATH and a require"
   s" the program calls the words both requires loaded" BUILT
   S\" 7\n5\n" T$=
   s" other/src/o.f" UNDER S\" : OTHER-WORD ( -- n ) 8 ;\n" FS:ATOMIC-WRITE-FILE
   s" a warm build runs them after the file required from other/ changes"
   s" the program calls the changed word" BUILT
   S\" 8\n5\n" T$= ;

: CHECKS ( -- )
   ROOT$ s" tmp" TMP FS:JOIN-PATH TMP-U !  TMP TMP-U @ >str FS:MAKE-DIRS
   ROOT$ s" out" OUTR FS:JOIN-PATH OUTR-U !  OUTR OUTR-U @ >str FS:MAKE-DIRS
   WRITE-PROGRAM
   [: CASES ;] CMD:WITH-COMMAND ;

: REMOVE-ROOT ( -- ) ROOT$ FS:REMOVE-TREE ;

public

: RUN-ALL ( -- )
   T-RESET
   s" habu-source-root-build" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA ROOT d STR:LEN BYTE-COPY  d STR:LEN ROOT-U !
   ['] CHECKS ['] REMOVE-ROOT finally
   T-REPORT ;

;package

SOURCE-ROOT-BUILD-TEST:RUN-ALL
