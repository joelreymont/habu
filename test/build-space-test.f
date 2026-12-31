\ build-space-test.f - a build in an hb whose own data passes BUILD-OFF: hb
\ loads a file that allots 2 GiB, past BUILD-OFF and past
\ FIXED-LAYOUT:DATA-LOW, then hb-build builds a program, so the linker's space
\ opens above hb's data (src/habu/linker.f MAP) and the program's data
\ addresses take the three-word form on Linux arm64. The program prints a
\ variable its top level set and a string. hb-build is a CLI, so the build is
\ a process of its own.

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

package BUILD-SPACE-TEST
private

PATH-CAP BUFFER: ROOT     variable ROOT-U
PATH-CAP BUFFER: TMP      variable TMP-U
\ hb's 2 GiB move the start of a build's data, so its objects serve no other build.
PATH-CAP BUFFER: OUTR     variable OUTR-U
PATH-CAP BUFFER: NAMED    variable NAMED-U

: ROOT$ ( -- str ) ROOT ROOT-U @ >str ;

\ The path under the root, until the next UNDER.
: UNDER ( str -- str ) {: rel:str :}
   ROOT$ rel NAMED FS:JOIN-PATH NAMED-U !  NAMED NAMED-U @ >str ;

: SHOW ( CMD:command n -- CMD:command ) {: rc:n :}
   s" build-space: exited " type rc .
   s" stdout: " type CMD:OUT$ type cr  s" stderr: " type CMD:ERR$ type cr ;

: RUN ( CMD:command str -- CMD:command n ) {: path:str :}
   s" TMPDIR" TMP TMP-U @ >str CMD:ENV+
   s" HABU_OUT" OUTR OUTR-U @ >str CMD:ENV+
   path TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: WRITE-FILES ( -- )
   s" big.f" UNDER S\" $80000000 allot\n" FS:ATOMIC-WRITE-FILE
   s" prog.f" UNDER S\" variable BS-V\n4242 BS-V !\n" FS:ATOMIC-WRITE-FILE
   s" prog.f" UNDER S\" : MAIN ( -- ) BS-V @ . s\" bs-text\" type cr ;\n" FS:APPEND-FILE ;

: CASES ( CMD:command -- CMD:command )
   s" hb holding 2 GiB of its own data builds a program" T-LABEL
   CMD:RESET
   s" --load" CMD:ARG+  s" big.f" UNDER CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   s" prog.f" UNDER CMD:ARG+  s" -o" CMD:ARG+  s" prog" UNDER CMD:ARG+
   ENGINE-CANDIDATE:PATH$ RUN {: rc:n :}
   rc 0<> if rc SHOW then
   rc 0 T=
   rc 0<> if exit then
   s" the program prints its variable and its string" T-LABEL
   CMD:RESET  s" prog" UNDER RUN {: ran:n :}
   ran 0<> if ran SHOW then
   ran 0 T=
   CMD:OUT$ S\" 4242\nbs-text\n" T$= ;

: CHECKS ( -- )
   ROOT$ s" tmp" TMP FS:JOIN-PATH TMP-U !  TMP TMP-U @ >str FS:MAKE-DIRS
   ROOT$ s" out" OUTR FS:JOIN-PATH OUTR-U !  OUTR OUTR-U @ >str FS:MAKE-DIRS
   WRITE-FILES
   [: CASES ;] CMD:WITH-COMMAND ;

: REMOVE-ROOT ( -- ) ROOT$ FS:REMOVE-TREE ;

public

: RUN-ALL ( -- )
   T-RESET
   s" habu-build-space" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA ROOT d STR:LEN BYTE-COPY  d STR:LEN ROOT-U !
   ['] CHECKS ['] REMOVE-ROOT finally
   T-REPORT ;

;package

BUILD-SPACE-TEST:RUN-ALL
