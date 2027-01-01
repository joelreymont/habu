\ map-limit-tables-test.f - a build at its process's mapping limit, where Linux
\ refuses to unmap part of a mapping, grows the engine's own tables: a
\ definition's text, and the index and rows of the address cells it declares.
\ Only a build declares address cells, and the limit is the build's alone, so
\ the case is a spawned one of test/fixtures/map-limit-tables.f.
HB-TARGET-LINUX? ?TARGET
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/time.f
require src/lib/test/assert.f

package MAP-LIMIT-TABLES-TEST

PATH-CAP BUFFER: DIR     variable DIR-U
PATH-CAP BUFFER: PROG

: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PROG$ ( -- str ) DIR$ s" tables" PROG FS:JOIN-PATH  PROG swap >str ;

\ The status is 0, or both streams are shown.
: RAN ( CMD:command str -- CMD:command )
   TIME:FOREVER CMD:RUN-OUTCOME PROCESS:ENDING>RC RC>N {: rc:n :}
   rc 0<> if CMD:OUT$ type cr  CMD:ERR$ type cr then
   rc 0 T= ;

: BUILD ( CMD:command -- CMD:command )
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   s" test/fixtures/map-limit-tables.f" CMD:ARG+
   s" -o" CMD:ARG+  PROG$ CMD:ARG+
   s" a build at its mapping limit grows the engine's tables" T-LABEL
   ENGINE-CANDIDATE:PATH$ RAN ;

: PRINTS ( CMD:command -- CMD:command )
   CMD:RESET
   s" the built program runs" T-LABEL  PROG$ RAN
   s" the old text, index and rows gave their pages back" T-LABEL
   CMD:OUT$ S\" -1\n111\n41\n42\n" STR:= TTRUE ;

: CASES ( -- ) [: BUILD PRINTS ;] CMD:WITH-COMMAND ;
: REMOVE ( -- ) DIR$ FS:REMOVE-TREE ;

public

: RUN ( -- )
   T-RESET
   s" habu-map-limit-tables" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   ['] CASES ['] REMOVE finally
   T-REPORT ;

;package

MAP-LIMIT-TABLES-TEST:RUN
