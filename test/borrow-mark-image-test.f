\ borrow-mark-image-test.f - a field's `&` mark survives an image: an hb built
\ with --repl and --read-back-facts over a source declaring a STRUCTURE whose
\ field's quotation type marks an input builds, so every facts text reads
\ back, and in that hb XREF of the accessor, and of a word typed in that
\ reads the field, which names the family the image's type entry carries
\ (its `B` row), print the mark on the input it marks.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/time.f

package BORROW-MARK-IMAGE

PATH-CAP BUFFER: DIR     variable DIR-U
PATH-CAP BUFFER: SOURCE  variable SOURCE-U
PATH-CAP BUFFER: IMAGE   variable IMAGE-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: SOURCE$ ( -- str ) SOURCE SOURCE-U @ >str ;
: IMAGE$ ( -- str ) IMAGE IMAGE-U @ >str ;

: PREPARE ( -- )
   s" habu-borrow-mark-image" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   DIR$ s" main.f" SOURCE FS:JOIN-PATH SOURCE-U !
   DIR$ s" image" IMAGE FS:JOIN-PATH IMAGE-U ! ;

: REMOVE ( -- ) DIR$ FS:REMOVE-TREE ;

: BUILD ( CMD:command -- CMD:command n )
   SOURCE$
   S\" package BMI\npublic\nSTRUCTURE bx DERIVE addr FIELD cb [ n &str -- n ] ;STRUCTURE\n;package\n: MAIN ( -- ) ;\n"
   FS:WRITE-ALL
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   s" --repl" CMD:ARG+  s" --read-back-facts" CMD:ARG+
   SOURCE$ CMD:ARG+  s" -o" CMD:ARG+  IMAGE$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: SESSION ( CMD:command str -- CMD:command n ) {: text:str :}
   CMD:RESET  text CMD:IN!
   IMAGE$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: OUT-HAS ( CMD:command str -- CMD:command ) {: want:str :}
   CMD:OUT$ want STR:CONTAINS? {: ok:bool :}
   ok 0= if CMD:OUT$ type cr CMD:ERR$ type cr then
   ok TTRUE ;

: CASES ( CMD:command -- CMD:command )
   s" the image builds and reads its facts back" T-LABEL
   BUILD {: rc:n :}
   rc 0<> if CMD:ERR$ type cr then
   rc 0 T=
   rc 0<> if exit then
   s" the image's accessor and a word reading its field print the mark" T-LABEL
   S\" XREF BMI-BX:CB\n: BM-RD BMI-BX:CB @ ;\nXREF BM-RD\n" SESSION 0 T=
   s" effect ( ^bmi:bx -- ^[ n &str -- n ] )" OUT-HAS
   s" -- [ A n &str -- A n" OUT-HAS ;

: RUN ( -- )
   T-RESET
   PREPARE
   [: [: CASES ;] CMD:WITH-COMMAND ;] ['] REMOVE finally
   T-REPORT ;

RUN

;package
