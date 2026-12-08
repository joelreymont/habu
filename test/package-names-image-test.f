\ package-names-image-test.f - the private words are in an hb built with
\ --repl and a word or type of their names is typed into it: the image's
\ package keeps one set of names across its sections.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/time.f

package PACKAGE-NAMES-IMAGE

PATH-CAP BUFFER: DIR     variable DIR-U
PATH-CAP BUFFER: SOURCE  variable SOURCE-U
PATH-CAP BUFFER: IMAGE   variable IMAGE-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: SOURCE$ ( -- str ) SOURCE SOURCE-U @ >str ;
: IMAGE$ ( -- str ) IMAGE IMAGE-U @ >str ;

: PREPARE ( -- )
   s" habu-package-names" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   DIR$ s" main.f" SOURCE FS:JOIN-PATH SOURCE-U !
   DIR$ s" image" IMAGE FS:JOIN-PATH IMAGE-U ! ;

: REMOVE ( -- ) DIR$ FS:REMOVE-TREE ;

: BUILD ( CMD:command -- CMD:command n )
   SOURCE$
   S\" package SAI\n: F ( n -- n ) 1 + ;\n: BOX-X ( -- n ) 1 ;\n;package\n: MAIN ( -- ) ;\n"
   FS:WRITE-ALL
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   s" --repl" CMD:ARG+  SOURCE$ CMD:ARG+  s" -o" CMD:ARG+  IMAGE$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: SESSION ( CMD:command str -- CMD:command n ) {: text:str :}
   CMD:RESET  text CMD:IN!
   IMAGE$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: ERR-HAS ( CMD:command str -- CMD:command ) {: want:str :}
   CMD:ERR$ want STR:CONTAINS? TTRUE ;

: SESSIONS ( CMD:command -- CMD:command )
   s" a public word of the image's private word's name is rejected where it is defined" T-LABEL
   S\" package SAI\npublic\n: F ( n -- n ) 2 + ;\n" SESSION
   EXIT-STATUS:REJECTED T=
   s" error[E-DUPLICATE-DEFINITION]: `F` is already defined in this package's private section"
   ERR-HAS
   s" <input>:3:3" ERR-HAS
   s" a qualified definition of the image's private word's name is rejected" T-LABEL
   S\" : SAI:F ( n -- n ) 2 + ;\n" SESSION
   EXIT-STATUS:REJECTED T=
   s" error[E-DUPLICATE-DEFINITION]: `SAI:F` is already defined in this package's private section"
   ERR-HAS
   s" <input>:1:3" ERR-HAS
   s" a type that generates the image's private word's name is rejected at its name" T-LABEL
   S\" package SAI\nSTRUCTURE box DERIVE addr FIELD x n ;STRUCTURE\n" SESSION
   EXIT-STATUS:REJECTED T=
   s" error[E-BAD-DECLARATION]: bad structure declaration `box`" ERR-HAS
   s" <input>:2:11" ERR-HAS
   s" ^^^ generated declaration already defined" ERR-HAS ;

: CASES ( CMD:command -- CMD:command )
   s" the image builds" T-LABEL
   BUILD {: rc:n :}
   rc 0<> if CMD:ERR$ type cr then
   rc 0 T=
   rc 0<> if exit then
   SESSIONS ;

: RUN ( -- )
   T-RESET
   PREPARE
   [: [: CASES ;] CMD:WITH-COMMAND ;] ['] REMOVE finally
   T-REPORT ;

RUN

;package
