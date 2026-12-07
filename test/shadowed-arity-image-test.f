\ shadowed-arity-image-test.f - the private word is in an hb built with --repl
\ and the public one is typed into it. Each session is a fresh process: a call
\ of the private word would teach the checker its effect.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/time.f

package SHADOWED-ARITY-IMAGE

PATH-CAP BUFFER: DIR     variable DIR-U
PATH-CAP BUFFER: SOURCE  variable SOURCE-U
PATH-CAP BUFFER: IMAGE   variable IMAGE-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: SOURCE$ ( -- str ) SOURCE SOURCE-U @ >str ;
: IMAGE$ ( -- str ) IMAGE IMAGE-U @ >str ;

: PREPARE ( -- )
   s" habu-shadowed-arity" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   DIR$ s" main.f" SOURCE FS:JOIN-PATH SOURCE-U !
   DIR$ s" image" IMAGE FS:JOIN-PATH IMAGE-U ! ;

: REMOVE ( -- ) DIR$ FS:REMOVE-TREE ;

: BUILD ( CMD:command -- CMD:command n )
   SOURCE$
   S\" package SAI\n: F ( n -- n ) 1 + ;\n: G ( n -- n ) 2 + ;\n;package\n: MAIN ( -- ) ;\n"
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

\ The session's rejection, placed at AT.
: REJECTED ( CMD:command n str -- CMD:command ) {: rc:n at:str :}
   rc EXIT-STATUS:REJECTED T=
   s" error[E-SHADOWED-ARITY]: public `SAI:F` has a different stack effect from its package's private `F`"
   ERR-HAS
   at ERR-HAS
   s" = private: F (1 -- 1)" ERR-HAS ;

: SESSIONS ( CMD:command -- CMD:command )
   s" a public word of another arity than the image's private one is rejected where it is defined" T-LABEL
   S\" package SAI\npublic\n: F ( n n -- n ) + ;\n: USE ( -- n ) 1 2 F ;\n" SESSION
   s" <input>:3:3" REJECTED
   s" and so is one defined by its qualified name" T-LABEL
   S\" : SAI:F ( n n -- n ) + ;\n" SESSION
   s" <input>:1:3" REJECTED
   s" one of the same arity is defined beside it" T-LABEL
   S\" package SAI\npublic\n: G ( n -- n ) G 40 * ;\n;package\n1 SAI:G .\n" SESSION
   0 T=  CMD:OUT$ s" 120" STR:CONTAINS? TTRUE ;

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
