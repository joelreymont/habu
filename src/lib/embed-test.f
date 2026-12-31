\ embed-test.f - EMBED:FILE answers the bytes of embed-test.txt, the file beside
\ this one, and a program built from source that embeds a file prints its bytes
\ after the file is deleted. Each file the sources under src/ and tools/ embed
\ lies under one of the two, which an install carries whole.
\ Run: bin/hb --load src/lib/embed-test.f </dev/null

require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/engine-candidate.f
require src/lib/test/assert.f
require src/lib/test/runner.f
require src/lib/embed.f

package EMBED-TEST
private

s" embed-test.txt" EMBED:FILE FIXTURE
s" embed-test.txt" EMBED:DATA FIXTURE-DATA

: WANT$ ( -- str )  S\" EMBED:FILE fixture\n\ta tab, a quote \" and \xC3\xA9\n" ;

: LOADED ( -- )
   s" EMBED:FILE answers embed-test.txt's bytes" T-LABEL
   FIXTURE WANT$ T$=
   s" EMBED:DATA retains its byte length and raw data" T-LABEL
   FIXTURE-DATA cell+ BYTE-VIEW FIXTURE-DATA CELL-VIEW @ >str WANT$ T$= ;

PATH-CAP BUFFER: DATA-BUF
variable DATA-U
PATH-CAP BUFFER: SUBJECT-BUF
variable SUBJECT-U
PATH-CAP BUFFER: IMAGE-BUF
variable IMAGE-U

: DATA$ ( -- str )  DATA-BUF DATA-U @ >str ;
: SUBJECT$ ( -- str )  SUBJECT-BUF SUBJECT-U @ >str ;
: IMAGE$ ( -- str )  IMAGE-BUF IMAGE-U @ >str ;

: SUBJECT-TEXT ( -- str )
   S\" require src/lib/embed.f\ns\" data.txt\" EMBED:FILE EMBED-TEST-DATA\n: MAIN ( -- ) EMBED-TEST-DATA type ;\n" ;

: RC ( -- n )  GT-OUTCOME@ PROCESS:ENDING>RC RC>N ;

\ The bytes reach the program only through its build, so the case builds one,
\ deletes the file it embedded and runs it.
: BUILT-BODY ( -- )
   s" embed" GT-START
   s" data.txt" DATA-BUF GT-PATH DATA-U !
   s" subject.f" SUBJECT-BUF GT-PATH SUBJECT-U !
   s" program" IMAGE-BUF GT-PATH IMAGE-U !
   DATA$ FIXTURE FS:WRITE-ALL
   SUBJECT$ SUBJECT-TEXT FS:WRITE-ALL
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+  s" tools/hb-build.f" PROC-ARGV+  s" --" PROC-ARGV+
   SUBJECT$ PROC-ARGV+  s" -o" PROC-ARGV+  IMAGE$ PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ GT-RUN
   RC 0<> if GT-OUT$ type GT-ERR$ type then
   s" hb-build builds the program that embeds data.txt" T-LABEL
   RC 0 T=
   DATA$ FS:REMOVE-FILE
   PROC-ARGV-RESET
   IMAGE$ GT-RUN
   RC 0<> if GT-ERR$ type then
   s" the program prints data.txt's bytes" T-LABEL
   GT-OUT$ WANT$ T$=
   s" the program exits 0 with data.txt deleted" T-LABEL
   RC 0 T= ;

: BUILT ( -- )
   [: BUILT-BODY ;] [: GT-CLEANUP ;] finally ;

: MISSING-TEXT ( -- str )
   S\" require src/lib/embed.f\ns\" missing.txt\" EMBED:FILE EMBED-TEST-MISSING\n: MAIN ( -- ) ;\n" ;

: MISSING-BODY ( -- )
   s" embed-missing" GT-START
   s" subject.f" SUBJECT-BUF GT-PATH SUBJECT-U !
   s" program" IMAGE-BUF GT-PATH IMAGE-U !
   SUBJECT$ MISSING-TEXT FS:WRITE-ALL
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+  s" tools/hb-build.f" PROC-ARGV+  s" --" PROC-ARGV+
   SUBJECT$ PROC-ARGV+  s" -o" PROC-ARGV+  IMAGE$ PROC-ARGV+
   ENGINE-CANDIDATE:PATH$ GT-RUN
   s" a build that embeds a missing file prints E-UNREADABLE-SOURCE" T-LABEL
   GT-ERR$ s" error[E-UNREADABLE-SOURCE]" STR:CONTAINS? TTRUE
   s" a build that embeds a missing file exits 74" T-LABEL
   RC 74 T= ;

: MISSING ( -- )
   [: MISSING-BODY ;] [: GT-CLEANUP ;] finally ;

: FROM ( str n -- str )
   {: s:str n:n :}
   s n s STR:LEN n - STR:SLICE ;

\ Whether the canonical path lies below the directory of the tree.
: BELOW? ( str str -- bool )
   {: path:str dir:str :}
   dir SOURCE-ROOT:CANONICAL drop {: d:str :}
   path d STR:STARTS-WITH? 0= if false exit then
   path d STR:LEN FROM s" /" STR:STARTS-WITH? ;

: CARRIED? ( str -- bool )
   {: path:str :}
   path s" src" BELOW?  path s" tools" BELOW? or ;

variable EMBEDS

\ One line of the source file, `s" <path>" EMBED:FILE <name>` or EMBED:DATA's.
: EMBED-LINE ( str str -- )
   {: line:str file:str :}
   line s\" s\" " STR:STARTS-WITH?  line s\" \" EMBED:" STR:CONTAINS? and 0= if exit then
   line 3 FROM {: rest:str :}
   rest s\" \"" STR:FIND-SUB MATCH option
      none OF exit ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: u:n :}
   1 EMBEDS +!
   file SOURCE-ROOT:DIRNAME  rest STR:DATA u >str  SOURCE-ROOT:JOIN
   SOURCE-ROOT:CANONICAL drop {: at:str :}
   at STR:DATA DATA-BUF at STR:LEN BYTE-COPY  at STR:LEN DATA-U !
   file T-LABEL  DATA$ CARRIED? TTRUE ;

: EMBED-FILE ( str -- )
   {: file:str :}
   file s" .f" STR:ENDS-WITH? 0= if exit then
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: file v FS:READ-FILE+ drop
      v VEC:BYTES STR:LF [: file EMBED-LINE ;] STR:EACH-SPLIT ;]
   [: v VEC:DELETE ;] finally ;

: INSTALLED ( -- )
   0 EMBEDS !
   s" src" [: EMBED-FILE ;] FS:WALK-FILES
   s" tools" [: EMBED-FILE ;] FS:WALK-FILES
   s" the walk reads the embedding lines" T-LABEL  EMBEDS @ 0 > TTRUE ;

T-RESET
LOADED
INSTALLED
BUILT
MISSING
T-REPORT

;package
