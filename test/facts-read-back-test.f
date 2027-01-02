\ facts-read-back-test.f - a build of a broad library load reads every facts text
\ back as its effect (--read-back-facts, CHECK:FACTS-MISREADS); every code word
\ the load made and every created word of a library has its facts text at its
\ record; an amended word's text is written at the amending file's end, and a
\ failed text leaves the text, and the load's end, as they were.
package FACTS-READ-BACK-TEST
ndict@ constant LOAD-FIRST            \ the first record this file's load makes
;package
require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/test/eval.f
require src/lib/test/subject.f
require src/lib/adt/result.f
require src/lib/arena.f
require src/lib/fmt.f
require src/lib/engine-id.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/pg.f
require src/lib/pg-parameter.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/sparql.f
require src/lib/string.f
require src/lib/task.f
require src/lib/time.f
require src/lib/vector.f
require src/lib/fs-mutate.f
require src/lib/engine-candidate.f

package FACTS-READ-BACK-TEST
ndict@ constant LIBS-END              \ one past the last record the libraries' load made

PATH-CAP BUFFER: DIR     variable DIR-U
PATH-CAP BUFFER: SOURCE  variable SOURCE-U
PATH-CAP BUFFER: IMAGE   variable IMAGE-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: SOURCE$ ( -- str ) SOURCE SOURCE-U @ >str ;
: IMAGE$ ( -- str ) IMAGE IMAGE-U @ >str ;

: PREPARE ( -- )
   s" habu-facts-read-back" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   DIR$ s" main.f" SOURCE FS:JOIN-PATH SOURCE-U !
   DIR$ s" image" IMAGE FS:JOIN-PATH IMAGE-U ! ;

: REMOVE ( -- ) DIR$ FS:REMOVE-TREE ;

\ A build, since a plain load keeps a library word's effect only as its facts
\ text reads back, so its sweep passes whatever the renderer writes.
: BUILD ( CMD:command -- CMD:command n )
   SOURCE$
   S\" require src/core/exit-status.f\nrequire src/lib/test/assert.f\nrequire src/lib/test/ending.f\nrequire src/lib/test/eval.f\nrequire src/lib/test/subject.f\nrequire src/lib/adt/result.f\nrequire src/lib/arena.f\nrequire src/lib/fmt.f\nrequire src/lib/engine-id.f\nrequire src/lib/fs.f\nrequire src/lib/heap.f\nrequire src/lib/pg.f\nrequire src/lib/pg-parameter.f\nrequire src/lib/process.f\nrequire src/lib/process-command.f\nrequire src/lib/sparql.f\nrequire src/lib/string.f\nrequire src/lib/task.f\nrequire src/lib/time.f\nrequire src/lib/vector.f\n: MAIN ( -- ) ;\n"
   FS:WRITE-ALL
   CMD:RESET
   s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+  s" --" CMD:ARG+
   s" --read-back-facts" CMD:ARG+
   SOURCE$ CMD:ARG+  s" -o" CMD:ARG+  IMAGE$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N ;

: BUILT ( CMD:command -- CMD:command )
   s" a build of the libraries reads every facts text back as its effect" T-LABEL
   BUILD {: rc:n :}
   rc 0<> if CMD:ERR$ type cr then
   rc 0 T= ;

: READ-BACK ( -- )
   PREPARE
   [: [: BUILT ;] CMD:WITH-COMMAND ;] ['] REMOVE finally ;
READ-BACK

public
: FRB-PLAIN ( n -- n ) 1 + ;
private

\ Whether record k is a code word: in a wordlist (no retired or package record), of no
\ DKIND, and no does> clause, whose definer's record holds the text.
: CODE-REC? ( n -- bool ) {: k:n :}
   k XREF-REC {: rec:^ :}
   rec XREF-WORDLIST 0 < if false exit then
   rec XREF-FLAGS DKIND:MASK and 0<> if false exit then
   k 0= if true exit then
   k 1- XREF-DOES-COMPANION? 0= ;

\ Whether record k holds a text's offset, which lies a length cell or more
\ into its DATA, and the text has bytes.
: TEXT-AT? ( n -- bool ) XREF-REC {: rec:^ :}
   rec CK-REC-FACTS-SLOT XREF-CELL@ CELL < if false exit then
   rec XREF:EFFECT$ STR:LEN 0 > ;

variable DEFS                        \ the code words the load made
variable BARE                        \ those with no text, each named as it is counted
: SWEEP ( -- )
   0 DEFS !  0 BARE !
   ndict@ LOAD-FIRST ?do
      i CODE-REC? if
         1 DEFS +!
         i TEXT-AT? 0= if  1 BARE +!  i XREF-REC XREF-NAME$ type cr  then
      then
   loop ;
SWEEP

s" the load made words" T-LABEL
DEFS @ 0 > TTRUE
s" every word the load made has its facts text at its record" T-LABEL
BARE @ 0 T=

\ The text XREF reads at the record of the word named s.
: TEXT-OF ( str -- str )
   XREF-FIND MATCH nullable
      none OF s" " ENDOF
      some OF XREF:EFFECT$ ENDOF
   ;MATCH ;

s" a word's text says its effect" T-LABEL
s" FACTS-READ-BACK-TEST:FRB-PLAIN" TEXT-OF s" ( n -- n ) keeps 1 " T$=

\ Whether record k is a constant, a variable or an address word in a wordlist.
: CREATED-REC? ( n -- bool ) XREF-REC {: rec:^ :}
   rec XREF-WORDLIST 0 < if false exit then
   rec XREF-FLAGS DKIND:MASK and {: kind:n :}
   kind DKIND:VAL =  kind DKIND:ADDR = or ;

variable MADE                        \ the created words the libraries' load made
: CREATED-SWEEP ( -- )
   0 MADE !  0 BARE !
   LIBS-END LOAD-FIRST 1+ ?do
      i CREATED-REC? if
         1 MADE +!
         i TEXT-AT? 0= if  1 BARE +!  i XREF-REC XREF-NAME$ type cr  then
      then
   loop ;
CREATED-SWEEP

s" the libraries made created words" T-LABEL
MADE @ 0 > TTRUE
s" every created word of a library has its facts text at its record" T-LABEL
BARE @ 0 T=

\ The facts slot at the record of the word named s, as the record holds it.
: SLOT-OF ( str -- n )
   XREF-FIND MATCH nullable
      none OF 0 ENDOF
      some OF CK-REC-FACTS-SLOT XREF-CELL@ ENDOF
   ;MATCH ;

global
: FRB-LOOK ( str -- ) drop ;         \ a text that fails amends it
: FRB-SEEK ( str -- ) drop ;         \ fixtures/facts-read-back/amend.f amends it
private
variable WAS                         \ a word's slot before a text amended it
variable INSIDE                      \ FRB-LOOK's slot once the failing text read its text
public
: LOOK-READ ( -- ) s" FRB-LOOK" TEXT-OF drop  s" FRB-LOOK" SLOT-OF INSIDE ! ;
private

s" FRB-LOOK" SLOT-OF WAS !
s" a failed text's amendment leaves the word's text as it was" T-LABEL
s" names: FRB-LOOK  FACTS-READ-BACK-TEST:LOOK-READ  73 throw" TEST-EVAL:RC 73 T=
INSIDE @ WAS @ <> TTRUE
s" FRB-LOOK" SLOT-OF WAS @ T=

s" FRB-SEEK" SLOT-OF WAS !
s" so does one a file the failed text required declared" T-LABEL
s" require test/fixtures/facts-read-back/amend.f  73 throw" TEST-EVAL:RC 73 T=
s" FRB-SEEK" SLOT-OF WAS @ T=

: SCOPED-AMEND ( -- ) [: s" test/fixtures/facts-read-back/amend.f" included ;] CHECK:SCOPED ;
s" so does one a file loaded in a checker scope declared" T-LABEL
SCOPED-AMEND
s" FRB-SEEK" SLOT-OF WAS @ T=

\ The slot is read as it is: XREF:EFFECT$ writes a held amendment's text first.
s" an amending file's end writes the word's text" T-LABEL
S\" s\" test/fixtures/facts-read-back/amend.f\" included" TEST-EVAL:RC 0 T=
s" FRB-SEEK" SLOT-OF WAS @ <> TTRUE
s" FRB-SEEK" TEXT-OF s" ( str -- ) keeps 3 names " T$=

\ Each program's amendment has no record to write at the stream's end, which is
\ the child's exit: one the failed text defined, one undefined since.
: LOAD-EXITS-0 ( str -- ) {: src:str :}
   src TIME:FOREVER SUBJECT:RUN {: out:str err:str oc :}
   src out err oc 0 T-ENDING-EXITED= ;

s" a load ends well after a failed text amended a word it defined" T-LABEL
S\" : FRB-TRY ( -- n ) [: s\" : FRB-GONE ( str -- ) drop ; names: FRB-GONE 73 throw\" evaluate-closed ;] catch ;\nFRB-TRY drop\n"
LOAD-EXITS-0
s" a load ends well after an amended word is undefined" T-LABEL
S\" : FRB-UN ( str -- ) drop ;\nnames: FRB-UN\nundefine FRB-UN\n" LOAD-EXITS-0

T-REPORT
;package
