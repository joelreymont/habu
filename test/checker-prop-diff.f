\ checker-prop-diff.f - compare two engines' `hb --check --json`
\ verdicts and JSON over a corpus directory, package
\ CHECKER-PROP-DIFF. Each `.f` file is checked by both engines.
\ A mismatch of exit status, first error code or JSON bytes fails
\ the run.
\
\ Run: bin/hb --load test/checker-prop-diff.f -- \
\   ENGINE-A ENGINE-B CORPUS-DIR

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/json.f
require src/lib/json/value.f
require src/lib/process.f
require src/lib/jsonl.f
require src/lib/process-command.f
require src/lib/time.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/option.f

package CHECKER-PROP-DIFF

private

PATH-CAP BUFFER: ENG-A
variable ENG-A-U
PATH-CAP BUFFER: ENG-B
variable ENG-B-U
PATH-CAP BUFFER: CORPUS
variable CORPUS-U
PATH-CAP BUFFER: FILE
variable FILE-U

DYNAMIC-BUFFER ERR-A u8
DYNAMIC-BUFFER ERR-B u8
variable ERR-A-U
variable ERR-B-U

64 constant CODE-CAP
CODE-CAP BUFFER: CODE-A
variable CODE-A-N
CODE-CAP BUFFER: CODE-B
variable CODE-B-N

variable FILES
variable FAILS
variable POS
variable RC-A
variable RC-B

: ENG-A$ ( -- str ) ENG-A ENG-A-U @ >str ;
: ENG-B$ ( -- str ) ENG-B ENG-B-U @ >str ;
: CORPUS$ ( -- str ) CORPUS CORPUS-U @ >str ;
: FILE$ ( -- str ) FILE FILE-U @ >str ;
: ERR-A$ ( -- str ) 0 ERR-A ERR-A-U @ >str ;
: ERR-B$ ( -- str ) 0 ERR-B ERR-B-U @ >str ;
: CODE-A$ ( -- str ) CODE-A CODE-A-N @ >str ;
: CODE-B$ ( -- str ) CODE-B CODE-B-N @ >str ;

: KEEP ( str ^u8 ^n -- ) {: s:str dst:^ u:^ :}
   s STR:LEN PATH-CAP > if E-STR-CAPACITY throw then
   s STR:DATA dst s STR:LEN BYTE-COPY
   s STR:LEN u ! ;

: KEEP-ERR ( str n -- ) {: src:str which:n :}
   which 0= if
      src STR:LEN ERR-A-RESERVE
      src STR:DATA 0 ERR-A src STR:LEN BYTE-COPY
      src STR:LEN ERR-A-U !
   else
      src STR:LEN ERR-B-RESERVE
      src STR:DATA 0 ERR-B src STR:LEN BYTE-COPY
      src STR:LEN ERR-B-U !
   then ;

: CODE-KEEP ( str ^u8 ^n -- ) {: s:str dst:^ u:^ :}
   s s" E-CHECK-REJECTED" STR:= if exit then
   s STR:LEN CODE-CAP min {: n:n :}
   s STR:DATA dst n BYTE-COPY  n u ! ;

: TAKE-CODE ( ^u8 ^n str -- ) {: dst:^ u:^ s:str :}
   s dst u CODE-KEEP ;

: JSON-CODE ( str ^u8 ^n -- ) {: err:str dst:^ u:^ :}
   0 u !
   0 POS !
   begin
      err POS @ JSONL:SPLIT-LINE
      {: line:str next:n more:bool :}
      next POS !
      line STR:LEN 0= if
      else
         line S\" {\x22fact\x22:" STR:STARTS-WITH? 0= if
            line JSON:PARSE {: v :}
            v s" code" JSON:MEMBER? if
               dst u  v s" code" JSON:GET
               [: TAKE-CODE ;] JSON:WITH-STRING
            then
         then
      then
      more 0=
   until ;

: CHECK-ONE ( CMD:command str str n -- CMD:command )
   {: eng:str file:str which:n :}
   CMD:RESET
   s" --check" CMD:ARG+
   s" --json" CMD:ARG+
   file CMD:ARG+
   eng TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N {: rc:n :}
   which 0= if rc RC-A ! else rc RC-B ! then
   CMD:ERR$ which KEEP-ERR ;

: FAIL+ ( str -- ) {: why:str :}
   1 FAILS +!
   s" checker-prop-diff: " type FILE$ type
   s"  " type why type cr ;

: SAME? ( -- bool )
   RC-A @ RC-B @ <> if
      s" exit status differs" FAIL+  false exit
   then
   CODE-A$ CODE-B$ STR:= 0= if
      s" error code differs" FAIL+  false exit
   then
   ERR-A$ ERR-B$ STR:= 0= if
      s" JSON differs" FAIL+  false exit
   then
   true ;

: CHECK-FILE ( CMD:command -- CMD:command )
   1 FILES +!
   ENG-A$ FILE$ 0 CHECK-ONE
   ERR-A$ CODE-A CODE-A-N JSON-CODE
   ENG-B$ FILE$ 1 CHECK-ONE
   ERR-B$ CODE-B CODE-B-N JSON-CODE
   SAME? drop ;

: VISIT ( str -- )
   {: p:str :}
   p FS:FILE? 0= if exit then
   p s" .f" STR:ENDS-WITH? 0= if exit then
   p STR:DATA FILE p STR:LEN BYTE-COPY
   p STR:LEN FILE-U !
   [: CHECK-FILE ;] CMD:WITH-COMMAND ;

: WALK ( -- )
   CORPUS$ [: VISIT ;] FS:WALK-FILES ;

: USAGE ( -- )
   s" usage: checker-prop-diff ENGINE-A ENGINE-B DIR"
   EXIT-STATUS:USAGE die ;

public

: MAIN ( -- )
   SCRIPT-ARGC 3 <> if USAGE then
   0 SCRIPT-ARGV$ ENG-A ENG-A-U KEEP
   1 SCRIPT-ARGV$ ENG-B ENG-B-U KEEP
   2 SCRIPT-ARGV$ CORPUS CORPUS-U KEEP
   CORPUS$ FS:DIR? 0= if
      s" checker-prop-diff: corpus is not a directory"
      EXIT-STATUS:NOINPUT die
   then
   0 FILES !  0 FAILS !
   WALK
   s" checker-prop-diff: " type FILES @ FMT:.INT
   s"  files, " type FAILS @ FMT:.INT
   s"  mismatches" type cr
   FAILS @ 0= if exit then
   s" checker-prop-diff: engines disagree"
   EXIT-STATUS:FAILURE die ;

;package

CHECKER-PROP-DIFF:MAIN
