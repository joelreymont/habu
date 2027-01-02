\ checker-prop-diff.f - compare two engines' full
\ `hb --check --json` output over a corpus, package
\ CHECKER-PROP-DIFF. Each `.f` file is checked by both engines.
\ Exit status and the normalised JSONL must match. The first
\ mismatch prints a short line diff.
\
\ Normalised fields, and why they may differ between runs:
\ - file: the path the check records; a copied corpus or a
\   relative vs absolute spelling changes it, the verdict does not.
\ - mtime_sec, mtime_ns, ctime_sec, ctime_ns: filesystem times of
\   that file; a rewrite or copy changes them, the verdict does not.
\ size stays: it is the byte length of the source under check.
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
require src/lib/json/write.f
require src/lib/json/copy.f
require src/lib/json/read.f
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

TYPED-VARIABLE NORM-A ^VEC:vector<u8>
TYPED-VARIABLE NORM-B ^VEC:vector<u8>
TYPED-VARIABLE WRITER JSON:writer
TYPED-VARIABLE WRITE-OUT ^VEC:vector<u8>

variable FILES
variable FAILS
variable POS
variable RC-A
variable RC-B
variable START-NS
variable PA
variable PB

: ENG-A$ ( -- str ) ENG-A ENG-A-U @ >str ;
: ENG-B$ ( -- str ) ENG-B ENG-B-U @ >str ;
: CORPUS$ ( -- str ) CORPUS CORPUS-U @ >str ;
: FILE$ ( -- str ) FILE FILE-U @ >str ;
: ERR-A$ ( -- str ) 0 ERR-A ERR-A-U @ >str ;
: ERR-B$ ( -- str ) 0 ERR-B ERR-B-U @ >str ;

: NORM-A-VEC ( -- ^VEC:vector<u8> )
   NORM-A @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] u8 VEC:NEW NORM-A !
   then
   NORM-A @ ;

: NORM-B-VEC ( -- ^VEC:vector<u8> )
   NORM-B @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] u8 VEC:NEW NORM-B !
   then
   NORM-B @ ;

: OUT-VEC ( -- ^VEC:vector<u8> )
   WRITE-OUT @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] u8 VEC:NEW WRITE-OUT !
   then
   WRITE-OUT @ ;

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

: TIME-KEY? ( JSON:value -- bool ) {: name :}
   name s" mtime_sec" JSON:STRING=
   name s" mtime_ns" JSON:STRING= or
   name s" ctime_sec" JSON:STRING= or
   name s" ctime_ns" JSON:STRING= or ;

: NORM-KEY? ( JSON:value -- bool ) {: name :}
   name s" file" JSON:STRING=
   name TIME-KEY? or ;

: WRITE-NAME ( ^JSON:writer JSON:value -- ^JSON:writer )
   swap JSON:WRITE-COMMA
   swap [: JSON:WRITE-KEY ;] JSON:WITH-STRING ;

: NORM-EDIT ( ^JSON:writer JSON:value JSON:value -- ^JSON:writer )
   {: w:^JSON:writer name v :}
   w name WRITE-NAME drop
   name s" file" JSON:STRING= if
      w s" FILE" JSON:WRITE-STRING exit
   then
   w 0 JSON:WRITE-INT ;

: NORM-LINE$ ( str -- str ) {: line:str :}
   line STR:LEN 0= if line exit then
   line JSON:PARSE {: v :}
   v JSON:OBJECT? 0= if line exit then
   WRITER OUT-VEC JSON:OPEN drop
   v WRITER [: NORM-KEY? ;] [: NORM-EDIT ;]
   JSON:COPY-EDITED drop
   WRITER JSON:WRITTEN$ ;

: NORM+ ( ^VEC:vector<u8> str -- ) {: out:^ line:str :}
   line NORM-LINE$ out VEC:APPEND
   10 >U8 out VEC:PUSH c! ;

: NORMALISE ( str ^VEC:vector<u8> -- ) {: src:str out:^ :}
   out 0 VEC:RESIZE
   0 POS !
   begin
      src POS @ JSONL:SPLIT-LINE
      {: line:str next:n more:bool :}
      next POS !
      line STR:LEN 0= if
      else
         out line NORM+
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

: SHOW ( str str -- ) {: a:str b:str :}
   s"   A: " type a type cr
   s"   B: " type b type cr ;

: LINE-DIFF ( str str -- ) {: a:str b:str :}
   0 PA !  0 PB !
   begin
      a PA @ JSONL:SPLIT-LINE {: la:str na:n ma:bool :}
      b PB @ JSONL:SPLIT-LINE {: lb:str nb:n mb:bool :}
      na PA !  nb PB !
      la lb STR:= 0= if
         la lb SHOW  exit
      then
      ma 0=  mb 0= or
   until ;

: SAME? ( -- bool )
   RC-A @ RC-B @ <> if
      s" exit status differs" FAIL+
      RC-A @ FMT:.INT  s"  vs " type  RC-B @ FMT:.INT cr
      false exit
   then
   ERR-A$ NORM-A-VEC NORMALISE
   ERR-B$ NORM-B-VEC NORMALISE
   NORM-A-VEC VEC:BYTES NORM-B-VEC VEC:BYTES STR:= if
      true exit
   then
   s" normalised JSON differs" FAIL+
   NORM-A-VEC VEC:BYTES NORM-B-VEC VEC:BYTES LINE-DIFF
   false ;

: CHECK-FILE ( CMD:command -- CMD:command )
   1 FILES +!
   ENG-A$ FILE$ 0 CHECK-ONE
   ENG-B$ FILE$ 1 CHECK-ONE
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
   TIME:MONO-NS START-NS !
   0 FILES !  0 FAILS !
   WALK
   s" checker-prop-diff: " type FILES @ FMT:.INT
   s"  files, " type FAILS @ FMT:.INT
   s"  mismatches, " type
   START-NS @ TIME:ELAPSED-MS FMT:.INT
   s"  ms" type cr
   FAILS @ 0= if exit then
   s" checker-prop-diff: engines disagree"
   EXIT-STATUS:FAILURE die ;

;package

CHECKER-PROP-DIFF:MAIN
