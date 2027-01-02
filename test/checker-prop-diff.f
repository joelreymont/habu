\ checker-prop-diff.f - compare two engines' full
\ `hb --check --json` output over a corpus, package
\ CHECKER-PROP-DIFF. Each `.f` file is checked by both engines.
\ Exit status and the normalised output must match. The first
\ mismatch prints a short line diff.
\
\ A line that parses as a JSON object keeps the full JSON
\ normalisation:
\ - file: the path the check records; a copied corpus or a
\   relative vs absolute spelling changes it, the verdict does not.
\ - mtime_sec, mtime_ns, ctime_sec, ctime_ns: filesystem times of
\   that file; a rewrite or copy changes them, the verdict does not.
\ size stays: it is the byte length of the source under check.
\
\ A line that does not parse as JSON, or that parses as a value
\ other than an object, is compared as raw text after the corpus
\ file, the two engines, the corpus directory and, in two-tree
\ mode, the two trees' absolute paths are replaced, so those
\ spellings do not count as a difference.
\
\ Run: bin/hb --load test/checker-prop-diff.f -- \
\   ENGINE-A ENGINE-B CORPUS-DIR
\ Own sources in the corpus are named with `__` for `/`. When the
\ corpus holds any, pass the two trees as well:
\   ENGINE-A ENGINE-B CORPUS-DIR BASE-TREE CAND-TREE
\ An own-source file is compared only when both trees hold that
\ relative path. A path only the candidate holds is printed
\ `new, not compared`. A path only the baseline holds is printed
\ `absent from the candidate, not compared`. Generated corpus files
\ are compared either way. The trees decide membership; the engines
\ still check the corpus copy.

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
PATH-CAP BUFFER: BASE
variable BASE-U
PATH-CAP BUFFER: CAND
variable CAND-U
PATH-CAP BUFFER: REL
variable REL-U
PATH-CAP BUFFER: JOIN
variable JOIN-U
variable TREES
variable NEW
variable GONE

DYNAMIC-BUFFER ERR-A u8
DYNAMIC-BUFFER ERR-B u8
variable ERR-A-U
variable ERR-B-U

TYPED-VARIABLE NORM-A ^VEC:vector<u8>
TYPED-VARIABLE NORM-B ^VEC:vector<u8>
TYPED-VARIABLE RAW ^VEC:vector<u8>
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
: BASE$ ( -- str ) BASE BASE-U @ >str ;
: CAND$ ( -- str ) CAND CAND-U @ >str ;
: REL$ ( -- str ) REL REL-U @ >str ;
: JOIN$ ( -- str ) JOIN JOIN-U @ >str ;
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

: RAW-VEC ( -- ^VEC:vector<u8> )
   RAW @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] u8 VEC:NEW RAW !
   then
   RAW @ ;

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

variable AT
PATH-CAP BUFFER: BEST
variable BEST-U

: BEST$ ( -- str ) BEST BEST-U @ >str ;

\ Whether path sits in line at AT. An empty path matches nowhere.
: PATH-AT? ( str str -- bool ) {: line:str path:str :}
   path STR:LEN 0= if false exit then
   AT @ path STR:LEN + line STR:LEN > if false exit then
   line AT @ path STR:LEN STR:SLICE path STR:= ;

: KEEP-BEST ( str -- ) {: path:str :}
   path STR:LEN BEST-U @ > if
      path STR:DATA BEST path STR:LEN BYTE-COPY
      path STR:LEN BEST-U !
   then ;

: TAKE-PATH ( str str -- ) {: line:str path:str :}
   line path PATH-AT? if path KEEP-BEST then ;

\ Longest of the known paths that sits at AT, or empty.
: PATH-HERE$ ( str -- str ) {: line:str :}
   0 BEST-U !
   line FILE$ TAKE-PATH
   line ENG-A$ TAKE-PATH
   line ENG-B$ TAKE-PATH
   line CORPUS$ TAKE-PATH
   TREES @ if
      line BASE$ TAKE-PATH
      line CAND$ TAKE-PATH
   then
   BEST$ ;

: TOKEN$ ( str -- str ) {: path:str :}
   path FILE$ STR:= if s" FILE" exit then
   path ENG-A$ STR:= if s" ENGINE" exit then
   path ENG-B$ STR:= if s" ENGINE" exit then
   path CORPUS$ STR:= if s" CORPUS" exit then
   s" TREE" ;

: RAW-BYTE ( str -- ) {: line:str :}
   line STR:DATA AT @ + c@ RAW-VEC VEC:PUSH c!
   AT @ 1+ AT ! ;

: RAW-PATH ( str -- ) {: path:str :}
   path TOKEN$ RAW-VEC VEC:APPEND
   AT @ path STR:LEN + AT ! ;

\ Raw text with the corpus file, engines, corpus directory and, in
\ two-tree mode, the two trees replaced. The result lives until the
\ next PATH-NORM$.
: PATH-NORM$ ( str -- str ) {: line:str :}
   RAW-VEC 0 VEC:RESIZE
   0 AT !
   begin
      AT @ line STR:LEN <
   while
      line PATH-HERE$ {: path:str :}
      path STR:LEN 0= if
         line RAW-BYTE
      else
         path RAW-PATH
      then
   repeat
   RAW-VEC VEC:BYTES ;

: NORM-JSON$ ( JSON:value -- str ) {: v :}
   WRITER OUT-VEC JSON:OPEN drop
   v WRITER [: NORM-KEY? ;] [: NORM-EDIT ;]
   JSON:COPY-EDITED drop
   WRITER JSON:WRITTEN$ ;

: NORM-LINE$ ( str -- str ) {: line:str :}
   line STR:LEN 0= if line exit then
   [: line JSON:PARSE ;] catch {: v code:n :}
   code 0<> if line PATH-NORM$ exit then
   v JSON:OBJECT? 0= if line PATH-NORM$ exit then
   v NORM-JSON$ ;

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
   s" normalised output differs" FAIL+
   NORM-A-VEC VEC:BYTES NORM-B-VEC VEC:BYTES LINE-DIFF
   false ;

: CHECK-FILE ( CMD:command -- CMD:command )
   1 FILES +!
   ENG-A$ FILE$ 0 CHECK-ONE
   ENG-B$ FILE$ 1 CHECK-ONE
   SAME? drop ;

variable CUR

\ The corpus copy's own-source name, `src__core__checker.f`, as the
\ relative path `src/core/checker.f`. A generated name has no `__`.
: DECODE ( str -- ) {: s:str :}
   0 REL-U !  0 CUR !
   begin
      CUR @ s STR:LEN <
   while
      s STR:DATA CUR @ + c@ {: c:n :}
      c 95 =  CUR @ 1 + s STR:LEN < and
      s STR:DATA CUR @ 1 + + c@ 95 = and if
         47 REL REL-U @ + c!
         REL-U @ 1 + REL-U !
         CUR @ 2 + CUR !
      else
         c REL REL-U @ + c!
         REL-U @ 1 + REL-U !
         CUR @ 1 + CUR !
      then
   repeat ;

: OWN? ( str -- bool ) {: s:str :}
   s s" src__" STR:STARTS-WITH?
   s s" test__" STR:STARTS-WITH? or
   s s" tools__" STR:STARTS-WITH? or ;

: BASE-NAME ( str -- str ) {: p:str :}
   p STR:LEN CUR !
   begin
      CUR @ 0= if p exit then
      CUR @ 1 - CUR !
      p STR:DATA CUR @ + c@ 47 =
   until
   p STR:DATA CUR @ 1 + +  p STR:LEN CUR @ 1 + -  >str ;

: TREE-HAS? ( str str -- bool ) {: tree:str rel:str :}
   tree STR:LEN rel STR:LEN + 1 + PATH-CAP > if false exit then
   tree STR:DATA JOIN tree STR:LEN BYTE-COPY
   47 JOIN tree STR:LEN + c!
   rel STR:DATA JOIN tree STR:LEN 1 + + rel STR:LEN BYTE-COPY
   tree STR:LEN rel STR:LEN + 1 + JOIN-U !
   JOIN$ FS:FILE? ;

: NOTE ( str str -- ) {: name:str why:str :}
   s" checker-prop-diff: " type name type
   s"  " type why type cr ;

: VISIT ( str -- )
   {: p:str :}
   p FS:FILE? 0= if exit then
   p s" .f" STR:ENDS-WITH? 0= if exit then
   p STR:DATA FILE p STR:LEN BYTE-COPY
   p STR:LEN FILE-U !
   p BASE-NAME {: name:str :}
   TREES @ 0= if
      name OWN? if
         s" checker-prop-diff: own sources need BASE-TREE and CAND-TREE"
         EXIT-STATUS:USAGE die
      then
      [: CHECK-FILE ;] CMD:WITH-COMMAND exit
   then
   name OWN? 0= if
      [: CHECK-FILE ;] CMD:WITH-COMMAND exit
   then
   name DECODE
   BASE$ REL$ TREE-HAS? {: in-base:bool :}
   CAND$ REL$ TREE-HAS? {: in-cand:bool :}
   in-base in-cand and if
      [: CHECK-FILE ;] CMD:WITH-COMMAND exit
   then
   in-cand if
      1 NEW +!
      REL$ s" new, not compared" NOTE exit
   then
   1 GONE +!
   REL$ s" absent from the candidate, not compared" NOTE ;

: UNDER ( str str -- str ) {: tree:str dir:str :}
   tree STR:DATA JOIN tree STR:LEN BYTE-COPY
   dir STR:DATA JOIN tree STR:LEN + dir STR:LEN BYTE-COPY
   tree STR:LEN dir STR:LEN + JOIN-U !
   JOIN$ ;

: BASE-ONLY ( str -- )
   {: p:str :}
   p FS:FILE? 0= if exit then
   p s" .f" STR:ENDS-WITH? 0= if exit then
   p STR:DATA BASE$ STR:LEN 1 + +
   p STR:LEN BASE$ STR:LEN 1 + - >str {: rel:str :}
   CAND$ rel TREE-HAS? if exit then
   1 GONE +!
   rel s" absent from the candidate, not compared" NOTE ;

: WALK-BASE ( -- )
   BASE$ s" /src" UNDER [: BASE-ONLY ;] FS:WALK-FILES
   BASE$ s" /test" UNDER [: BASE-ONLY ;] FS:WALK-FILES
   BASE$ s" /tools" UNDER [: BASE-ONLY ;] FS:WALK-FILES ;

: WALK ( -- )
   CORPUS$ [: VISIT ;] FS:WALK-FILES ;

: USAGE ( -- )
   s" usage: checker-prop-diff ENGINE-A ENGINE-B DIR [BASE-TREE CAND-TREE]"
   EXIT-STATUS:USAGE die ;

public

: MAIN ( -- )
   SCRIPT-ARGC 3 <>  SCRIPT-ARGC 5 <> and if USAGE then
   0 SCRIPT-ARGV$ ENG-A ENG-A-U KEEP
   1 SCRIPT-ARGV$ ENG-B ENG-B-U KEEP
   2 SCRIPT-ARGV$ CORPUS CORPUS-U KEEP
   SCRIPT-ARGC 5 = if
      3 SCRIPT-ARGV$ BASE BASE-U KEEP
      4 SCRIPT-ARGV$ CAND CAND-U KEEP
      1 TREES !
   else
      0 TREES !
   then
   CORPUS$ FS:DIR? 0= if
      s" checker-prop-diff: corpus is not a directory"
      EXIT-STATUS:NOINPUT die
   then
   TREES @ if
      BASE$ FS:DIR? 0=  CAND$ FS:DIR? 0= or if
         s" checker-prop-diff: a tree is not a directory"
         EXIT-STATUS:NOINPUT die
      then
   then
   TIME:MONO-NS START-NS !
   0 FILES !  0 FAILS !  0 NEW !  0 GONE !
   WALK
   TREES @ if WALK-BASE then
   s" checker-prop-diff: " type FILES @ FMT:.INT
   s"  files, " type FAILS @ FMT:.INT
   s"  mismatches, " type
   NEW @ FMT:.INT s"  new, not compared, " type
   GONE @ FMT:.INT s"  absent from the candidate, not compared, " type
   START-NS @ TIME:ELAPSED-MS FMT:.INT
   s"  ms" type cr
   FAILS @ 0= if exit then
   s" checker-prop-diff: engines disagree"
   EXIT-STATUS:FAILURE die ;

;package

CHECKER-PROP-DIFF:MAIN
