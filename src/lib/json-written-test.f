\ json-written-test.f - JSON:WRITTEN. PARSE accepts drawn texts JSON's writer
\ makes, and every reader answers WRITTEN's value of one as it answers PARSE's.
\ On a drawn writer text cut at every length, and on drawn bytes, each ending
\ where readable memory ends, every reader on WRITTEN's value answers or
\ throws a JSON code: none faults, and the run ends. A blank text, an element
\ no scalar starts and a number whose exponent appends 10^18 zeros throw.
\ Run: bin/hb --load src/lib/json-written-test.f

require src/lib/error.f
require src/lib/heap.f
require src/lib/memory.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/adt/option.f
require src/lib/property.f
require src/lib/test/assert.f
require src/lib/test/guard-page.f
require src/lib/json.f
require src/lib/json/read.f
require src/lib/json/value.f
require src/lib/json/write.f
require src/lib/json/copy.f

package JSON-WRITTEN-TEST
private

200 constant TWICE-CASES
100 constant CUT-CASES
1000 constant BYTE-CASES
3 constant TWICE-DEPTH
2 constant CUT-DEPTH
4 constant MOST

TYPED-VARIABLE RUN-CFG PROP:config
TYPED-VARIABLE OUT ^VEC:vector<u8>       \ the writer's text
TYPED-VARIABLE SCR ^VEC:vector<u8>       \ a drawn string, name or lexeme
TYPED-VARIABLE TA ^VEC:vector<u8>        \ PARSE's value's transcript
TYPED-VARIABLE TB ^VEC:vector<u8>        \ WRITTEN's value's transcript
TYPED-VARIABLE TR ^VEC:vector<u8>        \ the transcript being written
TYPED-VARIABLE COPIED ^VEC:vector<u8>    \ COPY-VALUE's output
TYPED-VARIABLE TODO ^VEC:vector<JSON:value>
TYPED-VARIABLE W JSON:writer
TYPED-VARIABLE CW JSON:writer
variable STRAY            \ the first code a reader threw that is no JSON code

\ ---- reading a value with every reader --------------------------------------

: TR+ ( str -- )  TR @ VEC:APPEND ;
: N+ ( n -- )  FMT:INT$ TR+ s" ;" TR+ ;
: FLAG+ ( bool -- )  if s" t;" else s" f;" then TR+ ;

\ COPY-MEMBERS writes the name WITH-STRING lends raw; on bytes no writer
\ made it need not be UTF-8.
: JSON-CODE? ( n -- bool ) {: c:n :}
   c E-JSON-READ-FIRST <=  c E-JSON-READ-LAST >=  and  c E-JSON-WRITE-BYTE =  or ;

\ Runs one reader. A throw goes into the transcript, and the first code that
\ is no JSON code into STRAY.
: PROBE ( [ -- ] -- )
   catch {: code:n :}
   code 0= if exit then
   s" !" TR+ code N+
   code JSON-CODE?  STRAY @ 0<>  or if exit then
   code STRAY ! ;

: TODO+ ( JSON:value -- )  TODO @ VEC:PUSH ! ;

: POP ( -- JSON:value )
   TODO @ {: t:^ :}
   t VEC:COUNT 1- {: top:n :}
   t top VEC:AT @  t top VEC:RESIZE-N ;

: MEMBER+ ( JSON:value JSON:value -- ) {: name m :}
   name TODO+  m TODO+ ;

: OPTION+ ( option<JSON:value> -- )
   MATCH option
     none OF s" none;" TR+ ENDOF
     some OF JSON:TEXT$ TR+ s" ;" TR+ ENDOF
   ;MATCH ;

: TEXT+ ( JSON:value -- )  JSON:TEXT$ TR+ s" ;" TR+ ;

: KINDS ( JSON:value -- ) {: v :}
   v JSON:STRING? FLAG+  v JSON:OBJECT? FLAG+  v JSON:ARRAY? FLAG+
   v JSON:NULL? FLAG+  v JSON:BOOL? FLAG+  v JSON:NUMBER? FLAG+ ;

: SCALARS ( JSON:value -- ) {: v :}
   [: v JSON:INTEGER? FLAG+ ;] PROBE
   [: v JSON:INTEGRAL? FLAG+ ;] PROBE
   [: v JSON:>N N+ ;] PROBE
   [: v JSON:>BOOL FLAG+ ;] PROBE
   [: v [: TR+ ;] JSON:WITH-STRING ;] PROBE
   [: v TR @ JSON:APPEND-STRING ;] PROBE
   [: v s" a" JSON:STRING= FLAG+ ;] PROBE ;

: LISTED+ ( JSON:value n -- ) {: m i:n :}
   m TEXT+  i N+ ;

: LOOKUPS ( JSON:value -- ) {: v :}
   [: v s" a" JSON:FIND OPTION+ ;] PROBE
   [: v s" a" JSON:GET TEXT+ ;] PROBE
   [: v s" a" JSON:MEMBER? FLAG+ ;] PROBE
   [: v s" a" s" b" JSON:MEMBER= FLAG+ ;] PROBE
   [: v s" " JSON:AT OPTION+ ;] PROBE
   [: v s" /0" JSON:AT OPTION+ ;] PROBE
   [: v s" /a" JSON:AT OPTION+ ;] PROBE
   [: v s" a? *" [: LISTED+ ;] JSON:EACH-LISTED ;] PROBE
   [: v s" a value" s" fix it" JSON:REJECT ;] PROBE ;

: GOT+ ( str JSON:value -- ) {: name:str v :}
   v name JSON:GET TEXT+ ;

\ GET of the member's own decoded name.
: OWN ( JSON:value JSON:value JSON:value -- ) {: name m obj :}
   name [: obj GOT+ ;] JSON:WITH-STRING ;

: COUNT-ONE ( n JSON:value -- n bool ) {: k:n e :}
   k 1+ false ;

: COUNT-MEMBER ( n JSON:value JSON:value -- n bool ) {: k:n name m :}
   k 1+ false ;

: COUNT-EVENT ( n JSON:event -- n bool ) {: k:n e :}
   k 1+ true ;

\ EACH and EACH-MEMBER queue the parts for reading in turn.
: WALKS ( JSON:value -- ) {: v :}
   [: v [: TODO+ ;] JSON:EACH ;] PROBE
   [: v [: MEMBER+ ;] JSON:EACH-MEMBER ;] PROBE
   [: v [: v OWN ;] JSON:EACH-MEMBER ;] PROBE
   [: 0 v [: COUNT-ONE ;] JSON:EACH-WHILE N+ ;] PROBE
   [: 0 v [: COUNT-MEMBER ;] JSON:EACH-MEMBER-WHILE N+ ;] PROBE
   [: 0 v [: COUNT-EVENT ;] JSON:WALK N+ ;] PROBE ;

: COPIES ( JSON:value -- ) {: v :}
   [: v CW COPIED @ JSON:OPEN JSON:COPY-VALUE JSON:WRITTEN$ TR+ ;] PROBE
   [: CW COPIED @ JSON:OPEN v JSON:COPY-MEMBERS JSON:WRITTEN$ TR+ ;] PROBE ;

: EXERCISE ( JSON:value -- ) {: v :}
   [: v TEXT+ ;] PROBE
   [: v KINDS ;] PROBE
   v SCALARS  v LOOKUPS  v WALKS  v COPIES ;

\ Every value queued and every part of it; each is shorter than the value
\ it is part of, so the queue empties.
: READ-ALL ( -- )
   begin TODO @ VEC:COUNT 0<> while POP EXERCISE repeat ;

: TRANSCRIPT ( JSON:value ^VEC:vector<u8> -- ) {: v t:^ :}
   t 0 VEC:RESIZE  t TR !
   v TODO+ READ-ALL ;

\ ---- drawing a text with JSON's writer ---------------------------------------

: SCR+ ( str -- )  SCR @ VEC:APPEND ;
: DIGIT+ ( n -- )  48 + >U8 SCR @ VEC:PUSH c! ;

\ Bytes the writer passes, escapes by letter or escapes by \u, and UTF-8 of
\ two, three and four bytes.
: PIECE ( n -- str ) {: k:n :}
   k 0= if s" a" exit then
   k 1 = if s" Z9 " exit then
   k 2 = if s\" \"" exit then
   k 3 = if s\" \\" exit then
   k 4 = if s" /" exit then
   k 5 = if s\" \n" exit then
   k 6 = if s\" \t" exit then
   k 7 = if s\" \x01" exit then
   k 8 = if s\" \x1f" exit then
   k 9 = if s\" \xC3\xA9" exit then
   k 10 = if s\" \xE2\x82\xAC" exit then
   k 11 = if s\" \xF0\x9F\x98\x80" exit then
   s" {[]}:," ;

: PIECES ( -- )
   begin 3 PROP:MORE? while 13 PROP:RND% PIECE SCR+ repeat ;

: TEXT$ ( -- str )
   SCR @ 0 VEC:RESIZE  PIECES  SCR @ VEC:BYTES ;

\ Member k's name starts with the k-th letter, so an object's names differ.
: NAME$ ( n -- str ) {: k:n :}
   SCR @ 0 VEC:RESIZE  k 97 + >U8 SCR @ VEC:PUSH c!  PIECES
   SCR @ VEC:BYTES ;

: DIGITS ( -- )
   10 PROP:RND% DIGIT+  begin 2 PROP:MORE? while 10 PROP:RND% DIGIT+ repeat ;

\ A number lexeme: sign, integer, fraction and exponent, each part drawn.
: LEXEME$ ( -- str )
   SCR @ 0 VEC:RESIZE
   2 PROP:RND% 0<> if s" -" SCR+ then
   10 PROP:RND% {: d:n :}
   d DIGIT+
   d 0<> if begin 2 PROP:MORE? while 10 PROP:RND% DIGIT+ repeat then
   2 PROP:RND% 0<> if s" ." SCR+ DIGITS then
   2 PROP:RND% 0<> if
      2 PROP:RND% 0= if s" e" else s" E" then SCR+
      3 PROP:RND% {: sign:n :}
      sign 1 = if s" +" SCR+ then  sign 2 = if s" -" SCR+ then
      DIGITS
   then
   SCR @ VEC:BYTES ;

: INT ( -- n )
   3 PROP:RND% {: k:n :}
   k 0= if -1000 1000 PROP:BETWEEN exit then
   k 1 = if MEM-MAX-N exit then
   MEM-MAX-N negate 1- ;

: LEAF ( ^JSON:writer -- ^JSON:writer ) {: w :}
   5 PROP:RND% {: k:n :}
   k 0= if w JSON:WRITE-NULL exit then
   k 1 = if w 2 PROP:RND% 0= JSON:WRITE-BOOL exit then
   k 2 = if w INT JSON:WRITE-INT exit then
   k 3 = if w LEXEME$ JSON:WRITE-RAW exit then
   w TEXT$ JSON:WRITE-STRING ;

\ A value of depth at most d: an object, an array or a leaf.
: DRAW ( ^JSON:writer n -- ^JSON:writer ) {: w d:n :}
   d 0= if w LEAF exit then
   3 PROP:RND% {: kind:n :}
   kind 0= if
      w JSON:WRITE-OBJECT-START drop
      0 begin dup MOST <  3 PROP:MORE?  and while
         dup 0<> if w JSON:WRITE-COMMA drop then
         w over NAME$ JSON:WRITE-KEY  d 1- RECURSE drop
         1+
      repeat drop
      w JSON:WRITE-OBJECT-END exit
   then
   kind 1 = if
      w JSON:WRITE-ARRAY-START drop
      0 begin dup MOST <  3 PROP:MORE?  and while
         dup 0<> if w JSON:WRITE-COMMA drop then
         w d 1- RECURSE drop
         1+
      repeat drop
      w JSON:WRITE-ARRAY-END exit
   then
   w LEAF ;

\ The drawn text stays in OUT until the next draw.
: DRAWN$ ( n -- str ) {: d:n :}
   W OUT @ JSON:OPEN d DRAW JSON:WRITTEN$ {: t:str :}
   W JSON:CLOSE
   t PROP:NOTE
   t ;

\ ---- the properties ---------------------------------------------------------

\ PARSE accepts the writer's text, and the readers answer WRITTEN's value,
\ the same cells as PARSE's, with the same transcript a second time.
: READ-TWICE? ( -- bool )
   TWICE-DEPTH DRAWN$ {: t:str :}
   0 STRAY !
   t JSON:PARSE TA @ TRANSCRIPT
   t JSON:WRITTEN TB @ TRANSCRIPT
   TA @ VEC:BYTES  TB @ VEC:BYTES  STR:=  STRAY @ 0=  and ;

\ Every reader on WRITTEN's value of t's first u bytes, laid to end where
\ readable memory ends.
: READ-CUT ( str n -- ) {: t:str u:n :}
   u 0 GUARD-PAGE:TAIL {: a:^ :}
   t STR:DATA a u BYTE-COPY
   a u >str {: cut:str :}
   TA @ 0 VEC:RESIZE  TA @ TR !
   [: cut JSON:WRITTEN TODO+ ;] PROBE
   READ-ALL
   STRAY @ 0<> if s" cut at" u PROP:NOTE-N then ;

: CUTS-SAFE? ( -- bool )
   CUT-DEPTH DRAWN$ {: t:str :}
   0 STRAY !
   t STR:LEN 1+ 0 ?do STRAY @ 0= if t i READ-CUT then loop
   STRAY @ 0= ;

: ALPHABET$ ( -- str )
   s\" {}[]\",:\\ \t0123456789.-+eEtrufalsn" ;

\ A byte of JSON's syntax three times in four, else any byte.
: DRAW-BYTE ( -- n )
   4 PROP:RND% 0= if 256 PROP:RND% exit then
   ALPHABET$ {: a:str :}
   a STR:LEN PROP:RND% {: k:n :}
   a STR:DATA k + c@ ;

: BYTES-SAFE? ( -- bool )
   SCR @ 0 VEC:RESIZE
   begin 24 PROP:MORE? while DRAW-BYTE >U8 SCR @ VEC:PUSH c! repeat
   SCR @ VEC:BYTES {: t:str :}
   t PROP:NOTE
   0 STRAY !
   t t STR:LEN READ-CUT
   STRAY @ 0= ;

: CHECK ( n [ -- bool ] -- bool ) {: count:n prop :}
   count RUN-CFG PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED RUN-CFG PROP-CONFIG:SEED !
   RUN-CFG prop PROP:CHECK ;

: DROP-VALUE ( JSON:value -- ) {: v :} ;

: EACH-OF ( str -- ) JSON:WRITTEN [: DROP-VALUE ;] JSON:EACH ;

\ The space reads as a digit, so the magnitude wraps to 0 before the zeros.
: BIG$ ( -- str )  s" 1 4659767778871345152e1000000000000000000" ;

: TEST-EDGES ( -- )
   s" WRITTEN throws E-JSON-READ-EOF for a text of no value" T-LABEL
   [: s" " JSON:WRITTEN DROP-VALUE ;] E-JSON-READ-EOF TTHROWSQ
   [: s\"  \t\n" JSON:WRITTEN DROP-VALUE ;] E-JSON-READ-EOF TTHROWSQ
   s" EACH throws on an element no scalar starts, and at a cut array" T-LABEL
   [: s" [:]" EACH-OF ;] E-JSON-READ-MALFORMED TTHROWSQ
   [: s" [1" EACH-OF ;] E-JSON-READ-EOF TTHROWSQ
   s" >N rejects a number of 10^18 zeros to append without appending them" T-LABEL
   [: BIG$ JSON:WRITTEN JSON:>N drop ;] JSON:E-MEMBER TTHROWSQ
   BIG$ JSON:WRITTEN JSON:INTEGER? TFALSE ;

public

: RUN ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW OUT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW SCR !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW TA !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW TB !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW COPIED !
   HEAP:ALLOCATOR 0 [type] JSON:value VEC:NEW TODO !
   TEST-EDGES
   s" PARSE accepts writer text, and WRITTEN's value reads as PARSE's" T-LABEL
   TWICE-CASES [: READ-TWICE? ;] CHECK TTRUE
   s" every reader on a cut writer text answers or throws a JSON code" T-LABEL
   CUT-CASES [: CUTS-SAFE? ;] CHECK TTRUE
   s" every reader on drawn bytes answers or throws a JSON code" T-LABEL
   BYTE-CASES [: BYTES-SAFE? ;] CHECK TTRUE
   TODO @ VEC:DELETE  COPIED @ VEC:DELETE  TB @ VEC:DELETE
   TA @ VEC:DELETE  SCR @ VEC:DELETE  OUT @ VEC:DELETE ;

;package

T-RESET
JSON-WRITTEN-TEST:RUN
T-REPORT
s" json-written-test: ok" type cr
