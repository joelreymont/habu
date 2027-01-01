\ event-stream-test.f - checked native SSE framing cases.
\ Run: bin/hb --load src/lib/net/event-stream-test.f

require src/lib/test/assert.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/property.f
require src/lib/sort.f
require src/lib/vector.f
require src/lib/net/event-stream.f

package SSE-TEST

TYPED-VARIABLE DEC-A SSE:state
TYPED-VARIABLE DEC-B SSE:state
TYPED-VARIABLE GOT ^VEC:vector<u8>
TYPED-VARIABLE WANT ^VEC:vector<u8>
TYPED-VARIABLE BIG ^VEC:vector<u8>
TYPED-VARIABLE ACTIVE SSE:decoder
variable CALLS

: APPEND ( str ^^VEC:vector<u8> -- ) @ VEC:APPEND ;

: FRESH ( ^^VEC:vector<u8> -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW swap ! ;

\ A part is its length, a colon and its bytes, so a type or data holding NUL
\ or a colon reads back one way.
: PART+ ( str ^^VEC:vector<u8> -- )
   {: s:str out:^ :}
   s STR:LEN FMT:INT$ out APPEND
   [char] : out @ VEC:PUSH c!
   s out APPEND ;

: RECORD ( n str str -- )
   {: ctx:n kind:str data:str :}
   ctx drop
   kind GOT PART+  data GOT PART+
   1 CALLS +! ;

: EXPECT ( str str -- )
   {: kind:str data:str :}
   kind WANT PART+  data WANT PART+ ;

: RESET ( -- )
   GOT @ 0 VEC:RESIZE WANT @ 0 VEC:RESIZE 0 CALLS ! ;

: CHECK ( n -- )
   CALLS @ T=
   GOT @ VEC:BYTES WANT @ VEC:BYTES T$= ;

: A-OPEN ( -- SSE:decoder ) DEC-A SSE:OPEN ;
: B-OPEN ( -- SSE:decoder ) DEC-B SSE:OPEN ;

: SEND ( SSE:decoder str -- )
   0 [: RECORD ;] SSE:FEED ;

\ ---- FEED at drawn cuts against a line model ------------------------------
\ A stream is an optional BOM, then lines: blank, a field (data, event, id,
\ retry or the unknown dat) or a comment, each ended by LF, CR or CRLF. The
\ model, kept as the lines are drawn, dispatches at each blank line by the
\ HTML algorithm; FEED gets the stream in pieces, cut where drawn beside the
\ BOM and each line, then FINISH.

500 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config
TYPED-VARIABLE TEXT ^VEC:vector<u8>
TYPED-VARIABLE VALUE ^VEC:vector<u8>
TYPED-VARIABLE TYPE-BUF ^VEC:vector<u8>
TYPED-VARIABLE DATA-BUF ^VEC:vector<u8>
TYPED-VARIABLE AFTER-CR bool
TYPED-VARIABLE CUTS ^VEC:vector<n>

12 constant LINES-MOST
4 constant VALUE-MOST
10 constant BYTE-LF
13 constant BYTE-CR
32 constant BYTE-SP

\ Value scalar i: a, space, colon, NUL, é, U+FEFF.
: SCALAR$ ( n -- str )
   {: i:n :}
   i 0= if s" a" exit then
   i 1 = if s"  " exit then
   i 2 = if s" :" exit then
   i 3 = if s\" \x00" exit then
   i 4 = if s" é" exit then
   s\" \xEF\xBB\xBF" ;

: DRAW-VALUE ( -- str )
   VALUE @ 0 VEC:RESIZE
   begin VALUE @ VEC:COUNT VALUE-MOST <  3 PROP:MORE?  and while
      6 PROP:RND% SCALAR$ VALUE APPEND
   repeat
   VALUE @ VEC:BYTES ;

: NAME$ ( n -- str )
   {: kind:n :}
   kind 1 = if s" data" exit then
   kind 2 = if s" event" exit then
   kind 3 = if s" id" exit then
   kind 4 = if s" retry" exit then
   s" dat" ;

: LEAD-SPACE? ( str -- bool )
   {: v:str :}
   v STR:LEN 0 > if v STR:DATA c@ BYTE-SP = else false then ;

\ Writes field kind with no colon, ": " and a value, or ":" and a value, and
\ answers the value the algorithm reads.
: FIELD+ ( n -- str )
   {: kind:n :}
   kind NAME$ TEXT APPEND
   3 PROP:RND% {: way:n :}
   way 0= if s" " exit then
   way 1 = if s" : " else s" :" then TEXT APPEND
   DRAW-VALUE {: v:str :}
   v TEXT APPEND
   way 2 =  v LEAD-SPACE?  and if v STR:DATA 1+ v STR:LEN 1- >str exit then
   v ;

: MODEL-FIELD ( n str -- )
   {: kind:n v:str :}
   kind 1 = if v DATA-BUF APPEND  BYTE-LF DATA-BUF @ VEC:PUSH c! exit then
   kind 2 = if TYPE-BUF @ 0 VEC:RESIZE  v TYPE-BUF APPEND then ;

: MODEL-BLANK ( -- )
   DATA-BUF @ VEC:COUNT 0 > if
      TYPE-BUF @ VEC:BYTES {: k:str :}
      DATA-BUF @ VEC:BYTES {: b:str :}
      k STR:LEN 0= if s" message" else k then
      b STR:DATA b STR:LEN 1- >str EXPECT
   then
   TYPE-BUF @ 0 VEC:RESIZE  DATA-BUF @ 0 VEC:RESIZE ;

\ Ends a line by LF, CR or CRLF. A blank line's LF after a CR would read as
\ CRLF, so that one is spelled CRLF.
: END+ ( bool -- )
   {: blank:bool :}
   3 PROP:RND% {: way:n :}
   way 0=  blank and  AFTER-CR @ and if 2 else way then {: end:n :}
   end 0<> if BYTE-CR TEXT @ VEC:PUSH c! then
   end 1 <> if BYTE-LF TEXT @ VEC:PUSH c! then
   end 1 = AFTER-CR ! ;

: LINE-BODY+ ( -- )
   7 PROP:RND% {: kind:n :}
   kind 0= if MODEL-BLANK true END+ exit then
   kind 5 = if
      s" :" TEXT APPEND  DRAW-VALUE TEXT APPEND  false END+ exit
   then
   kind kind FIELD+ MODEL-FIELD  false END+ ;

\ Draws a list of cuts, each anywhere in the part from start to TEXT's end,
\ so a piece may be empty or hold no terminator.
: CUT+ ( n -- )
   {: start:n :}
   begin 3 PROP:MORE? while
      TEXT @ VEC:COUNT start - 1+ PROP:RND% start +
      CUTS @ VEC:PUSH !
   repeat ;

: LINE+ ( -- )
   TEXT @ VEC:COUNT  LINE-BODY+  CUT+ ;

: STREAM ( -- )
   RESET  TEXT @ 0 VEC:RESIZE
   TYPE-BUF @ 0 VEC:RESIZE  DATA-BUF @ 0 VEC:RESIZE
   false AFTER-CR !  CUTS @ 0 VEC:RESIZE
   2 PROP:RND% 0<> if s\" \xEF\xBB\xBF" TEXT APPEND  0 CUT+ then
   0 begin dup LINES-MOST <  6 PROP:MORE?  and while
      LINE+ 1+
   repeat drop ;

: NOTE-STREAM ( -- )
   s" stream " PROP:NOTE  TEXT @ VEC:BYTES PROP:NOTE  s" ; " PROP:NOTE ;

\ Feeds TEXT in pieces ended at the cuts, then its rest.
: FEED-CUTS ( SSE:decoder -- )
   {: d:SSE:decoder :}
   TEXT @ VEC:BYTES {: t:str :}
   0 CUTS @ VEC:COUNT 0 ?do
      {: at:n :}
      CUTS @ i VEC:AT @ {: to:n :}
      s" cut " to PROP:NOTE-N
      d t STR:DATA at + to at - >str SEND
      to
   loop
   {: last:n :}
   d t STR:DATA last + t STR:LEN last - >str SEND ;

: FEED-OK? ( -- bool )
   STREAM NOTE-STREAM
   CUTS @ 0 VEC:AT  CUTS @ VEC:COUNT  [: < ;] SORT:SORT!
   A-OPEN {: d:SSE:decoder :}
   [: d FEED-CUTS  d SSE:FINISH ;] [: d SSE:CLOSE ;] finally
   GOT @ VEC:BYTES WANT @ VEC:BYTES s" events" PROP:AGREE$ true ;

: FEED-PROPERTY ( -- )
   TEXT FRESH  VALUE FRESH  TYPE-BUF FRESH  DATA-BUF FRESH
   HEAP:ALLOCATOR 0 [type] n VEC:NEW CUTS !
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" FEED at any cuts dispatches the events of the line model" T-LABEL
   PROPERTY-RUN [: FEED-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR
   CUTS @ VEC:DELETE  DATA-BUF @ VEC:DELETE  TYPE-BUF @ VEC:DELETE
   VALUE @ VEC:DELETE  TEXT @ VEC:DELETE ;

: TWO-DECODERS ( -- )
   RESET
   s" one" s" A" EXPECT
   s" message" s" B" EXPECT
   A-OPEN {: a:SSE:decoder :}
   B-OPEN {: b:SSE:decoder :}
   a s\" event: one\ndata:" SEND
   b s\" data: B\n" SEND
   a s\"  A\n\n" SEND
   b s\" \n" SEND
   a SSE:CLOSE b SSE:CLOSE
   2 CHECK ;

: BOM-CUT ( str n -- )
   {: src:str cut:n :}
   A-OPEN {: d:SSE:decoder :}
   d src STR:DATA cut >str SEND
   d src STR:DATA cut + src STR:LEN cut - >str SEND
   d SSE:FINISH d SSE:CLOSE ;

\ A leading EF or EF BB that does not finish a BOM is replayed into the line,
\ so its field name is unknown.
: EF-ONLY ( n -- )
   RESET s\" \xEFdata: x\n\n" swap BOM-CUT 0 CHECK ;

: EF-BB ( n -- )
   RESET s\" \xEF\xBBdata: x\n\n" swap BOM-CUT 0 CHECK ;

: BOM-SPLITS ( -- )
   s\" \xEFdata: x\n\n" STR:LEN 1+ 0 ?do i EF-ONLY loop
   s\" \xEF\xBBdata: x\n\n" STR:LEN 1+ 0 ?do i EF-BB loop ;

\ ---- every line form, whole and cut at every byte ------------------------

3 constant FORMS

\ Fields, comments and values of every form under LF, CR and CRLF.
: FORM$ ( n -- str )
   {: k:n :}
   k 0= if
      s\" \xEF\xBB\xBFevent: one\ndata: a\ndata:b\ndata:  c\ndata\ndata:\ndata: \ndata: d: e\n\n"
      exit
   then
   k 1 = if
      s\" event:two\revent\r: note\r:\r::\r :\rdata:x\rdata2: no\rdat: no\rlone\rid: 1\rretry:5\r\r"
      exit
   then
   s\" event: three\r\nevent: four\r\ndata: y\r\n\r\nevent: none\r\n\r\n\r\ndata:z\r\n\r\ndata: cut" ;

: FORM-EVENTS ( n -- )
   {: k:n :}
   k 0= if s" one" s\" a\nb\n c\n\n\n\nd: e" EXPECT exit then
   k 1 = if s" message" s" x" EXPECT exit then
   s" four" s" y" EXPECT  s" message" s" z" EXPECT ;

: FORM-SEND ( n [ SSE:decoder str -- ] -- )
   {: k:n xt :}
   RESET  k FORM-EVENTS
   A-OPEN {: d:SSE:decoder :}
   d k FORM$ xt execute
   d SSE:FINISH d SSE:CLOSE
   GOT @ VEC:BYTES WANT @ VEC:BYTES T$= ;

: SEND-BYTES ( SSE:decoder str -- )
   {: d:SSE:decoder s:str :}
   s STR:LEN 0 ?do d s STR:DATA i + 1 >str SEND loop ;

: SEND-CUT ( SSE:decoder str n -- )
   {: d:SSE:decoder s:str cut:n :}
   d s STR:DATA cut >str SEND
   d s STR:DATA cut + s STR:LEN cut - >str SEND ;

: FORM-CUTS ( -- )
   s" a line of any form reads the same whole and cut at every byte" T-LABEL
   FORMS 0 do
      i [: SEND ;] FORM-SEND
      i [: SEND-BYTES ;] FORM-SEND
      i {: k:n :}
      k FORM$ STR:LEN 1+ 0 ?do
         i {: cut:n :}
         k [: cut SEND-CUT ;] FORM-SEND
      loop
   loop
   T-LABEL-CLEAR ;

: LARGE-EVENT ( -- )
   RESET BIG @ 0 VEC:RESIZE
   s" data:" BIG APPEND
   70000 0 ?do [char] x BIG @ VEC:PUSH c! loop
   s\" \n\n" BIG APPEND
   A-OPEN {: d:SSE:decoder :}
   BIG @ VEC:BYTES d swap SEND
   1 CALLS @ T=
   GOT @ VEC:COUNT 70015 T=
   RESET  s" message" s" small" EXPECT
   d s\" data: small\n\n" SEND
   d SSE:CLOSE
   1 CHECK ;

: INVALID-UTF8 ( -- )
   RESET
   A-OPEN ACTIVE !
   [: ACTIVE @ s\" data:\xFF\n\n" SEND ;] SSE:E-UTF8 TTHROWSQ
   ACTIVE @ SSE:CLOSE
   0 CHECK ;

: BOOM ( n str str -- )
   drop drop drop -12345 throw ;

: CALLBACK-FAILURE ( -- )
   RESET
   A-OPEN ACTIVE !
   [: ACTIVE @ s\" data: x\n\n" 0 [: BOOM ;] SSE:FEED ;]
      -12345 TTHROWSQ
   [: ACTIVE @ s\" data: x\n\n" SEND ;] SSE:E-STATE TTHROWSQ
   ACTIVE @ SSE:CLOSE
   0 CHECK ;

: MISUSE ( -- )
   A-OPEN ACTIVE !
   [: A-OPEN drop ;] SSE:E-STATE TTHROWSQ
   ACTIVE @ SSE:FINISH
   [: ACTIVE @ s\" data: x\n\n" SEND ;] SSE:E-STATE TTHROWSQ
   ACTIVE @ SSE:CLOSE
   [: ACTIVE @ s\" data: x\n\n" SEND ;] SSE:E-STATE TTHROWSQ
   [: ACTIVE @ SSE:CLOSE ;] SSE:E-STATE TTHROWSQ
   A-OPEN SSE:CLOSE ;

: RUN ( -- )
   T-RESET
   GOT FRESH WANT FRESH BIG FRESH
   FEED-PROPERTY TWO-DECODERS BOM-SPLITS FORM-CUTS LARGE-EVENT INVALID-UTF8
   CALLBACK-FAILURE MISUSE
   BIG @ VEC:DELETE WANT @ VEC:DELETE GOT @ VEC:DELETE
   T-REPORT
   s" event-stream-test: ok" type cr ;

RUN
;package
