\ json-feed-test.f - JSON:FEED against JSON:PARSE and JSON:WALK. A text is
\ drawn as one JSON value, half of them then broken, and fed to one parser
\ whole, a byte at a time, cut in two at each byte while it is short, and cut
\ at drawn places. FEED's tokens equal WALK's events, a string's texts joined
\ and decoded, and its rejection has PARSE's code, line, column, expected part
\ and fix; PARSE's repeated member name is no rejection of FEED's. Each name and
\ each open answered false in turn leaves out what it began. A text stopped
\ part way, a failed parser before and after FEED-CLOSE, a body's own throw, a
\ text's last piece empty, nesting past the depth record's first levels, and a
\ halted task's FEED. WRITE-TOKEN writes a drawn text's tokens back equal to it
\ however it is cut, its writer emptied after each, the members a body keeps
\ and a string a body cuts.
\ Run: bin/hb --load src/lib/json-feed-test.f

require src/lib/error.f
require src/lib/heap.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/utf8-scalar.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/json.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/json/equal.f
require src/lib/json/value.f
require src/lib/json/feed.f
require src/lib/adt/result.f
require src/lib/ffi-abi.f
require src/lib/task.f
require src/lib/test/assert.f
require src/lib/test/mapped.f
require src/lib/test/wait.f

package JSON-FEED-TEST
private

TYPED-VARIABLE P JSON:parser
TYPED-VARIABLE DOC ^VEC:vector<u8>      \ the drawn text
TYPED-VARIABLE PIECE ^VEC:vector<u8>    \ the piece fed, spoiled after its call
TYPED-VARIABLE WANT ^VEC:vector<u8>     \ WALK's events
TYPED-VARIABLE GOT ^VEC:vector<u8>      \ FEED's tokens
TYPED-VARIABLE SAID ^VEC:vector<u8>     \ PARSE's rejection
TYPED-VARIABLE REFUSED ^VEC:vector<u8>  \ FEED's rejection
TYPED-VARIABLE OUT ^VEC:vector<u8>      \ the writer's
TYPED-VARIABLE KEPT ^VEC:vector<u8>     \ all the writer wrote
TYPED-VARIABLE W JSON:writer
TYPED-VARIABLE BODY [ JSON:token -- bool ]

: EMPTY ( ^VEC:vector<u8> -- )  0 VEC:RESIZE ;

: STATED ( n ^VEC:vector<u8> -- ) {: code:n v:^ :}
   v EMPTY  code REASON:TEXT$ v VEC:APPEND ;

\ ---- the events and the tokens, in one form ----------------------------------

variable LEFT-OUT       \ the name or open answered false, counted from 0
variable ASKED          \ names and opens so far
variable LEVEL          \ containers WALK is in
variable OUTSIDE        \ the level the part left out ends at, -1 for none
variable IN-TEXT        \ whether a string value's last text is due

: ASKED? ( -- bool )
   ASKED @ LEFT-OUT @ <>  1 ASKED +! ;

: START-LOG ( ^VEC:vector<u8> n -- ) {: v:^ out:n :}
   v EMPTY  out LEFT-OUT !  0 ASKED !  0 LEVEL !  -1 OUTSIDE !  0 IN-TEXT ! ;

: LOG ( str str ^VEC:vector<u8> -- ) {: tag:str s:str v:^ :}
   tag v VEC:APPEND  s v VEC:APPEND  s" ;" v VEC:APPEND ;

: LOG-SCALAR ( JSON:value ^VEC:vector<u8> -- ) {: v out:^ :}
   v JSON:STRING? 0= if s" scalar " v JSON:TEXT$ out LOG exit then
   s\" \"" out VEC:APPEND
   v out JSON:APPEND-STRING
   s" " s" " out LOG ;

: AT-END ( -- )  LEVEL @ OUTSIDE @ = if -1 OUTSIDE ! then ;

: OPEN-LEVEL ( str -- ) {: tag:str :}
   1 LEVEL +!
   OUTSIDE @ 0< 0= if exit then
   tag s" " WANT @ LOG
   ASKED? 0= if LEVEL @ 1- OUTSIDE ! then ;

: SEE-EVENT ( JSON:event -- bool ) {: e :}
   e MATCH JSON:event
      open-object OF s" {" OPEN-LEVEL ENDOF
      open-array OF s" [" OPEN-LEVEL ENDOF
      name OF {: v :}
         OUTSIDE @ 0< if
            s" name " v JSON:TEXT$ WANT @ LOG
            ASKED? 0= if LEVEL @ OUTSIDE ! then
         then
      ENDOF
      scalar OF {: v :}
         OUTSIDE @ 0< if v WANT @ LOG-SCALAR else AT-END then
      ENDOF
      close OF {: v :}
         -1 LEVEL +!
         OUTSIDE @ 0< if
            v JSON:OBJECT? if s" }" else s" ]" then s" " WANT @ LOG
         else AT-END then
      ENDOF
   ;MATCH
   true ;

\ A part that is not whole characters logs a mark no event has.
: SEE-TEXT ( str bool -- ) {: part:str more:bool :}
   IN-TEXT @ 0= if s\" \"" GOT @ VEC:APPEND then
   part GOT @ VEC:APPEND
   part UTF8:VALID? 0= if s" !cut!" GOT @ VEC:APPEND then
   more if 1 IN-TEXT ! exit then
   0 IN-TEXT !
   s" " s" " GOT @ LOG ;

\ The answers no part turns on are false.
: SEE-TOKEN ( JSON:token -- bool ) {: t :}
   t MATCH JSON:token
      open-object OF s" {" s" " GOT @ LOG ASKED? ENDOF
      open-array OF s" [" s" " GOT @ LOG ASKED? ENDOF
      name OF {: v :} s" name " v JSON:TEXT$ GOT @ LOG ASKED? ENDOF
      scalar OF {: v :} s" scalar " v JSON:TEXT$ GOT @ LOG false ENDOF
      text OF {: part:str more:bool :} part more SEE-TEXT more ENDOF
      close-object OF s" }" s" " GOT @ LOG false ENDOF
      close-array OF s" ]" s" " GOT @ LOG false ENDOF
   ;MATCH ;

\ ---- feeding -----------------------------------------------------------------

\ Feeds BODY a copy, spoiled afterwards, so nothing the parser kept may lie in it.
: FEED-PIECE ( str bool -- ) {: s:str last:bool :}
   PIECE @ {: v:^ :}
   v EMPTY  s v VEC:APPEND
   P v VEC:BYTES last BODY @ JSON:FEED
   v VEC:COUNT 0 ?do [char] X >U8 v i VEC:AT c! loop ;

: PART-OF ( str n n -- str ) {: s:str at:n u:n :}
   s STR:DATA at + u >str ;

\ Feeds the text in pieces, cut answering a piece's length from its place and
\ the length left; the text's end comes with its last bytes, or after them
\ with an empty piece.
: FEED-CUT ( str bool [ n n -- n ] -- ) {: t:str after:bool cut :}
   t STR:LEN {: len:n :}
   0 begin
      {: at:n :}
      len at - {: left:n :}
      at left cut execute left min {: u:n :}
      at u + len =  after 0=  and {: last:bool :}
      t at u PART-OF last FEED-PIECE
      last if exit then
      at u + len = if s" " true FEED-PIECE exit then
      at u +
   again ;

\ FEED's code for the text, 0 for one it takes, its tokens in GOT.
: FED ( str bool n [ n n -- n ] -- n ) {: t:str after:bool out:n cut :}
   GOT @ out START-LOG
   [: SEE-TOKEN ;] BODY !
   [: t after cut FEED-CUT ;] catch ;

: PARSED ( str -- )  JSON:PARSE {: v :} ;

\ PARSE's code for the text, its rejection in SAID; 0 for a repeated name.
: VERDICT ( str -- n ) {: t:str :}
   [: t PARSED ;] catch {: code:n :}
   code SAID @ STATED
   code JSON:E-MEMBER = if 0 exit then
   code ;

: WALKED ( str n -- ) {: t:str out:n :}
   WANT @ out START-LOG
   t JSON:WRITTEN [: SEE-EVENT ;] JSON:WALK ;

\ A rejection up to its found part, which shows what the piece holds.
: PLACED$ ( str -- str ) {: s:str :}
   s s" , found " STR:FIND-SUB MATCH option
      none OF s ENDOF
      some OF {: at :} s STR:DATA at idx>n >str ENDOF
   ;MATCH ;

\ What follows the found part, whose bytes may be a `; ` too.
: FIX$ ( str -- str ) {: s:str :}
   s STR:LEN begin
      dup 2 < if drop s exit then
      s STR:DATA over 2 - + 2 >str s" ; " STR:= 0=
   while 1- repeat {: at:n :}
   s STR:DATA at + s STR:LEN at - >str ;

\ The failed parser throws the same again, then closed is ready.
: STILL-FAILED ( n -- ) {: code:n :}
   [: s" 1" true FEED-PIECE ;] catch code s" the code thrown again" PROP:AGREE
   code REASON:TEXT$ REFUSED @ VEC:BYTES s" the text thrown again" PROP:AGREE$
   P JSON:FEED-CLOSE ;

\ Holds one feeding of the text to PARSE's verdict, and to WALK's events in
\ WANT when that is 0.
: AGREES ( str n bool n [ n n -- n ] -- )
   {: t:str code:n after:bool out:n cut :}
   t after out cut FED {: got:n :}
   got REFUSED @ STATED
   got 0<> if got STILL-FAILED then
   got code s" code" PROP:AGREE
   code 0= if
      GOT @ VEC:BYTES WANT @ VEC:BYTES s" tokens" PROP:AGREE$ exit
   then
   REFUSED @ VEC:BYTES PLACED$  SAID @ VEC:BYTES PLACED$
   s" rejection" PROP:AGREE$
   REFUSED @ VEC:BYTES FIX$  SAID @ VEC:BYTES FIX$  s" fix" PROP:AGREE$ ;

\ ---- drawing a text ----------------------------------------------------------

: DOC+ ( str -- )  DOC @ VEC:APPEND ;

: DRAW-BLANKS ( -- )
   begin 3 PROP:MORE? while
      s\"  \t\n\r" 4 PROP:RND% 1 PART-OF DOC+
   repeat ;

\ Part of a string: plain runs shorter and longer than a cell, characters of
\ two to four bytes, and each kind of escape, surrogates paired and lone.
: STRING-PART$ ( n -- str )
   case
      0 of s" a" endof
      1 of s" plain text, longer than a cell" endof
      2 of s" é" endof
      3 of s" €" endof
      4 of s" 😀" endof
      5 of s\" \\n" endof
      6 of s\" \\\"" endof
      7 of s\" \\\\" endof
      8 of s\" \\u00e9" endof
      9 of s\" \\uD83D\\uDE00" endof
      10 of s\" \\ud83d" endof
      11 of s\" \\udE00" endof
      12 of s\" \\u0041" endof
      13 of s\" \x7F" endof
      s" 12" swap
   endcase ;

: DRAW-STRING-REST ( -- )
   begin 4 PROP:MORE? while 15 PROP:RND% STRING-PART$ DOC+ repeat
   s\" \"" DOC+ ;

: NUMBER$ ( n -- str )
   case
      0 of s" 0" endof
      1 of s" -7" endof
      2 of s" 12.50" endof
      3 of s" 1e5" endof
      4 of s" -0.25E-10" endof
      5 of s" 6E+2" endof
      s" 123456789012345678901234567890" swap
   endcase ;

: LITERAL$ ( n -- str )
   case
      0 of s" null" endof
      1 of s" true" endof
      s" false" swap
   endcase ;

: DRAW-LEAF ( -- )
   3 PROP:RND% {: kind:n :}
   kind 0= if 3 PROP:RND% LITERAL$ DOC+ exit then
   kind 1 = if 7 PROP:RND% NUMBER$ DOC+ exit then
   s\" \"" DOC+ DRAW-STRING-REST ;

\ A member's name; two members drawn alike repeat it.
: DRAW-NAME ( -- )
   s\" \"" DOC+
   s" abcdefghij" 10 PROP:RND% 1 PART-OF DOC+
   DRAW-STRING-REST
   DRAW-BLANKS  s" :" DOC+  DRAW-BLANKS ;

: DRAW-VALUE ( n -- ) {: depth:n :}
   depth 0= if DRAW-LEAF exit then
   3 PROP:RND% {: kind:n :}
   kind 0= if DRAW-LEAF exit then
   kind 1 = if s" [" else s" {" then DOC+  DRAW-BLANKS
   0 begin dup 5 <  3 PROP:MORE?  and while
      dup 0<> if s" ," DOC+  DRAW-BLANKS then
      kind 2 = if DRAW-NAME then
      depth 1- RECURSE  DRAW-BLANKS
      1+
   repeat drop
   kind 1 = if s" ]" else s" }" then DOC+ ;

\ A byte JSON's syntax turns on, or one no text holds there.
: BREAK$ ( -- str )
   s\" \"\\{}[]:,0-.eud8t \n\x01\x80\xC3\xE2\xED\xF0\xFF" {: s:str :}
   s  s STR:LEN PROP:RND%  1 PART-OF ;

\ Writes BREAK$'s byte over the text's at a drawn place, before it, or cuts
\ the text there.
: BREAK ( -- )
   DOC @ VEC:COUNT PROP:RND% {: at:n :}
   DOC @ VEC:BYTES {: t:str :}
   3 PROP:RND% {: way:n :}
   PIECE @ EMPTY
   t 0 at PART-OF PIECE @ VEC:APPEND
   way 2 < if BREAK$ PIECE @ VEC:APPEND then
   way 2 < if
      at way + {: from:n :}
      t from  t STR:LEN from -  PART-OF PIECE @ VEC:APPEND
   then
   DOC @ EMPTY  PIECE @ VEC:BYTES DOC+ ;

: DRAW-DOC ( -- )
   DOC @ EMPTY
   DRAW-BLANKS  3 DRAW-VALUE  DRAW-BLANKS
   2 PROP:RND% 0<> if BREAK then ;

\ ---- the comparison ----------------------------------------------------------

: WHOLE ( n n -- n )  nip ;
: BYTEWISE ( n n -- n )  2drop 1 ;

\ All that is left, or a length of 0 to 9.
: DRAWN-CUT ( n n -- n )
   nip 11 PROP:RND% {: k:n :}
   k 0<> if drop k 1- then ;

: AFTER? ( -- bool )  2 PROP:RND% 0<> ;

48 constant SHORT-MOST      \ the longest text cut in two at each byte

: CUT-ALL ( str n -- ) {: t:str code:n :}
   t STR:LEN SHORT-MOST > if exit then
   t STR:LEN 1 ?do
      i {: first:n :}
      t code false -1 [: swap 0= if drop first then ;] AGREES
   loop ;

\ Each name and open left out in turn, whole and by the byte.
: PASS-EACH ( str -- ) {: t:str :}
   ASKED @ 0 ?do
      t i WALKED
      t 0 false i [: WHOLE ;] AGREES
      t 0 false i [: BYTEWISE ;] AGREES
   loop ;

\ ---- the tokens written back --------------------------------------------------

\ Writes the token, then takes the writer's bytes and empties it.
: WRITE-ONE ( JSON:token -- ) {: t :}
   W t JSON:WRITE-TOKEN JSON:WRITTEN$ KEPT @ VEC:APPEND
   OUT @ EMPTY ;

: WRITE-EACH ( JSON:token -- bool )
   WRITE-ONE true ;

\ Leaves what the body writes of the text in KEPT.
: KEEP ( str [ JSON:token -- bool ] [ n n -- n ] -- )
   {: t:str body cut :}
   KEPT @ EMPTY  W OUT @ JSON:OPEN drop
   body BODY !
   t false cut FEED-CUT
   W JSON:CLOSE ;

: SAME-BACK ( str [ n n -- n ] -- ) {: t:str cut :}
   t [: WRITE-EACH ;] cut KEEP
   KEPT @ VEC:BYTES t JSON:VALUE= bool>n -1 s" written back" PROP:AGREE ;

: BACK-ALL ( str -- ) {: t:str :}
   t [: BYTEWISE ;] SAME-BACK
   t STR:LEN SHORT-MOST > if exit then
   t STR:LEN 1 ?do
      i {: first:n :}
      t [: swap 0= if drop first then ;] SAME-BACK
   loop ;

\ VALUE= equals no text that repeats a member name.
: REPEATS? ( str -- bool ) {: t:str :}
   [: t PARSED ;] catch 0<> ;

\ One piece has the whole of PARSE's text, and a text cut anywhere its place.
: FEEDS-AS-PARSE? ( -- bool )
   DRAW-DOC
   DOC @ VEC:BYTES {: t:str :}
   t PROP:NOTE
   t VERDICT {: code:n :}
   code 0= if t -1 WALKED then
   ASKED @ {: asks:n :}
   t code AFTER? -1 [: DRAWN-CUT ;] AGREES
   t code AFTER? -1 [: BYTEWISE ;] AGREES
   t code CUT-ALL
   t code false -1 [: WHOLE ;] AGREES
   code 0<> if
      REFUSED @ VEC:BYTES SAID @ VEC:BYTES s" whole rejection" PROP:AGREE$
      true exit
   then
   asks ASKED !  t PASS-EACH
   t REPEATS? 0= if t BACK-ALL then
   true ;

2000 constant CASES
TYPED-VARIABLE CASE-RUN PROP:config

: TEST-DRAWN ( -- )
   s" FEED gives a drawn text's tokens or PARSE's rejection however it is cut" T-LABEL
   CASES CASE-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED CASE-RUN PROP-CONFIG:SEED !
   CASE-RUN [: FEEDS-AS-PARSE? ;] PROP:CHECK TTRUE ;

\ ---- single texts ------------------------------------------------------------

: GOT= ( str -- )  GOT @ VEC:BYTES swap T$= ;

variable TEXTS

\ Passes over the rest of a string after its first text.
: SEE-HEAD ( JSON:token -- bool ) {: t :}
   t MATCH JSON:token
      open-object OF true ENDOF
      open-array OF true ENDOF
      name OF {: v :} true ENDOF
      scalar OF {: v :} s" scalar " v JSON:TEXT$ GOT @ LOG true ENDOF
      text OF {: part:str more:bool :}
         1 TEXTS +!  s" text " part GOT @ LOG false
      ENDOF
      close-object OF true ENDOF
      close-array OF s" ]" s" " GOT @ LOG true ENDOF
   ;MATCH ;

: FEED-HEAD ( str bool -- )
   {: s:str last:bool :}
   P s last [: SEE-HEAD ;] JSON:FEED ;

: TEST-HEAD ( -- )
   s" false after a string's first text passes over the rest of it alone" T-LABEL
   GOT @ EMPTY  0 TEXTS !
   s\" [[\"abc" false FEED-HEAD
   s\" def\\u00" false FEED-HEAD
   s\" e9\\" false FEED-HEAD
   s\" \"g\",\"x\"],2]" true FEED-HEAD
   s" text abc;text x;];scalar 2;];" GOT=
   TEXTS @ 2 T= ;

variable BORROWED

: SEE-LENT ( str JSON:token -- str bool ) {: piece:str t :}
   piece t MATCH JSON:token
      open-object OF ENDOF
      open-array OF ENDOF
      name OF {: v :} ENDOF
      scalar OF {: v :} ENDOF
      text OF {: part:str more:bool :}
         part STR:DATA piece STR:DATA - {: at:n :}
         at 0 >=  at piece STR:LEN <  and if part STR:LEN BORROWED +! then
      ENDOF
      close-object OF ENDOF
      close-array OF ENDOF
   ;MATCH true ;

: TEST-LENT ( -- )
   s" a run with no escape is lent from the piece, one with an escape is not" T-LABEL
   0 BORROWED !
   s\" [\"plain é\",\"with\\n\",\"cut" {: s:str :}
   s P s false [: SEE-LENT ;] JSON:FEED drop
   P JSON:FEED-CLOSE
   BORROWED @ 11 T= ;

$100000007 constant E-BODY

: SEE-STOP ( JSON:token -- bool ) {: t :}
   t MATCH JSON:token
      open-object OF ENDOF
      open-array OF ENDOF
      name OF {: v :} ENDOF
      scalar OF {: v :} s" the body stopped" E-JSON-READ-EOF REASON:THROW ENDOF
      text OF {: part:str more:bool :} E-BODY throw ENDOF
      close-object OF ENDOF
      close-array OF ENDOF
   ;MATCH true ;

: FEED-STOP ( str -- ) {: s:str :}
   P s false [: SEE-STOP ;] JSON:FEED ;

: TEST-BODY-THROW ( -- )
   s" a body's throw, a reader's code too, fails the parser with its own text" T-LABEL
   [: s" [1" FEED-STOP s" ," FEED-STOP ;] E-JSON-READ-EOF TTHROWSQ
   E-JSON-READ-EOF REASON:TEXT$ s" the body stopped" T$=
   [: s" ]" FEED-STOP ;] E-JSON-READ-EOF TTHROWSQ
   E-JSON-READ-EOF REASON:TEXT$ s" the body stopped" T$=
   P JSON:FEED-CLOSE
   [: s\" [\"x\"" FEED-STOP ;] E-BODY TTHROWSQ
   [: s" ]" FEED-STOP ;] E-BODY TTHROWSQ
   P JSON:FEED-CLOSE  P JSON:FEED-CLOSE
   s" [1]" true -1 [: WHOLE ;] FED 0 T=
   s" [;scalar 1;];" GOT= ;

: TEST-PLACE ( -- )
   s" a rejection's line and column count every piece of its own text" T-LABEL
   s\" [1,\n2]\n" false -1 [: BYTEWISE ;] FED 0 T=
   s\" {\"a\":\n [1,\n  x]}" false -1 [: BYTEWISE ;] FED
   E-JSON-READ-MALFORMED T=
   E-JSON-READ-MALFORMED REASON:TEXT$ {: said:str :}
   said PLACED$ said STR:LEN 0<> TTRUE
   s" 3:3: expected a value" T$=
   P JSON:FEED-CLOSE ;

: TEST-FIX ( -- )
   s" a missing value's fix knows the colon an earlier piece held" T-LABEL
   s\" {\"a\":]" false -1 [: BYTEWISE ;] FED E-JSON-READ-MALFORMED T=
   E-JSON-READ-MALFORMED REASON:TEXT$ FIX$ s" write the member's value" T$=
   P JSON:FEED-CLOSE ;

: KEPT= ( str -- )  KEPT @ VEC:BYTES swap T$= ;

variable DEPTH          \ containers open in what KEEP-TWO keeps

\ Keeps the members b and e of the text's object.
: KEEP-TWO ( JSON:token -- bool ) {: t :}
   t MATCH JSON:token
      open-object OF 1 DEPTH +! true ENDOF
      open-array OF 1 DEPTH +! true ENDOF
      name OF {: v :}
         DEPTH @ 1 >  v s" b" JSON:STRING= or  v s" e" JSON:STRING= or
      ENDOF
      scalar OF {: v :} true ENDOF
      text OF {: part:str more:bool :} true ENDOF
      close-object OF -1 DEPTH +! true ENDOF
      close-array OF -1 DEPTH +! true ENDOF
   ;MATCH {: keep:bool :}
   keep if t WRITE-ONE then
   keep ;

: TEST-KEEP ( -- )
   s" the tokens of two members of five make an object of those two" T-LABEL
   0 DEPTH !
   s\" {\"a\":[1,{}], \"b\": {\"a\":[1, {\"c\":\"d\"}, []]}, \"c\":\"no\", \"d\":{\"b\":2}, \"e\":\"\\u0065nd\"}"
   [: KEEP-TWO ;] [: BYTEWISE ;] KEEP
   s\" {\"b\":{\"a\":[1,{\"c\":\"d\"},[]]},\"e\":\"end\"}" KEPT= ;

: WRITE-PART ( str bool -- ) {: part:str more:bool :}
   W part more JSON-TOKEN:TEXT JSON:WRITE-TOKEN
   more if JSON:WRITE-STRING-END then drop ;

\ Keeps each string's first text alone.
: KEEP-HEAD ( JSON:token -- bool ) {: t :}
   t MATCH JSON:token
      open-object OF W t JSON:WRITE-TOKEN drop true ENDOF
      open-array OF W t JSON:WRITE-TOKEN drop true ENDOF
      name OF {: v :} W t JSON:WRITE-TOKEN drop true ENDOF
      scalar OF {: v :} W t JSON:WRITE-TOKEN drop true ENDOF
      text OF {: part:str more:bool :} part more WRITE-PART false ENDOF
      close-object OF W t JSON:WRITE-TOKEN drop true ENDOF
      close-array OF W t JSON:WRITE-TOKEN drop true ENDOF
   ;MATCH ;

: TEST-KEEP-HEAD ( -- )
   s" a string its body cuts and ends is what the body kept" T-LABEL
   W OUT @ JSON:OPEN drop
   P s\" {\"a\":[\"abc" false [: KEEP-HEAD ;] JSON:FEED
   P s\" def\\n\",\"g\"]}" true [: KEEP-HEAD ;] JSON:FEED
   W JSON:WRITTEN$ s\" {\"a\":[\"abc\",\"g\"]}" T$=
   W JSON:CLOSE ;

\ Past the depth record's 64 levels the parser owns a mapping, which the next
\ text reuses and FEED-CLOSE frees.
200 constant FAR

: FAR$ ( -- str )
   DOC @ EMPTY
   FAR 0 ?do s\" {\"a\":[" DOC+ loop
   FAR 0 ?do s" ]}" DOC+ loop
   DOC @ VEC:BYTES ;

: FAR-TWICE ( str -- ) {: t:str :}
   2 0 do
      t false -1 [: BYTEWISE ;] FED 0 T=
      GOT @ VEC:BYTES WANT @ VEC:BYTES T$=
   loop
   P JSON:FEED-CLOSE ;

: TEST-FAR ( -- )
   s" two texts nested past the depth record leave no mapping of one parser" T-LABEL
   FAR$ {: t:str :}
   t -1 WALKED
   \ The first run grows the test's own vectors.
   t FAR-TWICE
   [: t FAR-TWICE ;] MAPPED:RELEASED? TTRUE ;

\ A task halted before its FEED starts.
: ALIGN8 ( -- )  here FFI:>CELL 7 and 8 swap - 7 and allot ;
ALIGN8
variable HALT-FED
variable HALT-UNWOUND
TYPED-VARIABLE HALT-PARSER JSON:parser
TASK:MIN-STACK TASK:TASK HALT-TASK

: SEE-ALL ( JSON:token -- bool ) {: t :}  true ;

: HALT-FEED ( -- )
   HALT-PARSER s" [1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20]" true
   [: SEE-ALL ;] JSON:FEED
   1 HALT-FED atomic! ;

: HALT-WORK ( -- )
   begin TASK:HALTED? 0= while TASK:WAIT repeat
   [: HALT-FEED ;] [: 1 HALT-UNWOUND atomic! ;] finally ;

: TEST-HALT ( -- )
   s" a halted task's FEED unwinds before the piece ends, with no body error" T-LABEL
   ['] HALT-WORK HALT-TASK TASK:ACTIVATE
   HALT-TASK TASK:HALT
   [: HALT-TASK TASK:DONE? ;] TEST-WAIT:POLL
   HALT-FED atomic@ 0 T=
   HALT-UNWOUND atomic@ 1 T=
   HALT-TASK TASK:THROW@ 0 T=
   HALT-TASK TASK:JOIN MATCH result
      ok OF drop T-FAIL ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   HALT-PARSER JSON:FEED-CLOSE ;

: MAKE ( ^^VEC:vector<u8> -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES swap ! ;

: DELETE ( ^^VEC:vector<u8> -- )  @ VEC:DELETE ;

public

: RUN ( -- )
   DOC MAKE  PIECE MAKE  WANT MAKE  GOT MAKE  SAID MAKE  REFUSED MAKE
   OUT MAKE  KEPT MAKE
   TEST-HEAD
   TEST-LENT
   TEST-BODY-THROW
   TEST-PLACE
   TEST-FIX
   TEST-KEEP
   TEST-KEEP-HEAD
   TEST-FAR
   TEST-HALT
   TEST-DRAWN
   P JSON:FEED-CLOSE
   KEPT DELETE  OUT DELETE
   REFUSED DELETE  SAID DELETE  GOT DELETE  WANT DELETE  PIECE DELETE  DOC DELETE ;

;package

T-RESET
JSON-FEED-TEST:RUN
T-REPORT
s" json-feed-test: ok" type cr
