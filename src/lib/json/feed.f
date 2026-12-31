\ feed.f - JSON:FEED, a JSON text read in pieces cut anywhere: a parser keeps
\ the text's place between them; and JSON:WRITE-TOKEN, which writes its tokens
\ back. The part FEED of package JSON.
\
\ The structure is read.f's: its states, its depth and its STEP. This file
\ owns the lexical states, which say what a piece's end cut. The parser's
\ cursor reads a window: the piece, or the carry while that holds the bytes a
\ piece's end cut, whose first is then the window's.
\
\   state    input                                  output            next
\   between  white space, a comma due there                           between
\            a string value's quote                                   text
\            a name, its closing quote in the piece  name             colon
\            a name the piece's end cuts            quote to carry    name
\            a scalar the piece's end may cut       byte to carry     scalar
\            any other token                        it                between
\            the text's end                                           between
\   text     bytes up to the closing quote          the last text     between
\            bytes up to the piece's end, or to an
\            item (an escape or a UTF-8 sequence)
\            it cuts, the item to the carry         text              text
\   name     bytes up to the closing quote          name              colon
\            bytes up to the piece's end            all to carry      name
\   scalar   bytes up to its end or the text's      scalar            between
\            bytes up to the piece's end            all to carry      scalar
\   colon    white space, then `:`                                    between
\   any      a byte it does not take, the text's
\            end where it takes none, a throw of
\            the body                               the throw         failed
\
\ While `over` is not 0 the body has passed the value over: the same
\ transitions run and give nothing, until the value ends at that depth.
\ `failed` is the cursor's failure code: each later FEED throws it again, with
\ the text its throw stated, which the carry then holds. The text's end in
\ `between` leaves the parser as a new one, its storage kept. Only bytes not
\ yet scanned enter a carried name, number or literal, so a cut token takes
\ time linear in its length however small the pieces are.
\ STORAGE CLASS. CALLER-OWNED: the caller owns the parser and the pieces, each
\ needed only for its call. The parser owns the carry and its cursor's depth
\ mapping, which FEED-CLOSE frees. No module state.

require src/lib/heap.f
require src/lib/reason.f
require src/lib/span.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/adt/nullable.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/json/copy.f
require src/lib/json/value.f

package JSON

ENUM lexeme DERIVE eq between text name scalar colon ;ENUM

public

\ Where a text stands between two pieces. Zero-filled storage is ready for a
\ text's first piece.
STRUCTURE parser OPAQUE DERIVE addr
   FIELD window cursor
   FIELD carry nullable<VEC:vector<u8>>
   FIELD rest str      \ the piece from where the carry ends, while it is read
   FIELD cut lexeme
   FIELD escaping bool \ a carried name ends in a backslash of its own
   FIELD over n        \ 1 + the depth of the value passed over, 0 for none
   FIELD lent bool     \ the body is running
   FIELD base n        \ the window's first byte's offset in the text
   FIELD lines n       \ line ends passed, and the last line's first offset
   FIELD line-at n
   FIELD tail n        \ bytes at the piece's end that a number may hold
;STRUCTURE

\ What FEED hands its body, lent for that call. A name is the member's name as
\ written, a string value; a scalar is a number, true, false or null. A word
\ that rejects either counts its place from the bytes lent, not from the
\ text's start. A string value comes decoded as one text or more, each of
\ whole characters, `more` false on its last. A close ends the innermost open
\ container.
ENUM token
   VARIANT open-object ;VARIANT
   VARIANT open-array ;VARIANT
   VARIANT name FIELD value value ;VARIANT
   VARIANT scalar FIELD value value ;VARIANT
   VARIANT text FIELD part str FIELD more bool ;VARIANT
   VARIANT close-object ;VARIANT
   VARIANT close-array ;VARIANT
;ENUM

private

package FEED

\ ---- the window and the carry ------------------------------------------------

: CARRY ( ^parser -- ^VEC:vector<u8> ) {: p:^ :}
   p PARSER-CARRY @ MATCH nullable
      none OF
         HEAP:ALLOCATOR VEC:NEW-BYTES dup NULLABLE:SOME p PARSER-CARRY !
      ENDOF
      some OF ENDOF
   ;MATCH ;

: HELD ( ^parser -- n )
   PARSER-CARRY @ MATCH nullable
      none OF 0 ENDOF
      some OF VEC:COUNT ENDOF
   ;MATCH ;

: EMPTY-CARRY ( ^parser -- ) {: p:^ :}
   p HELD 0<> if p CARRY 0 VEC:RESIZE then ;

: FREE-CARRY ( ^parser -- ) {: p:^ :}
   p PARSER-CARRY @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE p PARSER-CARRY ! ;

: WINDOW! ( ^cursor str n -- ) {: c:^ s:str at:n :}
   s STR:DATA c CURSOR-SRC !
   s STR:LEN c CURSOR-SRC-LEN !
   at c CURSOR-POS ! ;

\ The window reads the str from its start, at offset base in the text.
: AIM ( ^parser str n -- ) {: p:^ s:str base:n :}
   p PARSER-WINDOW s 0 WINDOW!
   base p PARSER-BASE ! ;

: LEFT ( ^cursor -- n ) {: c:^ :}
   c CURSOR-SRC-LEN @ c CURSOR-POS @ - ;

: LEFT$ ( ^cursor -- str ) {: c:^ :}
   c CURSOR-SRC @ c CURSOR-POS @ +  c LEFT >str ;

\ The place's offset in the text.
: TEXT-AT ( ^parser -- n ) {: p:^ :}
   p PARSER-BASE @ p PARSER-WINDOW CURSOR-POS @ + ;

\ Moves the window's next n bytes to the carry.
: KEEP ( ^parser n -- ) {: p:^ n:n :}
   p PARSER-WINDOW {: c:^ :}
   c LEFT$ STR:DATA n >str p CARRY VEC:APPEND
   c n ADVANCE-N ;

\ From the piece, at the byte after the carry's last, to the carry.
: AIM-CARRY ( ^parser -- ) {: p:^ :}
   p PARSER-WINDOW LEFT$ p PARSER-REST !
   p  p CARRY VEC:BYTES  p TEXT-AT p HELD -  AIM ;

\ From the carry to the piece, back bytes before the carry's end.
: AIM-REST ( ^parser n -- ) {: p:^ back:n :}
   p PARSER-REST @ {: rest:str :}
   p  rest STR:DATA back -  rest STR:LEN back + >str
   p PARSER-BASE @ p HELD + back -  AIM ;

\ Leaves the carry its bytes from..end-1.
: CUT-CARRY ( ^parser n n -- ) {: p:^ from:n end:n :}
   p CARRY {: v:^ :}
   v from VEC:AT  v 0 VEC:AT  end from - BYTE-COPY
   v end from - VEC:RESIZE-N ;

\ ---- what the body is given --------------------------------------------------

: GIVE ( R ^parser token [ R token -- R bool ] -- R bool )
   {: p:^ t body :}
   true p PARSER-LENT !
   t body execute
   false p PARSER-LENT ! ;

: PASSING? ( ^parser -- bool )  PARSER-OVER @ 0<> ;

\ Passes over the value the cursor reads next, or is in.
: PASS-VALUE ( ^parser -- ) {: p:^ :}
   p PARSER-WINDOW CURSOR-DEPTH @ 1+ p PARSER-OVER ! ;

\ At a value's end: whether it was passed over. The last of it ends the pass.
: PASSED? ( ^parser -- bool ) {: p:^ :}
   p PARSER-OVER @ {: over:n :}
   over 0= if false exit then
   over p PARSER-WINDOW CURSOR-DEPTH @ 1+ = if 0 p PARSER-OVER ! then
   true ;

: OPENED ( n -- token )
   T-OBJ = if JSON-TOKEN:OPEN-OBJECT else JSON-TOKEN:OPEN-ARRAY then ;

\ The scalar or close the cursor is on.
: ENDED ( ^cursor n -- token ) {: c:^ tok:n :}
   tok T-OBJ-END = if JSON-TOKEN:CLOSE-OBJECT exit then
   tok T-ARR-END = if JSON-TOKEN:CLOSE-ARRAY exit then
   c CURSOR-SRC @ c CURSOR-TOK-AT @ c CURSOR-TOK-LEN @ VALUE-MAKE
   JSON-TOKEN:SCALAR ;

\ Gives the token STEP or READ-VALUE answered. An opened container is the
\ value passed over, begun one level up.
: GIVE-TOKEN ( R ^parser n [ R token -- R bool ] -- R )
   {: p:^ tok:n body :}
   tok OPENER? if
      p PASSING? if exit then
      p tok OPENED body GIVE if exit then
      p PARSER-WINDOW CURSOR-DEPTH @ p PARSER-OVER ! exit
   then
   p PASSED? if exit then
   p p PARSER-WINDOW tok ENDED body GIVE drop ;

\ Gives the name whose opening quote is at `at`, the cursor on its closing one.
: GIVE-NAME ( R ^parser n [ R token -- R bool ] -- R )
   {: p:^ at:n body :}
   p PARSER-WINDOW {: c:^ :}
   c ADVANCE
   LEXEME-COLON p PARSER-CUT !
   p PASSING? if exit then
   p  c CURSOR-SRC @ at  c CURSOR-POS @ at -  VALUE-MAKE JSON-TOKEN:NAME
   body GIVE 0= if p PASS-VALUE then ;

\ The window's u bytes at `at`, decoded into the carry when one is an escape.
\ In the carry they are decoded in place, which never passes the source.
: PART$ ( ^parser n n bool -- str ) {: p:^ at:n u:n esc:bool :}
   p PARSER-WINDOW {: c:^ :}
   esc 0= if c CURSOR-SRC @ at + u >str exit then
   c at u true false T-STR PUBLISH-STRING
   p CARRY {: v:^ :}
   c v 0 DECODE-INTO {: n:n :}
   v 0 VEC:AT n >str ;

\ Gives the string's bytes from `at` to the cursor, the last when closed.
: GIVE-TEXT ( R ^parser n bool bool [ R token -- R bool ] -- R )
   {: p:^ at:n esc:bool closed:bool body :}
   p PASSING? if exit then
   p PARSER-WINDOW CURSOR-POS @ at - {: u:n :}
   u 0= closed 0= and if exit then
   p  p at u esc PART$ closed 0= JSON-TOKEN:TEXT  body GIVE
   closed or if exit then
   p PASS-VALUE ;

\ ---- strings -----------------------------------------------------------------

12 constant ITEM-MOST       \ the longest item: a surrogate pair's two escapes

\ The length of the UTF-8 sequence b leads, 1 for a byte that leads none.
: LEAD-LEN ( n -- n ) {: b:n :}
   b UTF2-MIN < b UTF4-END >= or if 1 exit then
   b UTF2-END < if 2 exit then
   b UTF3-END < if 3 else 4 then ;

: CHAR-AT ( str n -- n ) {: s:str i:n :}
   s STR:DATA i + c@ ;

\ Whether the \u escape's digits begin a high surrogate's, D8 to DB.
: HIGH-ESCAPE? ( str -- bool ) {: s:str :}
   s 2 CHAR-AT $20 or [char] d <> if false exit then
   s 3 CHAR-AT {: c:n :}
   c STR:HEX-DIGIT? 0= if false exit then
   c STR:HEX-DIGIT-VALUE 8 - 4 u< ;

\ How many bytes from the escape's backslash settle it, given those there: a
\ high surrogate's also tell whether a low one follows it.
: ESCAPE-LEN ( str -- n ) {: s:str :}
   s STR:LEN {: u:n :}
   u 2 < if 2 exit then
   s 1 CHAR-AT CH-U <> if 2 exit then
   u 6 < if 6 exit then
   s HIGH-ESCAPE? 0= if 6 exit then
   u 7 < if 7 exit then
   s 6 CHAR-AT BACKSLASH <> if 7 exit then
   u 8 < if 8 exit then
   s 7 CHAR-AT CH-U <> if 8 exit then
   ITEM-MOST ;

\ Whether the window ends inside the item at the cursor, whose first byte is b.
: CUT-ITEM? ( ^cursor n -- bool ) {: c:^ b:n :}
   b BACKSLASH = if c LEFT$ ESCAPE-LEN else b LEAD-LEN then
   c LEFT > ;

\ Checks a string on from the cursor to its closing quote, or to the window's
\ end or the item that cuts, unless the text ends there; whether it passed an
\ escape, and whether it is on the quote.
: SCAN-TEXT ( ^cursor bool -- bool bool ) {: c:^ last:bool :}
   \ An item that starts before `clear` is whole.
   c CURSOR-SRC-LEN @  last 0= if ITEM-MOST 1- - then {: clear:n :}
   false begin
      c SKIP-PLAIN or
      c EOF? if last if E-JSON-READ-STRING throw then false exit then
      c PEEK {: b:n :}
      b DQ = if true exit then
      c CURSOR-POS @ clear >= if c b CUT-ITEM? if false exit then then
      b BACKSLASH = if drop c SCAN-ESC drop true else c b SCAN-UTF8 then
   again ;

\ Reads the string value on through the window, or to an item its end cuts.
: READ-TEXT ( R ^parser bool [ R token -- R bool ] -- R )
   {: p:^ last:bool body :}
   p PARSER-WINDOW {: c:^ :}
   c CURSOR-POS @ {: at:n :}
   c last SCAN-TEXT {: esc:bool closed:bool :}
   p at esc closed body GIVE-TEXT
   closed 0= if exit then
   c ADVANCE
   LEXEME-BETWEEN p PARSER-CUT !
   c AFTER-VALUE
   p PASSED? drop ;

\ Reads the carried item with the piece's next bytes after it. The carry keeps
\ an item still cut, and one after a lone high surrogate's escape.
: READ-CUT-TEXT ( R ^parser bool [ R token -- R bool ] -- R )
   {: p:^ last:bool body :}
   p PARSER-WINDOW {: c:^ :}
   p HELD {: held:n :}
   p  ITEM-MOST held - c LEFT min  KEEP
   c EOF? last and {: ends:bool :}
   p AIM-CARRY
   p ends body READ-TEXT
   c CURSOR-POS @ {: at:n :}
   at 0= if p HELD else at held max then {: end:n :}
   p p HELD end - AIM-REST
   p at end CUT-CARRY ;

: TEXT-TURN ( R ^parser bool [ R token -- R bool ] -- R )
   {: p:^ last:bool body :}
   p HELD 0<> if p last body READ-CUT-TEXT exit then
   p last body READ-TEXT
   p EMPTY-CARRY
   p PARSER-CUT @ LEXEME-TEXT LEXEME-EQ if
      p  p PARSER-WINDOW LEFT  KEEP
   then ;

\ ---- names, numbers and literals ---------------------------------------------

: BEGIN-CARRY ( ^parser lexeme -- ) {: p:^ kind :}
   p 1 KEEP
   false p PARSER-ESCAPING !
   kind p PARSER-CUT ! ;

\ Reads the name at the cursor, or carries its quote when the window cuts it.
: READ-NAME ( R ^parser bool [ R token -- R bool ] -- R )
   {: p:^ last:bool body :}
   p PARSER-WINDOW {: c:^ :}
   c CURSOR-POS @ {: at:n :}
   c ADVANCE
   c last SCAN-TEXT nip if p at body GIVE-NAME exit then
   at c CURSOR-POS !
   p LEXEME-NAME BEGIN-CARRY ;

\ The index after the closing quote of the carried name the window goes on
\ with, and true, or the window's length and false. A control byte ends the
\ name too: it is rejected where the name is read.
: NAME-REST ( ^parser -- n bool ) {: p:^ :}
   p PARSER-WINDOW {: c:^ :}
   c CURSOR-SRC @ c CURSOR-SRC-LEN @ {: s:^ len:n :}
   c CURSOR-POS @ p PARSER-ESCAPING @ if 1+ then
   begin s swap len PLAIN-SKIP dup len < while
      s over + c@ {: b:n :}
      b DQ = b SP < or if 1+ true exit then
      b BACKSLASH = if 2 + else 1+ then
   repeat
   len > p PARSER-ESCAPING !
   len false ;

: NUMBER-REST ( ^cursor -- n ) {: c:^ :}
   c CURSOR-POS @ begin
      dup c CURSOR-SRC-LEN @ < if c over BYTE-AT NUM-CHAR? else false then
   while 1+ repeat ;

: LITERAL-LEN ( n -- n )  CH-F = if 5 else 4 then ;

\ The index after the carried scalar's last byte in the window, and whether the
\ scalar ends there.
: SCALAR-REST ( ^parser -- n bool ) {: p:^ :}
   p PARSER-WINDOW {: c:^ :}
   p CARRY 0 VEC:AT c@ {: b:n :}
   b LITERAL? if
      b LITERAL-LEN p HELD - {: need:n :}
      c CURSOR-POS @ need c LEFT min +  need c LEFT <= exit
   then
   c NUMBER-REST dup c CURSOR-SRC-LEN @ < ;

: TAIL-LEN ( str -- n ) {: s:str :}
   s STR:LEN begin
      dup 0 > if s over 1- CHAR-AT NUM-CHAR? else false then
   while 1- repeat
   s STR:LEN swap - ;

\ Whether the piece's end may cut the number or literal b starts.
: CUT-SCALAR? ( ^parser n -- bool ) {: p:^ b:n :}
   p PARSER-WINDOW LEFT {: left:n :}
   b LITERAL? if left b LITERAL-LEN < exit then
   b MINUS = b STR:DIGIT? or 0= if false exit then
   left p PARSER-TAIL @ <= ;

\ Carries the token on to its end or the window's; whether it is whole.
: CARRY-ON ( ^parser bool n bool -- bool ) {: p:^ last:bool end:n whole:bool :}
   p  end p PARSER-WINDOW CURSOR-POS @ -  KEEP
   whole last or ;

: BACK-TO-PIECE ( ^parser -- ) {: p:^ :}
   p 0 AIM-REST
   p EMPTY-CARRY ;

: NAME-TURN ( R ^parser bool [ R token -- R bool ] -- R )
   {: p:^ last:bool body :}
   p last p NAME-REST CARRY-ON 0= if exit then
   p AIM-CARRY
   p true body READ-NAME
   p BACK-TO-PIECE ;

: SCALAR-TURN ( R ^parser bool [ R token -- R bool ] -- R )
   {: p:^ last:bool body :}
   p last p SCALAR-REST CARRY-ON 0= if exit then
   p AIM-CARRY
   LEXEME-BETWEEN p PARSER-CUT !
   p PARSER-WINDOW {: c:^ :}
   p  c c PEEK READ-VALUE  body GIVE-TOKEN
   p BACK-TO-PIECE ;

\ ---- between tokens ----------------------------------------------------------

\ Counts the line end at the cursor. No token holds one, so these are all.
: COUNT-LINE ( ^parser -- ) {: p:^ :}
   p PARSER-LINES dup @ 1+ swap !
   p TEXT-AT 1+ p PARSER-LINE-AT ! ;

: PASS-BLANKS ( ^parser -- ) {: p:^ :}
   p PARSER-WINDOW {: c:^ :}
   begin
      c EOF? if exit then
      c PEEK {: b:n :}
      b WS? 0= if exit then
      b LF = if p COUNT-LINE then
      c ADVANCE
   again ;

\ Passes the blanks at the cursor, and a comma due there with the blanks after.
: PASS-COMMA ( ^parser -- ) {: p:^ :}
   p PASS-BLANKS
   p PARSER-WINDOW {: c:^ :}
   c EOF? if exit then
   c CURSOR-STATE @ ST-SEP =  c PEEK COMMA =  and if
      c COMMA DO-SEP drop
      p PASS-BLANKS
   then ;

\ The next text begins at the next piece.
: END-TEXT ( ^parser -- ) {: p:^ :}
   p s" " 0 AIM
   ST-VALUE p PARSER-WINDOW CURSOR-STATE !
   0 p PARSER-LINES !
   0 p PARSER-LINE-AT ! ;

\ Reads the token at the cursor, whose first byte is b, in a state that takes a
\ string there; false in any other, and for a token that is no string.
: READ-QUOTED ( R ^parser bool n [ R token -- R bool ] -- R bool )
   {: p:^ last:bool b:n body :}
   p PARSER-WINDOW CURSOR-STATE @ {: st:n :}
   b DQ <> st ST-MEMBER > or if false exit then
   st ST-ELEM <= if
      p PARSER-WINDOW ADVANCE
      LEXEME-TEXT p PARSER-CUT !
   else
      p last body READ-NAME
   then
   true ;

\ False once the text has ended.
: TOKEN-TURN ( R ^parser bool [ R token -- R bool ] -- R bool )
   {: p:^ last:bool body :}
   p PARSER-WINDOW {: c:^ :}
   p PASS-COMMA
   c EOF? if
      last 0= if true exit then
      c STEP drop p END-TEXT false exit
   then
   c PEEK {: b:n :}
   p last b body READ-QUOTED if true exit then
   last 0= c CURSOR-STATE @ ST-ELEM <= and if
      p b CUT-SCALAR? if p LEXEME-SCALAR BEGIN-CARRY true exit then
   then
   p c STEP body GIVE-TOKEN
   true ;

: COLON-TURN ( ^parser bool -- ) {: p:^ last:bool :}
   p PARSER-WINDOW {: c:^ :}
   p PASS-BLANKS
   c EOF? if last if E-JSON-READ-COLON throw then exit then
   c PEEK COLON <> if E-JSON-READ-COLON throw then
   c ADVANCE
   ST-VALUE c CURSOR-STATE !
   LEXEME-BETWEEN p PARSER-CUT ! ;

\ ---- the machine -------------------------------------------------------------

\ One transition; false once the text has ended.
: TURN ( R ^parser bool [ R token -- R bool ] -- R bool )
   {: p:^ last:bool body :}
   p PARSER-CUT @ MATCH lexeme
      between OF p last body TOKEN-TURN ENDOF
      text OF p last body TEXT-TURN true ENDOF
      name OF p last body NAME-TURN true ENDOF
      scalar OF p last body SCALAR-TURN true ENDOF
      colon OF p last COLON-TURN true ENDOF
   ;MATCH ;

\ A pending halt is served between transitions, where the parser is sound.
: HALT-TURN ( ^cursor -- ) {: c:^ :}
   c CURSOR-STEPS @ 1+ dup c CURSOR-STEPS !
   HALT-MASK and 0= if SERVE-HALT then ;

\ Runs the machine until the piece is used up or the text has ended.
: TURNS ( R ^parser bool [ R token -- R bool ] -- R )
   {: p:^ last:bool body :}
   p PARSER-WINDOW {: c:^ :}
   begin
      c EOF? last 0= and if exit then
      c HALT-TURN
      p last body TURN
   while repeat ;

\ ---- failures ----------------------------------------------------------------

\ More bytes than a rejection's found part reads.
REASON:QUOTE-MOST 8 + constant SHOWN-MOST

: NEAR ( str -- str ) {: s:str :}
   s STR:DATA  s STR:LEN SHOWN-MOST min >str ;

\ The byte before a value that is missing, as ADVICE reads it: the colon or
\ comma before it, which an earlier piece may hold.
: CARRY-PRIOR ( ^parser -- ) {: p:^ :}
   p PARSER-WINDOW {: c:^ :}
   c CURSOR-DEPTH @ 0= if exit then
   c IN-OBJECT? if COLON else COMMA then >U8 p CARRY VEC:PUSH c! ;

\ Puts the bytes at the rejected place, and what the piece holds after them,
\ in the carry, the cursor on them. A rejection in the carry stands before the
\ rest of the piece; one in the piece finds the carry empty.
: SHOW-PLACE ( ^parser -- ) {: p:^ :}
   p PARSER-WINDOW {: c:^ :}
   p HELD 0<> if
      p PARSER-REST @  c CURSOR-POS @
   else
      c LEFT$  p CARRY-PRIOR  p HELD
   then {: after:str at:n :}
   after NEAR p CARRY VEC:APPEND
   c p CARRY VEC:BYTES at WINDOW! ;

\ Throws the reader code read.f's words threw plain, with its place's text.
: REJECT-TEXT ( ^parser n -- ) {: p:^ code:n :}
   p PARSER-WINDOW {: c:^ :}
   p PARSER-LINES @ 1+  p TEXT-AT p PARSER-LINE-AT @ - 1+ {: line:n col:n :}
   p SHOW-PLACE
   c code ADVICE {: expect:str fix:str :}
   REASON:OPEN
   line col REASON:AT REASON:EXPECTED expect REASON:APPEND
   c c CURSOR-POS @ fix code REJECT-TAIL ;

\ Runs the machine, a rejection of the text stated with its place. A code the
\ body threw, a reader's too, is its own.
: READ-PIECE ( R ^parser bool [ R token -- R bool ] -- R )
   {: p:^ last:bool body :}
   [: p last body TURNS ;] catch {: code:n :}
   code 0= if exit then
   code READER-CODE? p PARSER-LENT @ 0= and if p code REJECT-TEXT then
   code throw ;

\ Keeps the failure just caught, its text in the carry.
: KEEP-FAILURE ( ^parser n -- ) {: p:^ code:n :}
   code REASON:KEEP {: text :}
   p FREE-CARRY
   text p PARSER-CARRY !
   code p PARSER-WINDOW CURSOR-FAIL ! ;

: REQUIRE-READY ( ^parser -- ) {: p:^ :}
   p PARSER-WINDOW CURSOR-FAIL @ {: code:n :}
   code 0= if exit then
   p PARSER-CARRY @ MATCH nullable
      none OF code throw ENDOF
      some OF VEC:BYTES code REASON:THROW ENDOF
   ;MATCH ;

public

: TAKE ( R ^parser str bool [ R token -- R bool ] -- R )
   {: p:^ piece:str last:bool body :}
   piece REQUIRE-SOURCE
   p REQUIRE-READY
   p piece p PARSER-BASE @ AIM
   piece TAIL-LEN p PARSER-TAIL !
   [: p last body READ-PIECE ;] catch {: code:n :}
   code 0<> if p code KEEP-FAILURE code throw then
   p PARSER-WINDOW CURSOR-SRC-LEN @ p PARSER-BASE +! ;

: RELEASE ( ^parser -- ) {: p:^ :}
   p FREE-CARRY
   p PARSER-WINDOW MORE-RELEASE
   0 p byte-view PARSER-BYTES SPAN:MAKE SPAN:FILL ;

;package

public

\ Takes the text's next piece, cut anywhere, and runs the body on each token
\ it completes; the bool is true with the text's last piece, which may be
\ empty. The body answers whether to give what the token begins: a name's
\ value, a container's tokens to its close, or the rest of a text with more;
\ after false that is checked but neither decoded nor given.
\ A text is checked as PARSE checks it but for repeated member names, and
\ rejected with PARSE's codes and text, its place counted over all the pieces
\ and its found part cut where the piece ends. After the last piece the parser
\ is ready for the next text. A rejection or a throw of the body fails the
\ parser: each later FEED throws the same code and text again, until
\ FEED-CLOSE. The body calls neither on this parser.
: FEED ( R ^parser str bool [ R token -- R bool ] -- R )
   FEED:TAKE ;

\ Frees what the parser holds, at any point of a text or after a failure, and
\ leaves it ready for a new text.
: FEED-CLOSE ( ^parser -- )
   FEED:RELEASE ;

private

: WRITE-DUE-COMMA ( ^writer -- ^writer ) {: w :}
   w  w COMMA-DUE? COPY-COMMA ;

\ Whether the writer is inside a string it began in parts.
: IN-PARTS? ( ^writer -- bool )
   JW-LAYOUT@ {: indent:n depth:n layout:writer-layout :}
   layout MATCH writer-layout
      fresh OF false ENDOF
      valued OF false ENDOF
      opened OF false ENDOF
      separated OF false ENDOF
      keyed OF false ENDOF
      quoting OF true ENDOF
   ;MATCH ;

: WRITE-TEXT ( ^writer str bool -- ^writer ) {: w part:str more:bool :}
   w IN-PARTS? 0= if w WRITE-DUE-COMMA WRITE-STRING-START drop then
   w part WRITE-STRING-PART
   more 0= if WRITE-STRING-END then ;

public

\ Writes one token as the writer's own, after the comma due there, so the
\ tokens of a text a body writes make a JSON text of exactly those. A body
\ that passes over the rest of a string it began ends it with
\ WRITE-STRING-END.
: WRITE-TOKEN ( ^writer token -- ^writer ) {: w t :}
   t MATCH token
      open-object OF w WRITE-DUE-COMMA WRITE-OBJECT-START ENDOF
      open-array OF w WRITE-DUE-COMMA WRITE-ARRAY-START ENDOF
      name OF {: v :}
         w WRITE-DUE-COMMA v [: WRITE-KEY ;] WITH-STRING
      ENDOF
      scalar OF {: v :} w WRITE-DUE-COMMA v TEXT$ WRITE-RAW ENDOF
      text OF {: part:str more:bool :} w part more WRITE-TEXT ENDOF
      close-object OF w WRITE-OBJECT-END ENDOF
      close-array OF w WRITE-ARRAY-END ENDOF
   ;MATCH ;

;package
