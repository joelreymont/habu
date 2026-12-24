\ Tokens retain spans in the codepoint-decoded query: the query as given
\ when it holds no \u or \U escape or byte not in UTF-8, else a decoded copy.
\ String and local-name escapes are decoded later, when reading terms.
\ The parser lexes each token as it reads on; a token lexed again from its
\ start reads as it did then. A token is accepted, rejected with the kind the
\ lexer had fixed before it rejected, or rejected without a kind (T-REJECTED).
\ A rejected token's text ends past what its rejection found. Its rejection
\ is thrown when the parser leaves it, asks the kind it lacks, or reads its
\ text or id when cut, so a parser rejection before it or at its start wins.
\ A source that ends early, at a bad escape or byte, is judged only before
\ that end: a parser rejection at the start of the token lexed to it, or one
\ a look at that token decides, is that token's own, whatever it might have
\ become.

require src/lib/sparql/syntax.f
require src/lib/sparql-term.f
require src/core/rejection.f
require src/lib/reason.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

package SPARQL
private

1 constant T-WORD
2 constant T-IRI
3 constant T-STRING
4 constant T-VAR
5 constant T-NAME
6 constant T-BNODE
7 constant T-INTEGER
8 constant T-DECIMAL
9 constant T-DOUBLE
10 constant T-LANG
11 constant T-PUNCT
\ A token the lexer rejects before it knows its kind.
12 constant T-REJECTED

\ At most SPELLINGS spellings take ids from 128, so ID-SLOTS is at most half
\ full and every probe ends at a free slot; a power of two, as ID-SLOT masks.
128 constant SPELLINGS
128 BUFFER: ID-BYTES  \ the text of each id below 128
SPELLINGS TYPED-BUFFER ID-TEXTS str  \ the spelling of id 128 + i
SPELLINGS 2 * TYPED-BUFFER ID-SLOTS n  \ the spellings' ids, 0 in a free slot
variable IDS
0 IDS !

: FILL-ID-BYTES ( -- ) 128 0 do i >U8 ID-BYTES i + c! loop ;
FILL-ID-BYTES

\ The text of id n.
: ID$ ( n -- str )
   {: id:n :}
   id 128 < if ID-BYTES id + 1 >str exit then
   id 128 - ID-TEXTS @ ;

\ Bit 5 folds A-Z into a-z, so texts equal in any case hash equal; SLOT-FITS?
\ tells apart the other texts it merges.
: TEXT-HASH ( str -- n )
   str> {: text size:n :}
   2166136261 size 0 ?do
      text i + c@ 32 or xor 16777619 *
   loop ;

\ Whether slot n is free or holds the id of the text.
: SLOT-FITS? ( str n -- bool )
   ID-SLOTS @ {: text:str id:n :}
   id 0= if true exit then
   id ID$ text STR:=CI ;

\ The slot that holds the text's id, else the free slot it would take.
: ID-SLOT ( str -- n )
   {: text:str :}
   text TEXT-HASH begin SPELLINGS 2 * 1- and
      text over SLOT-FITS? 0= while 1+ repeat ;

\ The id of the text, a longer text's in any case; 0 for a text with none.
: TEXT-ID ( str -- n )
   {: text:str :}
   text STR:LEN 1 = if
      text STR:DATA c@ {: byte:n :}
      byte 128 < if byte else 0 then exit
   then text ID-SLOT ID-SLOTS @ ;

\ Rejects the spelling past the SPELLINGS that take ids.
: SPELLING-REJECT ( str -- )
   {: text:str :}
   s" E-BAD-DECLARATION" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  text REJECTION:EMIT-STR
   s" ` is spelling " REJECTION:EMIT-STR  SPELLINGS 1+ REJECTION:EMIT-U
   s" , more than the " REJECTION:EMIT-STR  SPELLINGS REJECTION:EMIT-U
   s"  that take ids" REJECTION:EMIT-STR
   text REJECTION:AT  s" one spelling too many" REJECTION:EMIT-STR
   REJECTION:HELP
   s" double SPELLINGS in src/lib/sparql/lex.f" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The id of the spelling, numbered if it has none.
: ID-OF ( str -- n )
   {: text:str :}
   text TEXT-ID {: known:n :}
   known 0<> if known exit then
   IDS @ SPELLINGS = if text SPELLING-REJECT then
   IDS @ 128 + {: id:n :}
   text IDS @ ID-TEXTS !  1 IDS +!
   id text ID-SLOT ID-SLOTS ! id ;

s" <=" ID-OF constant K-<=
s" >=" ID-OF constant K->=
s" !=" ID-OF constant K-!=
s" &&" ID-OF constant K-&&
s" ||" ID-OF constant K-||
s" ^^" ID-OF constant K-^^

\ The token being lexed is of kind n, kept if the lexer then rejects it.
: KIND! ( ^syntax n -- )
   swap SYNTAX-NEXT TOKEN-KIND ! ;

\ The byte at offset n, -1 outside the source.
: SOURCE-BYTE ( ^syntax n -- n )
   {: state offset:n :}
   state SYNTAX-SOURCE @ str> {: text size:n :}
   offset 0 < if -1 exit then
   offset size >= if -1 exit then
   text offset + c@ ;

: SOURCE-PEEK ( ^syntax -- n )
   dup SYNTAX-POSITION @ SOURCE-BYTE ;

\ The byte at offset n, -1 outside the source; a read past the end of a
\ source that ends early throws the rejection kept with it.
: AT-BYTE ( ^syntax n -- n )
   {: state offset:n :}
   state offset SOURCE-BYTE dup -1 <> if exit then
   offset 0 >= state ENDS-EARLY? and if state THROW-PENDING then ;

: PEEK ( ^syntax -- n )
   dup SYNTAX-POSITION @ AT-BYTE ;

: STEP ( ^syntax -- )
   1 swap SYNTAX-POSITION +! ;

: BETWEEN? ( n n n -- bool )
   {: value:n low:n high:n :}
   value low >= value high <= and ;

: DIGIT? ( n -- bool ) 48 57 BETWEEN? ;
: LETTER? ( n -- bool )
   dup 65 90 BETWEEN? swap 97 122 BETWEEN? or ;

: WHITE? ( n -- bool )
   dup 32 = over 9 = or over 10 = or swap 13 = or ;

: HEX? ( n -- bool )
   dup DIGIT? over 65 70 BETWEEN? or
   swap 97 102 BETWEEN? or ;

\ Whether every % in the text starts a %XX escape.
: PERCENTS? ( str -- bool )
   str> {: at size:n :}
   size 0 ?do
      at i + c@ 37 = if
         i 2 + size >= if false unloop exit then
         at i + 1+ c@ HEX?  at i + 2 + c@ HEX?  and 0= if
            false unloop exit
         then
      then
   loop true ;

: HEX-VALUE ( n -- n )
   STR:HEX-DIGIT-VALUE ;

: PN-BASE? ( n -- bool )
   {: value:n :}
   value LETTER? if true exit then
   value $C0 $D6 BETWEEN? value $D8 $F6 BETWEEN? or
   value $F8 $2FF BETWEEN? or
   value $370 $37D BETWEEN? or
   value $37F $1FFF BETWEEN? or
   value $200C $200D BETWEEN? or
   value $2070 $218F BETWEEN? or
   value $2C00 $2FEF BETWEEN? or
   value $3001 $D7FF BETWEEN? or
   value $F900 $FDCF BETWEEN? or
   value $FDF0 $FFFD BETWEEN? or
   value $10000 $EFFFF BETWEEN? or ;

: PN-U? ( n -- bool ) dup 95 = swap PN-BASE? or ;

: VAR-CHAR? ( n -- bool )
   {: value:n :}
   value PN-U? value DIGIT? or value $B7 = or
   value $300 $36F BETWEEN? or
   value $203F $2040 BETWEEN? or ;

: PN-CHAR? ( n -- bool )
   dup 45 = swap VAR-CHAR? or ;

: PUNCT-BYTE? ( n -- bool )
   s" {}()[];,.=<>!+-*/|^?&" swap STR:INDEX-OF
   MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

1 constant C-WHITE
2 constant C-DIGIT
4 constant C-NAME
8 constant C-VAR
16 constant C-STRING
32 constant C-IRI
64 constant C-COMMENT
128 constant C-PUNCT

256 BUFFER: CLASS

\ A byte at or above $80 is content of a string, IRI or comment only: a name
\ or a variable reads its code point.
: BYTE-CLASS ( n -- n )
   {: byte:n :}
   C-STRING C-IRI or C-COMMENT or
   byte $80 >= if exit then
   byte 34 = byte 39 = or byte 92 = or byte 0= or byte 10 = or byte 13 = or
   if C-STRING xor then
   byte SPARQL-TERM:IRI-BYTE? 0= if C-IRI xor then
   byte 10 = byte 13 = or if C-COMMENT xor then
   byte WHITE? if C-WHITE or then
   byte DIGIT? if C-DIGIT or then
   byte PN-CHAR? byte 46 = or if C-NAME or then
   byte VAR-CHAR? if C-VAR or then
   byte PUNCT-BYTE? if C-PUNCT or then ;

: FILL-CLASS ( -- )
   256 0 ?do i BYTE-CLASS >U8 CLASS i + c! loop ;
FILL-CLASS

\ The first offset from offset n whose byte has none of the class bits, or
\ the source's end, and the byte there, -1 at the end.
: CLASS-END ( ^syntax n n -- n n )
   {: state at:n mask:n :}
   state SYNTAX-SOURCE @ str> {: text size:n :}
   at begin
      dup size < if
         text over + c@ dup CLASS + c@ mask and 0<>
      else -1 false then
   while drop 1+ repeat ;

\ CLASS-END; a run to the end of a source that ends early throws the
\ rejection kept with it.
: CLASS-RUN ( ^syntax n n -- n n )
   {: state at:n mask:n :}
   state at mask CLASS-END {: stop:n byte:n :}
   byte -1 = if state stop AT-BYTE drop then
   stop byte ;

\ Past the run of the class bits from the position; the byte it stops at,
\ -1 at the end.
: STEP-RUN ( ^syntax n -- n )
   {: state mask:n :}
   state state SYNTAX-POSITION @ mask CLASS-RUN
   swap state SYNTAX-POSITION ! ;

\ What a token may start with, expected where none does.
: ANY-TOKEN ( -- str )
   s" a keyword, name, variable, IRI, literal or punctuation" ;

\ Rejects at the decoded query's byte the address points to.
: REJECT-HERE ( ^syntax ^u8 str str -- )
   {: state at:^ x:str f:str :}
   at state SYNTAX-SOURCE @ str> drop - state SYNTAX-POSITION !
   state x f REJECT-BYTE ;

: SPAN-SCALAR ( ^syntax str n -- n n )
   {: state source:str at:n :}
   source at UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF ENDOF
      raw-byte OF
         2drop state source str> drop at +
            s" UTF-8 text" s" write the query in UTF-8" REJECT-HERE
      ENDOF
   ;MATCH ;

: SCALAR ( ^syntax -- n n )
   {: state :}
   state state SYNTAX-SOURCE @
   state SYNTAX-POSITION @ SPAN-SCALAR ;

\ The code point at the offset, -1 past the end.
: SCALAR-AT ( ^syntax n -- n )
   {: state at:n :}
   state at AT-BYTE -1 = if -1 exit then
   state state SYNTAX-SOURCE @ at SPAN-SCALAR drop ;

: HEX-DIGITS ( ^syntax n n -- n )
   {: state offset:n count:n :}
   0 count 0 ?do
      state PEEK HEX? 0= if
         state offset s\" a hex digit (\\u takes 4, \\U 8)"
            s\" write \\u with 4 hex digits, as in \\u00E9" REJECT-SPAN
      then
      16 * state PEEK HEX-VALUE + state STEP
   loop ;

: ESCAPE-DIGITS ( ^syntax -- n )
   {: state :}
   state PEEK 92 <> if 0 exit then
   state state SYNTAX-POSITION @ 1+ AT-BYTE
   case 117 of 4 endof 85 of 8 endof 0 swap endcase ;

\ Decodes the \u or \U escape of n hex digits at the position.
: ESCAPED-SCALAR ( ^syntax n -- n n )
   {: state digits:n :}
   state SYNTAX-POSITION @ {: offset:n :}
   2 state SYNTAX-POSITION +!
   state offset digits HEX-DIGITS {: point:n :}
   point $10FFFF > point $D800 $DFFF BETWEEN? or if
      state offset
         s" a Unicode scalar value: at most 10FFFF, not D800 to DFFF"
         s\" write the character itself or one \\U escape, as in \\U0001F600"
         REJECT-SPAN
   then point state SYNTAX-POSITION @ ;

\ Whether the position holds the \ of a \u or \U escape or a \ that ends
\ the source.
: ESCAPE-STOP? ( ^syntax -- bool )
   {: state :}
   state SOURCE-PEEK 92 <> if false exit then
   state state SYNTAX-POSITION @ 1+ SOURCE-BYTE
   dup 117 = over 85 = or swap -1 = or ;

\ Past each code point before the first escape or byte not in UTF-8,
\ rejecting nothing; whether one is at the position.
: TO-ESCAPE? ( ^syntax -- bool )
   {: state :}
   state SYNTAX-SOURCE @ str> {: text size:n :}
   begin
      state SYNTAX-POSITION @ begin
         dup size < if text over + c@ dup $80 < swap 92 <> and else false then
      while 1+ repeat
      dup state SYNTAX-POSITION !  size <
   while
      state SOURCE-PEEK 92 = if
         state ESCAPE-STOP? if true exit then state STEP
      else
         state SYNTAX-SOURCE @ state SYNTAX-POSITION @ UTF8:NEXT
         MATCH UTF8:scalar-step
            scalar OF nip state SYNTAX-POSITION ! ENDOF
            raw-byte OF 2drop true exit ENDOF
         ;MATCH
      then
   repeat false ;

\ Appends the character at the position to the copy, past it.
: DECODE-CHAR ( ^syntax ^VEC:vector<u8> ^VEC:vector<escape> -- )
   {: state out shifts :}
   state ESCAPE-DIGITS {: digits:n :}
   digits 0= if state SCALAR else state digits ESCAPED-SCALAR then
      {: point:n next:n :}
   point out UTF8:APPEND-SCALAR  next state SYNTAX-POSITION !
   digits 0= if exit then
   shifts VEC:PUSH {: pair :}
   out VEC:COUNT pair ESCAPE-DECODED !  next pair ESCAPE-ORIGINAL ! ;

\ Decodes from the position into a copy that ends where decoding does. An
\ emitted backslash is never rescanned; escape ends place a rejection.
: DECODE-ESCAPES ( ^syntax ^VEC:vector<u8> ^VEC:vector<escape> -- )
   {: state out shifts :}
   state SYNTAX-SOURCE @ str> {: text size:n :}
   out size VEC:RESERVE-N
   text state SYNTAX-POSITION @ >str out VEC:APPEND
   begin state SOURCE-PEEK -1 <> while
      state out shifts DECODE-CHAR
   repeat ;

CAST: >ARENA-CELL ( ^u8 -- ^^ARENA:arena )

\ An arena of its own for the text decoded and its list of escapes, released
\ with the owner: like the query as written, no limit of the owner's counts it.
: TEXT-ARENA ( ^ARENA:arena -- ^ARENA:arena )
   {: owner:^ :}
   \ The cell first: an arena no action holds yet would not be released.
   owner 1 cells [: >ARENA-CELL @ ARENA:RELEASE ;] ARENA:ALLOC-DISPOSE drop
   >ARENA-CELL {: held:^ :}
   ARENA:NEW dup held ! ;

\ Makes the source a decoded copy of itself and lists where each escape
\ ended. A rejection keeps the copy up to it.
: DECODED-SOURCE ( ^syntax -- )
   {: state :}
   state SYNTAX-ARENA @ TEXT-ARENA ARENA:ALLOCATOR {: alloc :}
   alloc 0 [type] u8 VEC:NEW {: out :}
   alloc 0 [type] escape VEC:NEW {: shifts :}
   state [: state out shifts DECODE-ESCAPES ;] KEEP-PENDING drop
   shifts state SYNTAX-ESCAPES !  out VEC:BYTES state SYNTAX-SOURCE ! ;

\ SPARQL 1.1 section 19.2 precedes the grammar, even in comments.
: CODEPOINT-ESCAPES ( ^syntax -- )
   {: state :}
   state TO-ESCAPE? if state DECODED-SOURCE then
   0 state SYNTAX-POSITION ! ;

: SKIP-COMMENT ( ^syntax -- )
   {: state :}
   state state SYNTAX-POSITION @ C-COMMENT CLASS-END
   drop state SYNTAX-POSITION ! ;

: SKIP-WHITE ( ^syntax -- )
   {: state :}
   begin
      state state SYNTAX-POSITION @ C-WHITE CLASS-END
      swap state SYNTAX-POSITION !
      35 =
   while state SKIP-COMMENT repeat ;

\ Only a word or punctuation spells an id: no other kind's text is a keyword
\ or the text of a punctuation token.
: TOKEN! ( ^syntax n n -- )
   {: state kind:n start:n :}
   state SYNTAX-NEXT {: token :}
   kind token TOKEN-KIND !
   false token TOKEN-REJECTED !
   state SYNTAX-SOURCE @ str> drop start +
   state SYNTAX-POSITION @ start - >str {: text:str :}
   text token TOKEN-TEXT !
   kind T-WORD = kind T-PUNCT = or if text TEXT-ID else 0 then
   token TOKEN-ID ! ;

\ Steps over two hex digits; the position follows a %.
: REQUIRE-HEX ( ^syntax -- )
   {: state :}
   state SYNTAX-POSITION @ 1- {: percent:n :}
   2 0 ?do
      state PEEK HEX? 0= if
         percent 1+ state SYNTAX-POSITION !
         state percent s" a hex digit after %"
            s" write % as %25 or follow it with two hex digits" REJECT-SPAN
      then state STEP
   loop ;

: LOCAL-ESCAPE? ( n -- bool )
   s" _~.-!$&'()*+,;=/?#@%" swap STR:INDEX-OF
   MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

: STRING-ESCAPE ( ^syntax -- )
   {: state :}
   state SYNTAX-POSITION @ {: slash:n :}
   state STEP
   state PEEK dup 34 = over 39 = or over 92 = or if
      drop state STEP exit
   then
   s" tbnrf" swap STR:INDEX-OF
   MATCH option
      none OF
         state slash
            s\" an escape: \\t \\b \\n \\r \\f \\\" \\' or \\\\"
            s\" write a backslash as \\\\" REJECT-SPAN
      ENDOF
      some OF drop state STEP ENDOF
   ;MATCH ;

: QUOTED? ( ^syntax n n -- bool )
   {: state quote:n width:n :}
   width 0 ?do
      state state SYNTAX-POSITION @ i + AT-BYTE
      quote <> if false unloop exit then
   loop true ;

\ Whether the quote byte is at or after offset n, outside an escape.
: CLOSED? ( ^syntax n n -- bool )
   {: state at:n quote:n :}
   at begin state over AT-BYTE dup -1 <> while
      dup quote = if 2drop true exit then
      92 = if 1+ then 1+
   repeat 2drop false ;

\ Whether byte n ends a line or a group a string may be in.
: STRING-STOP? ( n -- bool )
   dup -1 = over 10 = or over 13 = or
   over 125 = or over 41 = or swap 93 = or ;

\ Rejects a string no quote closes, at the first `}`, `)` or `]` from
\ offset n on its line, else at the line's end.
: UNCLOSED ( ^syntax n -- )
   {: state from:n :}
   from begin state over AT-BYTE STRING-STOP? 0= while 1+ repeat
   state SYNTAX-POSITION !
   state s" the string's closing quote"
      s" close the string with the quote that opens it" REJECT-BYTE ;

\ Where the line break at offset n ends, past its CRLF or LF.
: BREAK-END ( ^syntax n -- n )
   {: state at:n :}
   state at AT-BYTE 13 =  state at 1+ AT-BYTE 10 =  and
   if at 2 + else at 1+ then ;

\ Rejects the line break at the position, whole, in the one-quote string
\ opened at offset n by the quote byte; unclosed if no quote follows.
: LINE-BREAK ( ^syntax n n -- )
   {: state start:n quote:n :}
   state SYNTAX-POSITION @ {: at:n :}
   state at quote CLOSED? 0= if state start 1+ UNCLOSED then
   state at BREAK-END state SYNTAX-POSITION !
   state at s" the closing quote before the line ends"
      s\" write the line break as \\n" REJECT-SPAN ;

: SCAN-STRING ( ^syntax -- )
   {: state :}
   state T-STRING KIND!
   state SYNTAX-POSITION @ {: start:n :}
   state PEEK {: quote:n :}
   state quote 3 QUOTED? if 3 else 1 then {: width:n :}
   width state SYNTAX-POSITION +!
   begin
      state C-STRING STEP-RUN
      state quote width QUOTED? 0=
   while
      dup -1 = if state start width + UNCLOSED then
      width 1 = over dup 10 = swap 13 = or and if
         state start quote LINE-BREAK
      then
      dup 0= if
         state s" a string without U+0000" s" remove it" REJECT-BYTE
      then
      92 = if state STRING-ESCAPE
      else state STEP then
   repeat drop
   width state SYNTAX-POSITION +!
   state T-STRING start TOKEN! ;

\ Lexes the IRI from the position through the `>` at offset n.
: SCAN-IRI ( ^syntax n -- )
   {: state close:n :}
   state SYNTAX-POSITION @ {: start:n :}
   close 1+ state SYNTAX-POSITION !
   state SYNTAX-SOURCE @ str> drop start 1+ +
   close start - 1- >str PERCENTS? 0= if
      state start s" an IRI reference"
         s" write % as %25 or follow it with two hex digits" REJECT-SPAN
   then
   state T-IRI start TOKEN! ;

\ Past the digits at the position; the byte after them, -1 at the end.
: SCAN-DIGITS ( ^syntax -- n )
   C-DIGIT STEP-RUN ;

\ At the exponent of a number. An `e` without digits starts a name.
: EXPONENT? ( ^syntax n -- bool )
   {: state start:n :}
   state start AT-BYTE dup 101 = swap 69 = or 0= if false exit then
   start 1+ state over AT-BYTE dup 43 = swap 45 = or if 1+ then
   state swap AT-BYTE DIGIT? ;

: SCAN-EXPONENT ( ^syntax -- )
   {: state :}
   state STEP
   state PEEK DIGIT? 0= if state STEP then
   state SCAN-DIGITS drop ;

: SCAN-NUMBER ( ^syntax -- )
   {: state :}
   state SYNTAX-POSITION @ {: start:n :}
   state SCAN-DIGITS 46 = if
      state SYNTAX-POSITION @ 1+ {: next:n :}
      state next AT-BYTE DIGIT? state next EXPONENT? or
   else false then if
      state STEP state SCAN-DIGITS drop T-DECIMAL
   else T-INTEGER then
   state state SYNTAX-POSITION @ EXPONENT? if
      drop state SCAN-EXPONENT T-DOUBLE
   then
   state swap start TOKEN! ;

\ Past the non-ASCII variable character at the position, whose first byte
\ is n, if one is there.
: VAR-STEP? ( ^syntax n -- bool )
   {: state byte:n :}
   byte $80 < if false exit then
   state SCALAR {: scalar:n next:n :}
   scalar VAR-CHAR? if next state SYNTAX-POSITION ! true else false then ;

: SCAN-VARIABLE ( ^syntax -- )
   {: state :}
   state T-VAR KIND!
   state SYNTAX-POSITION @ {: start:n :}
   state STEP
   begin state state C-VAR STEP-RUN VAR-STEP? while repeat
   state T-VAR start TOKEN! ;

\ Past the local name's escape at the position, whose first byte n is \ or %.
: ESCAPE-STEP ( ^syntax n -- )
   {: state byte:n :}
   state STEP
   byte 92 = if
      state PEEK {: escaped:n :}
      escaped LOCAL-ESCAPE? 0= if
         state s" a character a local name escapes: _~.-!$&'()*+,;=/?#@%"
            s" remove the backslash" REJECT-BYTE
      then state STEP
      escaped 37 <> if exit then
   then state REQUIRE-HEX ;

: NAME-STEP? ( ^syntax -- bool )
   {: state :}
   state PEEK -1 = if false exit then
   state SCALAR {: scalar:n next:n :}
   scalar PN-CHAR? scalar 46 = or if
      next state SYNTAX-POSITION ! true
   else false then ;

\ Past a run of name bytes and the non-ASCII name character after it, if
\ one is there; whether it was.
: NAME-RUN? ( ^syntax -- bool )
   {: state :}
   state C-NAME STEP-RUN $80 < if false exit then
   state NAME-STEP? ;

\ Past a run of name bytes and the non-ASCII name character, colon or
\ escape after it, if one is there; whether it was.
: LOCAL-STEP? ( ^syntax -- bool )
   {: state :}
   state C-NAME STEP-RUN {: byte:n :}
   byte $80 >= if state NAME-STEP? exit then
   byte 58 = if state STEP true exit then
   byte 92 = byte 37 = or if state byte ESCAPE-STEP true exit then
   false ;

: TRIM-DOTS ( ^syntax n -- )
   {: state start:n :}
   begin state SYNTAX-POSITION @ start > if
      state state SYNTAX-POSITION @ 1- AT-BYTE 46 = if
         state state SYNTAX-POSITION @ 2 - AT-BYTE 92 <>
      else false then
   else false then while
      -1 state SYNTAX-POSITION +!
   repeat ;

\ No keyword has a dot or a minus.
: WORD-BREAK? ( n -- bool ) dup 46 = swap 45 = or ;

\ At a break that ends a word. Without it every word of a run of them would
\ read on to the run's end.
: WORD-EDGE? ( ^syntax -- bool )
   {: state :}
   state PEEK WORD-BREAK?
   state SYNTAX-POSITION @ state SYNTAX-WORD-END @ < and ;

\ Ends the word just read at its first break.
: END-WORD ( ^syntax str -- )
   str> {: state text size:n :}
   size 0 ?do
      text i + c@ WORD-BREAK? if
         state SYNTAX-POSITION @ state SYNTAX-WORD-END !
         i size - state SYNTAX-POSITION +!
         unloop exit
      then
   loop ;

\ Whether the character at offset n may start a variable or label.
: VAR-START? ( ^syntax n -- bool )
   {: state at:n :}
   state at AT-BYTE {: byte:n :}
   byte -1 = if false exit then
   byte $80 < if CLASS byte + c@ C-VAR and 0<> exit then
   state state SYNTAX-SOURCE @ at SPAN-SCALAR drop PN-BASE? ;

: SCAN-LABEL ( ^syntax -- )
   {: state :}
   state SYNTAX-POSITION @ {: start:n :}
   2 state SYNTAX-POSITION +!
   state state SYNTAX-POSITION @ VAR-START? 0= if
      state start s" a blank node label after _:"
         s" write a label after _:, as in _:b1" REJECT-SPAN
   then state T-BNODE KIND!
   begin state NAME-RUN? while repeat
   state start TRIM-DOTS
   state T-BNODE start TOKEN! ;

: LOCAL-START? ( ^syntax -- bool )
   {: state :}
   state state SYNTAX-POSITION @ VAR-START? if true exit then
   state PEEK {: first:n :}
   first 58 = first 92 = or first 37 = or ;

: SCAN-LOCAL ( ^syntax -- )
   {: state :}
   state SYNTAX-POSITION @ {: start:n :}
   state LOCAL-START? 0= if exit then
   begin state LOCAL-STEP? while repeat
   state start TRIM-DOTS ;

\ The name whose prefix, from offset n, the position's colon ends.
: SCAN-PREFIXED ( ^syntax n -- )
   {: state start:n :}
   state start AT-BYTE 95 = if
      start state SYNTAX-POSITION !
      state s" a name character" s" remove the character"
         REJECT-BYTE
   then
   state T-NAME KIND!
   state STEP state SCAN-LOCAL
   state T-NAME start TOKEN! ;

: SCAN-WORD ( ^syntax n -- )
   {: state start:n :}
   state SYNTAX-SOURCE @ str> drop start +
   state SYNTAX-POSITION @ start - >str {: text:str :}
   state text END-WORD
   state T-WORD start TOKEN! ;

: LABEL? ( ^syntax -- bool )
   {: state :}
   state PEEK 95 =
   state state SYNTAX-POSITION @ 1+ AT-BYTE 58 = and ;

\ Rejects the prefixed name from offset n whole: its prefix ends at the
\ position, in dots up to the colon at offset c.
: DOTTED-PREFIX ( ^syntax n n -- )
   {: state start:n colon:n :}
   state SYNTAX-POSITION @ {: trimmed:n :}
   colon state SYNTAX-POSITION !  state STEP state SCAN-LOCAL
   state SYNTAX-SOURCE @ str> drop {: text :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: fix :}
   s" replace it with " fix VEC:APPEND
   text start + trimmed start - >str fix VEC:APPEND
   text colon + state SYNTAX-POSITION @ colon - >str fix VEC:APPEND
   state start s" a prefix that does not end in ." fix VEC:BYTES
      REJECT-SPAN ;

\ Whether the text from offset n to the position is true or false, the
\ words that end a triple, so a dot may follow them.
: BOOLEAN-WORD? ( ^syntax n -- bool )
   {: state start:n :}
   state SYNTAX-SOURCE @ str> drop start +
   state SYNTAX-POSITION @ start - >str {: text:str :}
   text s" true" STR:=CI  text s" false" STR:=CI  or ;

\ A colon right after the text ends a prefix. A prefix cannot end in a dot,
\ so a colon right after trimmed dots ends a name rejected whole, unless
\ the text is true or false: `true.:p` is `true`, `.` and `:p`.
: SCAN-NAME ( ^syntax -- )
   {: state :}
   state LABEL? if state SCAN-LABEL exit then
   state SYNTAX-POSITION @ {: start:n :}
   begin
      state SYNTAX-POSITION @ state SYNTAX-WORD-END @ < if
         state WORD-EDGE? if false else state NAME-STEP? then
      else state NAME-RUN? then
   while repeat
   state PEEK {: byte:n :}
   byte 92 = byte 37 = or if
      state s" a name character; escapes go only after the colon"
         s" remove the escape" REJECT-BYTE
   then
   state SYNTAX-POSITION @ {: stop:n :}
   state start TRIM-DOTS
   state PEEK 58 = if state start SCAN-PREFIXED exit then
   byte 58 = if
      state start BOOLEAN-WORD? 0= if state start stop DOTTED-PREFIX then
   then
   state start SCAN-WORD ;

\ Rejects the language tag from offset n through the letters, digits and
\ - after the position.
: REJECT-TAG ( ^syntax n str str -- )
   {: state start:n x:str f:str :}
   begin state PEEK dup LETTER? over DIGIT? or swap 45 = or while
      state STEP
   repeat state start x f REJECT-SPAN ;

: SCAN-LANGUAGE ( ^syntax -- )
   {: state :}
   state SYNTAX-POSITION @ {: start:n :}
   state STEP
   state PEEK LETTER? 0= if
      state start s" a letter after @"
         s" write a language tag after @, as in @en" REJECT-TAG
   then
   begin state PEEK LETTER? while state STEP repeat
   begin state PEEK 45 = while
      state STEP
      state PEEK dup LETTER? swap DIGIT? or 0= if
         state start s" a letter or digit after - in a language tag"
            s" follow the - with letters or digits, as in @en-GB" REJECT-TAG
      then
      begin state PEEK dup LETTER? swap DIGIT? or while
         state STEP
      repeat
   repeat state T-LANG start TOKEN! ;

: TWO-PUNCT? ( n n -- bool )
   {: first:n second:n :}
   second 61 = if
      first 60 = first 62 = or first 33 = or exit
   then
   first second = if
      first 38 = first 124 = or first 94 = or exit
   then false ;

: SCAN-PUNCT ( ^syntax -- )
   {: state :}
   state SYNTAX-POSITION @ {: start:n :}
   state PEEK {: first:n :} state STEP
   first state PEEK TWO-PUNCT? if state STEP then
   state T-PUNCT start TOKEN! ;

\ Whether code point n ends a malformed variable: a blank, or a character
\ that starts a comment, string, IRI, variable, name, tag or punctuation.
: ENDS-VARIABLE? ( n -- bool )
   dup WHITE? swap
   s\" {}()[];,.=<>!+-*/|^?&$@:\"'#" swap STR:INDEX-OF
   MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH or ;

\ Whether the position holds a code point of a malformed variable.
: IN-VARIABLE? ( ^syntax -- bool )
   dup PEEK -1 = if drop false exit then
   SCALAR drop ENDS-VARIABLE? 0= ;

\ Rejects the variable at the position, its ? or $ the code point n, through
\ the code points up to one that ends it.
: BAD-VARIABLE ( ^syntax n -- )
   {: state sigil:n :}
   state SYNTAX-POSITION @ {: start:n :}
   state STEP
   begin state IN-VARIABLE? while
      state SCALAR nip state SYNTAX-POSITION !
   repeat
   sigil 63 = if
      state start s" a variable name after ?"
         s" write a name after ?, as in ?x" REJECT-SPAN
   then
   state start s" a variable name after $"
      s" write a name after $, as in $x" REJECT-SPAN ;

: LEX-ONE ( ^syntax -- )
   {: state :}
   state PEEK {: char:n :}
   char dup 34 = swap 39 = or if state SCAN-STRING exit then
   char 60 = if
      state state SYNTAX-POSITION @ 1+ C-IRI CLASS-RUN
      62 = if state swap SCAN-IRI exit then drop
   then
   char dup 63 = swap 36 = or if
      state SYNTAX-POSITION @ 1+ {: at:n :}
      state at VAR-START? if state SCAN-VARIABLE exit then
      state at SCALAR-AT {: next:n :}
      next -1 <> next ENDS-VARIABLE? 0= and if
         state char BAD-VARIABLE
      then
   then
   char DIGIT? if state SCAN-NUMBER exit then
   char 46 = if
      state state SYNTAX-POSITION @ 1+ AT-BYTE DIGIT?
      if state SCAN-NUMBER exit then
   then
   char 64 = if state SCAN-LANGUAGE exit then
   state state SYNTAX-POSITION @ VAR-START? char 58 = or if
      state SCAN-NAME exit
   then
   CLASS char + c@ C-PUNCT and 0= if
      state ANY-TOKEN s" remove the character" REJECT-BYTE
   then
   state SCAN-PUNCT ;

\ Keeps decoded offset n as the start of the token lexed to an early end:
\ the first token whose rejection, str, is the one that end keeps.
: CUT-TOKEN! ( ^syntax n str -- )
   {: state start:n caught:str :}
   state SYNTAX-CUT-TOKEN @ 0 >= if exit then
   caught state SYNTAX-PENDING @ STR:= 0= if exit then
   start state SYNTAX-CUT-TOKEN ! ;

\ Lexes the next token and the white space after it: kind 0 at a whole
\ source's end; rejected, the lexer is at the end and the id is -1 if cut.
: LEX-NEXT ( ^syntax -- )
   {: state :}
   state SYNTAX-POSITION @ {: start:n :}
   state SOURCE-PEEK -1 = if
      state ENDS-EARLY? 0= if state 0 start TOKEN! exit then
   then
   state T-REJECTED KIND!
   [: state LEX-ONE ;] catch {: code:n :}
   code 0= if state SKIP-WHITE exit then
   code E-QUERY <> if code throw then
   state start code REASON:TEXT$ CUT-TOKEN!
   state SYNTAX-NEXT {: next :}
   state next TOKEN-KIND @ start TOKEN!
   true next TOKEN-REJECTED !
   start state SYNTAX-CUT-TOKEN @ = if -1 else next TOKEN-TEXT @ TEXT-ID then
   next TOKEN-ID !
   state SYNTAX-SOURCE @ str> nip state SYNTAX-POSITION ! ;

\ Lexes on from decoded offset n, a token's start or the query's.
: LEX-FROM ( ^syntax n -- )
   {: state at:n :}
   at state SYNTAX-POSITION !
   0 state SYNTAX-WORD-END ! ;

\ The token's decoded offset.
: TOKEN-OFFSET ( ^syntax ^token -- n )
   {: state token :}
   token TOKEN-TEXT @ str> drop
   state SYNTAX-SOURCE @ str> drop - ;

: TOKEN-COPY ( ^token ^token -- )
   {: from to :}
   from TOKEN-KIND @ to TOKEN-KIND !
   from TOKEN-TEXT @ to TOKEN-TEXT !
   from TOKEN-REJECTED @ to TOKEN-REJECTED !
   from TOKEN-ID @ to TOKEN-ID ! ;

\ Throws the current token's rejection, if it has one, by lexing it again.
: THROW-REJECTED ( ^syntax -- )
   {: state :}
   state SYNTAX-CURRENT TOKEN-REJECTED @ 0= if exit then
   state state SYNTAX-CURSOR @ LEX-FROM state LEX-ONE ;

: NEXT-TOKEN ( ^syntax -- )
   {: state :}
   state THROW-REJECTED
   state SYNTAX-CURRENT state SYNTAX-PREVIOUS TOKEN-COPY
   state SYNTAX-NEXT state SYNTAX-CURRENT TOKEN-COPY
   state state SYNTAX-CURRENT TOKEN-OFFSET state SYNTAX-CURSOR !
   state LEX-NEXT ;

\ The decoded offset of the token before the current one.
: PREVIOUS-AT ( ^syntax -- n )
   dup SYNTAX-PREVIOUS TOKEN-OFFSET ;

\ A scan lexes into the parser's next token and moves the lexer, so it
\ runs under SCANNING.

\ Lexes the token at decoded offset n as the next token, the lexer then
\ at the offset of the token after it.
: LEX-AT ( ^syntax n -- ^token )
   {: state at:n :}
   state at LEX-FROM state LEX-NEXT state SYNTAX-NEXT ;

\ Whether a scan stops at the token: the end, or a rejected one, past
\ which a source that ends early lexes only rejected tokens.
: SCAN-END? ( ^token -- bool )
   dup TOKEN-KIND @ 0= swap TOKEN-REJECTED @ or ;

\ The decoded offset of the token after the one at offset n.
: PAST-TOKEN ( ^syntax n -- n )
   {: state at:n :}
   state at LEX-AT drop state SYNTAX-POSITION @ ;

\ The decoded offset of the query's first token.
: FIRST-AT ( ^syntax -- n )
   {: state :}
   state 0 LEX-FROM state SKIP-WHITE state SYNTAX-POSITION @ ;

\ Runs the scan, then puts the lexer's position and word end and the
\ parser's next token back.
: SCANNING ( R ^syntax [ R -- S ] -- S )
   {: state scan :}
   state SYNTAX-POSITION @ {: at:n :}
   state SYNTAX-WORD-END @ {: end:n :}
   state SYNTAX-NEXT {: next :}
   next TOKEN-KIND @ {: kind:n :}
   next TOKEN-TEXT @ {: text:str :}
   next TOKEN-REJECTED @ {: rejected:bool :}
   next TOKEN-ID @ {: id:n :}
   scan execute
   at state SYNTAX-POSITION !  end state SYNTAX-WORD-END !
   kind next TOKEN-KIND !  text next TOKEN-TEXT !
   rejected next TOKEN-REJECTED !  id next TOKEN-ID ! ;

: LEX ( ^syntax -- )
   {: state :}
   state CODEPOINT-ESCAPES
   state 0 LEX-FROM state SKIP-WHITE
   state LEX-NEXT state NEXT-TOKEN ;

\ At decoded offset n, the start of the token lexed to an early end, throws
\ that token's own rejection.
: THROW-CUT ( ^syntax n -- )
   {: state at:n :}
   at state SYNTAX-CUT-TOKEN @ = if state at LEX-FROM state LEX-ONE then ;

\ Rejects at the token at decoded offset n, found its text; at the query's
\ length, at its end.
: REJECT-TOKEN ( ^syntax n str str -- )
   {: state at:n x:str f:str :}
   state at LEX-FROM state LEX-NEXT
   state at THROW-CUT
   state at x state SYNTAX-NEXT TOKEN-TEXT @ f REJECTED ;

\ Rejects at the parser's current token.
: REJECT ( ^syntax str str -- )
   {: state x:str f:str :}
   state state SYNTAX-CURSOR @ x f REJECT-TOKEN ;

: NEST ( ^syntax -- )
   dup SYNTAX-NESTING @ 256 >= if
      s" at most 256 nested groups or expressions"
         s" nest fewer groups or expressions" REJECT
   then
   1 swap SYNTAX-NESTING +! ;

: UNNEST ( ^syntax -- ) -1 swap SYNTAX-NESTING +! ;

\ Rejects at the token node n was read at; a shared term's node holds
\ its first occurrence's token.
: REJECT-NODE ( ^syntax n str str -- )
   {: state index:n x:str f:str :}
   state state index NODE-TOKEN@ x f REJECT-TOKEN ;

;package
