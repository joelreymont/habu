\ lex.f - the expression's tokens, read whole before the parse, and the
\ syntax error's text. A file of package JMESPATH (src/lib/jmespath.f).
\
\ A raw string keeps each backslash but the one before a quote; a literal
\ drops the backslash before each backtick, as jmespath.py reads them. A
\ number is an optional - and decimal digits, and a cell holds it.

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/memory.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/utf8-scalar.f
require src/lib/json/read.f
require src/lib/json/value.f
require src/lib/json/write.f
require src/lib/jmespath/node.f

package JMESPATH
private

\ name is an unquoted identifier, quoted a quoted one, literal a JSON value
\ in backticks, raw a raw string; compare is ==, !=, <, <=, > or >=.
ENUM lexeme DERIVE eq
   eof name quoted number literal raw dot star flatten filter lbracket
   rbracket lbrace rbrace lparen rparen comma colon at-sign pipe pipes
   amps bang amp compare
;ENUM

\ offset and len: the token's bytes in the text. name: a name's bytes, decoded
\ for a quoted one, in the compile's arena. value: a literal's or a raw
\ string's value, its text in the compile's arena.
STRUCTURE token DERIVE addr
   FIELD lexeme lexeme
   FIELD offset n
   FIELD len n
   FIELD number n
   FIELD relation relation
   FIELD name str
   FIELD value JSON:value
;STRUCTURE

\ The text, the compile's arena, the scratch arena and the tokens, which
\ end with eof; the vectors are the scratch arena's.
STRUCTURE source DERIVE addr
   FIELD text str
   FIELD arena ^ARENA:arena
   FIELD scratch ^ARENA:arena
   FIELD tokens ^VEC:vector<token>
   FIELD writer JSON:writer
;STRUCTURE

ARENA SOURCES source

: SOURCE$ ( ^source -- str ) SOURCE-TEXT @ ;
: SOURCE-END ( ^source -- n ) SOURCE$ STR:LEN ;

\ The byte at i, -1 past the end.
: BYTE-AT ( ^source n -- n ) {: s:^ i:n :}
   i s SOURCE-END < if s SOURCE$ STR:DATA i + c@ exit then
   -1 ;

: PIECE ( ^source n n -- str ) {: s:^ i:n e:n :}
   s SOURCE$ STR:DATA i + e i - >str ;

: NEW-BYTES ( ^source -- ^VEC:vector<u8> )
   SOURCE-SCRATCH @ ARENA:ALLOCATOR VEC:NEW-BYTES ;

\ ---- the syntax error -----------------------------------------------------

\ A byte a found text never shows as itself.
: RAW? ( n -- bool ) {: b:n :} b $20 < b $7F >= or ;

: PUT-FOUND ( ^source n n -- ) {: s:^ at:n u:n :}
   u 0= if s" the end of the expression" REASON:APPEND exit then
   s at BYTE-AT {: b:n :}
   u 1 = b RAW? and if b REASON:BYTE exit then
   s at at u + PIECE REASON:SHOWN REASON:QUOTE ;

\ Throws the code with the text `at N: expected e, found Y`, Y the u bytes
\ at byte offset N, the expression's end when u is 0.
: FAIL ( ^source n n str n -- ) {: s:^ at:n u:n e:str code:n :}
   REASON:OPEN
   s" at " REASON:APPEND  at FMT:INT$ REASON:APPEND  s" : " REASON:APPEND
   REASON:EXPECTED e REASON:APPEND
   REASON:FOUND s at u PUT-FOUND
   code REASON:STOP ;

: REJECT ( ^source n n str -- ) E-SYNTAX FAIL ;

\ Rejects at the character at i.
: CHAR-REJECT ( ^source n str -- ) {: s:^ i:n e:str :}
   i s SOURCE-END < if s SOURCE$ i UTF8:SUBPART-END i - else 0 then {: u:n :}
   s i u e REJECT ;

: TOKEN-REJECT ( ^source ^token str -- ) {: s:^ k:^ e:str :}
   s k TOKEN-OFFSET @ k TOKEN-LEN @ e REJECT ;

\ ---- characters -----------------------------------------------------------

: WS? ( n -- bool ) {: b:n :}
   b $20 = b $09 = or b $0A = or b $0D = or ;

: LETTER? ( n -- bool ) {: b:n :}
   b [char] a >= b [char] z <= and  b [char] A >= b [char] Z <= and  or ;

: NAME-START? ( n -- bool ) dup LETTER? swap [char] _ = or ;
: NAME-CHAR? ( n -- bool ) dup NAME-START? swap STR:DIGIT? or ;

\ ---- tokens ---------------------------------------------------------------

: PUSH-TOKEN ( ^source lexeme n n -- ^token ) {: s:^ t at:n len:n :}
   s SOURCE-TOKENS @ VEC:PUSH {: k:^ :}
   t k TOKEN-LEXEME !  at k TOKEN-OFFSET !  len k TOKEN-LEN !
   k ;

: PUNCT ( ^source n lexeme n -- n ) {: s:^ i:n t len:n :}
   s t i len PUSH-TOKEN drop  i len + ;

: COMPARE-TOKEN ( ^source n relation n -- n ) {: s:^ i:n r len:n :}
   s LEXEME-COMPARE i len PUSH-TOKEN TOKEN-RELATION r swap !
   i len + ;

: SKIP-WS ( ^source n -- n ) {: s:^ i:n :}
   i begin s over BYTE-AT WS? while 1+ repeat ;

: LEX-NAME ( ^source n -- n ) {: s:^ i:n :}
   i 1+ begin s over BYTE-AT NAME-CHAR? while 1+ repeat {: e:n :}
   s LEXEME-NAME i e i - PUSH-TOKEN {: k:^ :}
   s i e PIECE s SOURCE-ARENA @ ARENA:COPY k TOKEN-NAME !
   e ;

\ m * 10 stays a cell for m >= -TEN-CUT; TEN-LAST is the largest digit
\ after m = -TEN-CUT.
MEM-MAX-N 10 / constant TEN-CUT
MEM-MAX-N 10 mod 1+ constant TEN-LAST
MEM-MAX-N negate 1- constant LEAST-N

\ m * 10 - d, none when no cell holds it; m is at most 0.
: DIGIT-ON ( n n -- option<n> ) {: m:n d:n :}
   m TEN-CUT negate < if OPTION:NONE exit then
   m TEN-CUT negate = d TEN-LAST > and if OPTION:NONE exit then
   m 10 * d - OPTION:SOME ;

\ The digits from i, negated so the least cell reads too, and their end.
: NEGATED ( ^source n -- option<n> n ) {: s:^ i:n :}
   0 OPTION:SOME i begin s over BYTE-AT STR:DIGIT? while
      {: m j:n :}
      m MATCH option
         none OF OPTION:NONE ENDOF
         some OF s j BYTE-AT STR:DIGIT-VALUE DIGIT-ON ENDOF
      ;MATCH
      j 1+
   repeat ;

: CELL-REJECT ( ^source n n -- ) {: s:^ i:n e:n :}
   s i e i - s" a number a cell holds" REJECT ;

: LEX-NUMBER ( ^source n -- n ) {: s:^ i:n :}
   s i BYTE-AT [char] - = {: minus:bool :}
   minus if i 1+ else i then {: d:n :}
   s d BYTE-AT STR:DIGIT? 0= if s d s" a digit" CHAR-REJECT then
   s d NEGATED {: m e:n :}
   m MATCH option
      none OF s i e CELL-REJECT ENDOF
      some OF ENDOF
   ;MATCH {: v:n :}
   minus 0= v LEAST-N = and if s i e CELL-REJECT then
   s LEXEME-NUMBER i e i - PUSH-TOKEN {: k:^ :}
   minus if v else v negate then k TOKEN-NUMBER !
   e ;

\ The index of the closing byte q after i, past each byte a backslash
\ escapes; the end rejects.
: CLOSER ( ^source n n str -- n ) {: s:^ i:n q:n e:str :}
   i 1+ begin s over BYTE-AT q <> while
      s over BYTE-AT {: b:n :}
      b -1 = if s over s SOURCE-END min e CHAR-REJECT then
      b [char] \ = if 2 + else 1+ then
   repeat ;

: JSON-CODE? ( n -- bool ) {: code:n :}
   code E-JSON-READ-LAST >= code E-JSON-READ-FIRST <= and
   code JSON:E-MEMBER = or ;

\ The text copied into the compile's arena and read as the token's JSON
\ value; a text that is no JSON value is rejected, e the expected text.
: READ-VALUE ( ^source ^token str str -- ) {: s:^ k:^ t:str e:str :}
   t s SOURCE-ARENA @ ARENA:COPY {: kept:str :}
   [: kept JSON:PARSE k TOKEN-VALUE ! ;] catch {: code:n :}
   code 0= if exit then
   code JSON-CODE? if s k e TOKEN-REJECT then
   code throw ;

: LEX-QUOTED ( ^source n -- n ) {: s:^ i:n :}
   s i [char] " s\" a closing \"" CLOSER 1+ {: e:n :}
   s LEXEME-QUOTED i e i - PUSH-TOKEN {: k:^ :}
   s k s i e PIECE s" a JSON string" READ-VALUE
   k TOKEN-VALUE @ [: s SOURCE-ARENA @ ARENA:COPY k TOKEN-NAME ! ;]
   JSON:WITH-STRING
   e ;

\ The bytes from i to e with the backslash dropped before each byte q.
: UNESCAPED ( ^source n n n -- ^VEC:vector<u8> ) {: s:^ i:n e:n q:n :}
   s NEW-BYTES {: v:^ :}
   i begin dup e < while
      {: j:n :}
      s j BYTE-AT [char] \ =  s j 1+ BYTE-AT q =  and  j 1+ e <  and
      if j 1+ else j then
      {: c:n :}
      s c c 1+ PIECE v VEC:APPEND
      c 1+
   repeat drop
   v ;

: LEX-LITERAL ( ^source n -- n ) {: s:^ i:n :}
   s i [char] ` s" a closing `" CLOSER 1+ {: e:n :}
   s LEXEME-LITERAL i e i - PUSH-TOKEN {: k:^ :}
   s i 1+ e 1- [char] ` UNESCAPED {: v:^ :}
   s k v VEC:BYTES s" a JSON value in backticks" READ-VALUE
   e ;

\ The text as a JSON string in the compile's arena.
: ENCODED ( ^source str -- JSON:value ) {: s:^ t:str :}
   s NEW-BYTES {: out:^ :}
   s SOURCE-WRITER out JSON:OPEN t JSON:WRITE-STRING JSON:CLOSE
   out VEC:BYTES s SOURCE-ARENA @ ARENA:COPY JSON:PARSE ;

: LEX-RAW ( ^source n -- n ) {: s:^ i:n :}
   s i [char] ' s" a closing '" CLOSER 1+ {: e:n :}
   s LEXEME-RAW i e i - PUSH-TOKEN {: k:^ :}
   s i 1+ e 1- [char] ' UNESCAPED VEC:BYTES {: t:str :}
   t UTF8:VALID? 0= if s k s" a raw string of UTF-8 text" TOKEN-REJECT then
   s t ENCODED k TOKEN-VALUE !
   e ;

\ The token at i that is one byte b, or b and then the byte two.
: PAIRED ( ^source n n lexeme lexeme -- n ) {: s:^ i:n two:n one with :}
   s i 1+ BYTE-AT two = if s i with 2 PUNCT exit then
   s i one 1 PUNCT ;

: LEX-BRACKET ( ^source n -- n ) {: s:^ i:n :}
   s i 1+ BYTE-AT {: b:n :}
   b [char] ] = if s i LEXEME-FLATTEN 2 PUNCT exit then
   b [char] ? = if s i LEXEME-FILTER 2 PUNCT exit then
   s i LEXEME-LBRACKET 1 PUNCT ;

\ <, <=, > or >=: the relation of one byte, or with = after it.
: LEX-ORDER ( ^source n relation relation -- n ) {: s:^ i:n one with :}
   s i 1+ BYTE-AT [char] = = if s i with 2 COMPARE-TOKEN exit then
   s i one 1 COMPARE-TOKEN ;

: LEX-BANG ( ^source n -- n ) {: s:^ i:n :}
   s i 1+ BYTE-AT [char] = = if
      s i RELATION-UNEQUAL 2 COMPARE-TOKEN exit
   then
   s i LEXEME-BANG 1 PUNCT ;

: LEX-EQUAL ( ^source n -- n ) {: s:^ i:n :}
   s i 1+ BYTE-AT [char] = <> if s i 1+ s" = after =" CHAR-REJECT then
   s i RELATION-EQUAL 2 COMPARE-TOKEN ;

\ The one-byte token b is, eof when it starts none.
: SINGLE ( n -- lexeme ) {: b:n :}
   b [char] . = if LEXEME-DOT exit then
   b [char] * = if LEXEME-STAR exit then
   b [char] ] = if LEXEME-RBRACKET exit then
   b [char] { = if LEXEME-LBRACE exit then
   b [char] } = if LEXEME-RBRACE exit then
   b [char] ( = if LEXEME-LPAREN exit then
   b [char] ) = if LEXEME-RPAREN exit then
   b [char] , = if LEXEME-COMMA exit then
   b [char] : = if LEXEME-COLON exit then
   b [char] @ = if LEXEME-AT-SIGN exit then
   LEXEME-EOF ;

: LEX-OTHER ( ^source n n -- n ) {: s:^ i:n b:n :}
   b [char] | = if s i [char] | LEXEME-PIPE LEXEME-PIPES PAIRED exit then
   b [char] & = if s i [char] & LEXEME-AMP LEXEME-AMPS PAIRED exit then
   b [char] ! = if s i LEX-BANG exit then
   b [char] = = if s i LEX-EQUAL exit then
   b [char] < = if s i RELATION-LESS RELATION-LESS-EQUAL LEX-ORDER exit then
   b [char] > = if
      s i RELATION-GREATER RELATION-GREATER-EQUAL LEX-ORDER exit
   then
   b SINGLE {: t :}
   t LEXEME-EOF LEXEME-EQ if s i s" a token" CHAR-REJECT then
   s i t 1 PUNCT ;

\ Reads the token at i, answering the index after it.
: LEX-ONE ( ^source n -- n ) {: s:^ i:n :}
   s i BYTE-AT {: b:n :}
   b NAME-START? if s i LEX-NAME exit then
   b STR:DIGIT? b [char] - = or if s i LEX-NUMBER exit then
   b [char] " = if s i LEX-QUOTED exit then
   b [char] ' = if s i LEX-RAW exit then
   b [char] ` = if s i LEX-LITERAL exit then
   b [char] [ = if s i LEX-BRACKET exit then
   s i b LEX-OTHER ;

\ The text's tokens, ending with eof at the text's end.
: LEX ( str ^ARENA:arena ^ARENA:arena -- ^source ) {: t:str a:^ sc:^ :}
   sc SOURCES-NEW {: s:^ :}
   t s SOURCE-TEXT !  a s SOURCE-ARENA !  sc s SOURCE-SCRATCH !
   sc ARENA:ALLOCATOR 0 [type] token VEC:NEW s SOURCE-TOKENS !
   0 begin s swap SKIP-WS dup s SOURCE-END < while s swap LEX-ONE repeat
   s LEXEME-EOF rot 0 PUSH-TOKEN drop
   s ;

;package
