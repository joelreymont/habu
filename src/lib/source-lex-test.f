\ source-lex-test.f - focused tests for src/lib/source-lex.f, package LINT-LEX.
\ Run: bin/hb --load src/lib/source-lex-test.f

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/source-lex.f
require src/lib/fmt.f                        \ FMT:.INT - one-line number text
require src/lib/property.f

package LINT-LEX-TEST
private

variable TEST-N
: ASSERT  ( bool -- )
   IF
      TEST-N @ 1+ TEST-N !
      exit
   THEN
   s" source-lex-test failed at assertion " type TEST-N @ FMT:.INT cr
   s" source-lex-test failed" EXIT-STATUS:FAILURE die ;
: ASSERT=  ( n n -- )  = ASSERT ;
: ASSERT$  ( str str -- )  STR:= ASSERT ;

$22 constant DQUOTE
\ The fixtures are vectors RUN makes and frees.
TYPED-VARIABLE LEX-B ^VEC:vector<u8>
TYPED-VARIABLE BAD-B ^VEC:vector<u8>
TYPED-VARIABLE SRC-B ^VEC:vector<u8>
\ The drawn source and the tokens it holds, LEX-CELLS cells each.
TYPED-VARIABLE GEN-B ^VEC:vector<u8>
TYPED-VARIABLE WANT-V ^VEC:vector<n>
9000 constant BIG-LEX-TOKENS
TYPED-VARIABLE BIG-LEX-A ^u8
variable BIG-LEX-U

: BIG-LEX-A@ ( -- ^u8 )
   BIG-LEX-A @ ;

: BIG-LEX-A! ( ^u8 -- )
   BIG-LEX-A ! ;

: BIG-LEX$ ( -- str ) BIG-LEX-A@ BIG-LEX-U @ >str ;

: BIG-LEX-PUT ( n -- ) {: k :}
   120 BIG-LEX-A@ k 2 * + c!
   32 BIG-LEX-A@ k 2 * 1+ + c! ;

: FIX-NEW  ( -- ^VEC:vector<u8> )  HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: FIX-RESET  ( ^VEC:vector<u8> -- )  0 VEC:RESIZE ;
: FIX-C+  ( n ^VEC:vector<u8> -- )
   {: c:n v:^ :}
   c >U8 v VEC:PUSH c! ;
: FIX$  ( ^VEC:vector<u8> -- str )  VEC:BYTES ;

: LEX+  ( str -- )  LEX-B @ VEC:APPEND ;
: LEX-C+  ( n -- )  LEX-B @ FIX-C+ ;

: INIT-LEX-FIX  ( -- )
   LEX-B @ FIX-RESET
   s" : SQ ( n -- n ) s" LEX+  DQUOTE LEX-C+
   s"  hi : ; ( x )" LEX+  DQUOTE LEX-C+
   s"  dup " LEX+  92 LEX-C+
   s"  skip die" LEX+  10 LEX-C+  99 LEX-C+  DQUOTE LEX-C+
   s"  z" LEX+  DQUOTE LEX-C+
   s"  ;" LEX+  10 LEX-C+ ;
: LEX-FIX$  ( -- str )  LEX-B @ FIX$ ;

\ `: BAD s" nope` - the literal opened at byte 6 never closes. It lives in its
\ own buffer so the good fixture above is never clobbered and any test that
\ needs a malformed scan can establish one for itself.
: UNTERM-FIX$  ( -- str )
   BAD-B @ FIX-RESET
   s" : BAD s" BAD-B @ VEC:APPEND
   DQUOTE BAD-B @ FIX-C+
   s"  nope" BAD-B @ VEC:APPEND
   BAD-B @ FIX$ ;

\ Fixture source is built byte-wise: a primitive can be NAMED `s"`, `s\"` or
\ `."`, and writing those names as literals here would end this file's own
\ strings.
$28 constant LPAREN-C

: SRC-RESET  ( -- )  SRC-B @ FIX-RESET ;
: SRC+  ( str -- )  SRC-B @ VEC:APPEND ;
: SRC-C+  ( n -- )  SRC-B @ FIX-C+ ;
: SRC-Q  ( -- )  DQUOTE SRC-C+ ;
: SRC-BS  ( -- )  92 SRC-C+ ;
: SRC-NL  ( -- )  10 SRC-C+ ;
: SRC$  ( -- str )  SRC-B @ FIX$ ;

\ Scan the built source. A fixture that is exactly one entry and nothing else is
\ the whole span of the REGISTRY token it expects.
: LEX-SRC  ( -- )  SRC$ LINT-LEX:SOURCE ;

variable REGN
variable REG-I
: REG-COUNT  ( -- n )
   0 REGN !  0 REG-I !
   begin REG-I @ LINT-LEX:COUNT < while
      REG-I @ LINT-LEX:KIND@ LINT-LEX:REGISTRY = IF REGN @ 1+ REGN ! THEN
      REG-I @ 1+ REG-I !
   repeat
   REGN @ ;

\ An exact length plus the opener and closer spelling pins the whole span: an
\ entry that closed early or late cannot have the right byte count.
: ASSERT-ENTRY-SPAN  ( n n n -- ) {: k:n line:n len:n :}
   k LINT-LEX:KIND@ LINT-LEX:REGISTRY ASSERT=
   k LINT-LEX:LINE@ line ASSERT=
   k LINT-LEX:COL@ 1 ASSERT=
   k LINT-LEX:TOKEN STR:LEN len ASSERT= ;

: ASSERT-BARE-ENTRY  ( n n n -- ) {: k:n line:n len:n :}
   k line len ASSERT-ENTRY-SPAN
   k LINT-LEX:TOKEN s" EPRIM:" STR:STARTS-WITH? ASSERT
   k LINT-LEX:TOKEN s" EPRIM;" STR:ENDS-WITH? ASSERT ;

: ASSERT-PKG-ENTRY  ( n n n -- ) {: k:n line:n len:n :}
   k line len ASSERT-ENTRY-SPAN
   k LINT-LEX:TOKEN s" EPPRIM:" STR:STARTS-WITH? ASSERT
   k LINT-LEX:TOKEN s" ECLOSE-PRIVATE" STR:ENDS-WITH? ASSERT ;

: ASSERT-BAD-AT  ( n n n -- ) {: byte:n line:n col:n :}
   LINT-LEX:ERROR? ASSERT
   LINT-LEX:ERROR-KIND@ LINT-LEX:MALFORMED-REGISTRY ASSERT=
   LINT-LEX:ERROR-BYTE@ byte ASSERT=
   LINT-LEX:ERROR-LINE@ line ASSERT=
   LINT-LEX:ERROR-COL@ col ASSERT= ;

: ASSERT-ONE-ENTRY  ( -- )
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 1 ASSERT=
   0 LINT-LEX:KIND@ LINT-LEX:REGISTRY ASSERT=
   0 LINT-LEX:TOKEN SRC$ ASSERT$ ;

: INIT-BIG-LEX  ( -- )
   BIG-LEX-TOKENS 2 * {: cap:n :}
   cap MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop BIG-LEX-A!
   cap BIG-LEX-U !
   0 begin dup BIG-LEX-TOKENS < while
      dup BIG-LEX-PUT
      1+
   repeat drop ;

: INIT-FIXTURES  ( -- )
   FIX-NEW LEX-B !  FIX-NEW BAD-B !  FIX-NEW SRC-B !  FIX-NEW GEN-B !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW WANT-V !
   INIT-LEX-FIX
   INIT-BIG-LEX ;

: FREE-FIXTURES  ( -- )
   LEX-B @ VEC:DELETE  BAD-B @ VEC:DELETE  SRC-B @ VEC:DELETE
   GEN-B @ VEC:DELETE  WANT-V @ VEC:DELETE ;

\ ---- SOURCE against the tokens of drawn source -------------------------------
\ The generator writes words, numbers, string literals, `\` and `(` comments
\ and blank runs, and records each token it writes: kind, byte, length, and
\ CONTENT's byte and length, -1 for a word's. A literal or a paren comment may
\ touch the item after it. A line and column count the bytes before them.

500 constant LEX-CASES
TYPED-VARIABLE LEX-RUN PROP:config
16 constant LEX-ITEMS-MOST
6 constant LEX-RUN-MOST
5 constant LEX-CELLS

: GEN-C+ ( n -- ) GEN-B @ FIX-C+ ;
: GEN-AT ( -- n ) GEN-B @ VEC:COUNT ;
: RUN-MORE? ( n -- bool ) LEX-RUN-MOST <  3 PROP:MORE?  and ;
: WANT-N+ ( n -- ) WANT-V @ VEC:PUSH ! ;

: WANT+ ( n n n n n -- )
   {: kind:n byte:n len:n cb:n cl:n :}
   kind WANT-N+  byte WANT-N+  len WANT-N+  cb WANT-N+  cl WANT-N+ ;

: WANT@ ( n n -- n ) {: k:n f:n :}
   WANT-V @ k LEX-CELLS * f + VEC:AT @ ;

: DRAW-BYTE ( str -- n ) {: set:str :}
   set STR:DATA  set STR:LEN PROP:RND%  + c@ ;

\ Bytes drawn from set while a continue flag holds.
: GEN-RUN ( str -- ) {: set:str :}
   0 begin dup RUN-MORE? while
      set DRAW-BYTE GEN-C+ 1+
   repeat drop ;

: GEN-BLANKS ( -- ) s\"  \t\n\r" GEN-RUN ;

: GEN-WORD ( -- )
   GEN-AT {: at:n :}
   s" xZ-);" DRAW-BYTE GEN-C+
   s\" xZ-);(\"\\:" GEN-RUN
   LINT-LEX:WORD at  GEN-AT at -  -1 0 WANT+ ;

: GEN-NUMBER ( -- )
   GEN-AT {: at:n :}
   3 PROP:RND% {: sign:n :}
   sign 1 = if 45 GEN-C+ then
   sign 2 = if 36 GEN-C+ then
   s" 0123456789" DRAW-BYTE GEN-C+
   s" 0123456789" GEN-RUN
   LINT-LEX:WORD at  GEN-AT at -  -1 0 WANT+ ;

\ An escaped literal's byte, raw or a whole escape.
: GEN-ESC-UNIT ( -- )
   6 PROP:RND% {: u:n :}
   u 3 < if s" a (" STR:DATA u + c@ GEN-C+ exit then
   92 GEN-C+  s\" \"\\n" STR:DATA u 3 - + c@ GEN-C+ ;

: GEN-PAYLOAD ( bool -- ) {: esc:bool :}
   esc 0= if s\" a ():;\\" GEN-RUN exit then
   0 begin dup RUN-MORE? while
      GEN-ESC-UNIT 1+
   repeat drop ;

: GEN-LITERAL ( -- )
   GEN-AT {: at:n :}
   s" sScC." DRAW-BYTE GEN-C+
   2 PROP:RND% 0<> {: esc:bool :}
   esc if 92 GEN-C+ then
   DQUOTE GEN-C+
   GEN-AT at - {: len:n :}
   s\"  \t" DRAW-BYTE GEN-C+
   GEN-AT {: cb:n :}
   esc GEN-PAYLOAD
   LINT-LEX:WORD at len cb  GEN-AT cb -  WANT+
   DQUOTE GEN-C+ ;

: GEN-LINE-COMMENT ( -- )
   92 GEN-C+  s\" a \"(\\" GEN-RUN  10 GEN-C+ ;

: GEN-PAREN-COMMENT ( -- )
   GEN-AT {: at:n :}
   40 GEN-C+  s\"  \t\n" DRAW-BYTE GEN-C+
   s\" a (\"\\:\n" GEN-RUN
   GEN-AT at 1+ - {: cl:n :}
   41 GEN-C+
   LINT-LEX:COMMENT at  GEN-AT at -  at 1+ cl WANT+ ;

\ One item; true when the next may touch it.
: GEN-ITEM ( -- bool )
   5 PROP:RND% {: kind:n :}
   kind 0= if GEN-WORD false exit then
   kind 1 = if GEN-NUMBER false exit then
   kind 2 = if GEN-LITERAL true exit then
   kind 3 = if GEN-LINE-COMMENT false exit then
   GEN-PAREN-COMMENT true ;

: GEN-SOURCE ( -- )
   GEN-B @ FIX-RESET  WANT-V @ 0 VEC:RESIZE
   GEN-BLANKS
   0 begin dup LEX-ITEMS-MOST <  6 PROP:MORE?  and while
      GEN-ITEM  4 PROP:RND% 3 =  and 0= if
         s\"  \t\n\r" DRAW-BYTE GEN-C+  GEN-BLANKS
      then
      1+
   repeat drop ;

\ The source with its control bytes spelled as escapes.
: NOTE-SOURCE ( str -- ) {: s:str :}
   s\" source \"" PROP:NOTE
   s STR:LEN 0 ?do
      s STR:DATA i + c@ {: c:n :}
      c 10 = if s" \n" PROP:NOTE else
      c 9 = if s" \t" PROP:NOTE else
      c 13 = if s" \r" PROP:NOTE else
         s STR:DATA i + 1 >str PROP:NOTE
      then then then
   loop
   s\" \"; " PROP:NOTE ;

: LINE-AT ( str n -- n ) {: s:str b:n :}
   1 b 0 ?do s STR:DATA i + c@ 10 = if 1+ then loop ;

: COL-AT ( str n -- n ) {: s:str b:n :}
   b begin
      dup 0 > if s STR:DATA over 1- + c@ 10 <> else false then
   while 1- repeat
   b swap - 1+ ;

: CONTENT-OK? ( str n -- bool ) {: s:str k:n :}
   k LINT-LEX:CONTENT {: c:str :}
   c STR:LEN k 4 WANT@ <> if false exit then
   k 3 WANT@ 0< if true exit then
   c STR:DATA  s STR:DATA k 3 WANT@ +  = ;

: TOKEN-OK? ( str n -- bool ) {: s:str k:n :}
   k 1 WANT@ {: b:n :}
   k LINT-LEX:TOKEN {: t:str :}
   k LINT-LEX:KIND@ k 0 WANT@ <> if false exit then
   k LINT-LEX:BYTE@ b <> if false exit then
   t STR:DATA  s STR:DATA b +  <> if false exit then
   t STR:LEN k 2 WANT@ <> if false exit then
   k LINT-LEX:LINE@ s b LINE-AT <> if false exit then
   k LINT-LEX:COL@ s b COL-AT <> if false exit then
   s k CONTENT-OK? ;

: TOKENS-OK? ( str -- bool ) {: s:str :}
   LINT-LEX:COUNT  WANT-V @ VEC:COUNT LEX-CELLS /  <> if
      s" token count " LINT-LEX:COUNT PROP:NOTE-N  false exit
   then
   LINT-LEX:COUNT 0 ?do
      s i TOKEN-OK? 0= if s" token " i PROP:NOTE-N  false unloop exit then
   loop
   true ;

: LEX-OK? ( -- bool )
   GEN-SOURCE
   GEN-B @ FIX$ {: s:str :}
   s NOTE-SOURCE
   s LINT-LEX:SOURCE
   LINT-LEX:ERROR? if
      s" error " LINT-LEX:ERROR-KIND@ PROP:NOTE-N  false exit
   then
   s TOKENS-OK? ;

\ SOURCE reads drawn source into the tokens written, each at its byte, line
\ and column, with its CONTENT.
: TEST-LEXER-PROPERTY ( -- )
   LEX-CASES LEX-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED LEX-RUN PROP-CONFIG:SEED !
   LEX-RUN [: LEX-OK? ;] PROP:CHECK ASSERT ;

\ A left parenthesis attached to the rest of a token is a Forth name, while a
\ standalone parenthesis still opens an inert comment.  The fake definers in
\ the trailing comment prove they never reach a structural lint consumer.
: TEST-LEXER-PAREN-NAME ( -- )
   s" : (CMP) ( n -- n ) dup ; ( : FORGED ; TRUSTED: BAD ; )" LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 6 ASSERT=
   0 LINT-LEX:TOKEN s" :" ASSERT$
   1 LINT-LEX:KIND@ LINT-LEX:WORD ASSERT=
   1 LINT-LEX:TOKEN s" (CMP)" ASSERT$
   2 LINT-LEX:KIND@ LINT-LEX:COMMENT ASSERT=
   2 LINT-LEX:CONTENT s"  n -- n " ASSERT$
   3 LINT-LEX:TOKEN s" dup" ASSERT$
   4 LINT-LEX:TOKEN s" ;" ASSERT$
   5 LINT-LEX:KIND@ LINT-LEX:COMMENT ASSERT=
   5 LINT-LEX:CONTENT s"  : FORGED ; TRUSTED: BAD ; " ASSERT$
   s" (" LINT-LEX:SOURCE
   LINT-LEX:COUNT 1 ASSERT=
   0 LINT-LEX:KIND@ LINT-LEX:COMMENT ASSERT=
   0 LINT-LEX:CONTENT STR:LEN 0 ASSERT= ;

\ A parenthesized name lexes as one WORD wherever it stands, not only where a
\ definer just parsed it. In call position nothing precedes it, so only the
\ attached-paren rule itself keeps `(X)` out of the comment path.
: TEST-LEXER-PAREN-CALL ( -- )
   s" : USE (CMP) (X) 2drop ;" LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 6 ASSERT=
   0 LINT-LEX:TOKEN s" :" ASSERT$
   1 LINT-LEX:TOKEN s" USE" ASSERT$
   2 LINT-LEX:KIND@ LINT-LEX:WORD ASSERT=   2 LINT-LEX:TOKEN s" (CMP)" ASSERT$
   3 LINT-LEX:KIND@ LINT-LEX:WORD ASSERT=   3 LINT-LEX:TOKEN s" (X)" ASSERT$
   4 LINT-LEX:TOKEN s" 2drop" ASSERT$
   5 LINT-LEX:TOKEN s" ;" ASSERT$ ;

\ An operand is data and names nothing: after `' :` the `:` defines nothing, so
\ the `char` after it takes the `(`.
: TEST-LEXER-OPERAND-NAMES-NOTHING ( -- )
   s" ' : char ( x" LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 5 ASSERT=
   1 LINT-LEX:TOKEN s" :" ASSERT$
   3 LINT-LEX:KIND@ LINT-LEX:WORD ASSERT=  3 LINT-LEX:TOKEN s" (" ASSERT$
   4 LINT-LEX:TOKEN s" x" ASSERT$ ;

\ A parsing keyword the engine runs takes the next whitespace-delimited token raw,
\ whatever it spells: `char \` is one word and hides nothing after it, and
\ `['] (` opens no comment. Named after a definer, `char` is a name and takes
\ nothing, so the `( -- n )` after it is that definition's stack comment.
: TEST-LEXER-PARSER-OPERAND ( -- )
   s" : char ( -- n ) 7 ; char \ x ['] ( y" LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 11 ASSERT=
   1 LINT-LEX:TOKEN s" char" ASSERT$
   2 LINT-LEX:KIND@ LINT-LEX:COMMENT ASSERT= 2 LINT-LEX:CONTENT s"  -- n " ASSERT$
   5 LINT-LEX:TOKEN s" char" ASSERT$
   6 LINT-LEX:KIND@ LINT-LEX:WORD ASSERT=    6 LINT-LEX:TOKEN s" \" ASSERT$
   7 LINT-LEX:TOKEN s" x" ASSERT$
   9 LINT-LEX:KIND@ LINT-LEX:WORD ASSERT=    9 LINT-LEX:TOKEN s" (" ASSERT$
   10 LINT-LEX:TOKEN s" y" ASSERT$ ;

\ A body looks a token up among its live locals before the parsing keywords and
\ the string openers, byte for byte, as the engine and the checker do, so a
\ local named `char`, `[']` or `s"` takes no operand and opens nothing, and the
\ `;` after them ends the definition. A `{: … :}` group reads its names raw, each
\ a marked operand, and its closer is a plain word. After the `;` the `char` is
\ the top-level keyword again. A group that never closes ends with the input.
: TEST-LEXER-LOCAL-NAMES ( -- )
   SRC-RESET
   s" : F ( n -- n ) {: char ['] s" SRC+ SRC-Q
   s"  :} char ['] s" SRC+ SRC-Q
   s"  ; char X" SRC+
   SRC$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 14 ASSERT=
   3 LINT-LEX:TOKEN s" {:" ASSERT$        3 LINT-LEX:OPERAND? 0= ASSERT
   4 LINT-LEX:TOKEN s" char" ASSERT$      4 LINT-LEX:OPERAND? ASSERT
   5 LINT-LEX:TOKEN s" [']" ASSERT$       5 LINT-LEX:OPERAND? ASSERT
   6 LINT-LEX:KIND@ LINT-LEX:WORD ASSERT= 6 LINT-LEX:CONTENT STR:LEN 0 ASSERT=
   6 LINT-LEX:OPERAND? ASSERT
   7 LINT-LEX:TOKEN s" :}" ASSERT$        7 LINT-LEX:OPERAND? 0= ASSERT
   8 LINT-LEX:TOKEN s" char" ASSERT$      8 LINT-LEX:OPERAND? 0= ASSERT
   9 LINT-LEX:TOKEN s" [']" ASSERT$       9 LINT-LEX:OPERAND? 0= ASSERT
   10 LINT-LEX:KIND@ LINT-LEX:WORD ASSERT= 10 LINT-LEX:CONTENT STR:LEN 0 ASSERT=
   10 LINT-LEX:OPERAND? 0= ASSERT
   11 LINT-LEX:TOKEN s" ;" ASSERT$        11 LINT-LEX:OPERAND? 0= ASSERT
   13 LINT-LEX:TOKEN s" X" ASSERT$        13 LINT-LEX:OPERAND? ASSERT
   s" : U {: a b" LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 5 ASSERT=
   4 LINT-LEX:TOKEN s" b" ASSERT$         4 LINT-LEX:OPERAND? ASSERT ;

\ A local lives to its block's end, inside a quotation too, and `else` drops the
\ true arm's. A body `char` or `CHAR` takes nothing, whichever opener began it.
: TEST-LEXER-LOCAL-SCOPE ( -- )
   s" : G ( n -- ) {: [char] :} if {: char :} char else char A then [: [char] ;] [char] ; char B"
   LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 22 ASSERT=
   10 LINT-LEX:TOKEN s" char" ASSERT$     10 LINT-LEX:OPERAND? 0= ASSERT
   11 LINT-LEX:TOKEN s" else" ASSERT$
   13 LINT-LEX:TOKEN s" A" ASSERT$        13 LINT-LEX:OPERAND? 0= ASSERT
   16 LINT-LEX:TOKEN s" [char]" ASSERT$   16 LINT-LEX:OPERAND? 0= ASSERT
   17 LINT-LEX:TOKEN s" ;]" ASSERT$       17 LINT-LEX:OPERAND? 0= ASSERT
   19 LINT-LEX:TOKEN s" ;" ASSERT$        19 LINT-LEX:OPERAND? 0= ASSERT
   21 LINT-LEX:TOKEN s" B" ASSERT$        21 LINT-LEX:OPERAND? ASSERT
   s" : H ( n -- n ) {: char :} CHAR ; char ; ' x" LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 12 ASSERT=
   7 LINT-LEX:TOKEN s" ;" ASSERT$         7 LINT-LEX:OPERAND? 0= ASSERT
   8 LINT-LEX:TOKEN s" char" ASSERT$      8 LINT-LEX:OPERAND? 0= ASSERT
   9 LINT-LEX:OPERAND? ASSERT
   11 LINT-LEX:TOKEN s" x" ASSERT$        11 LINT-LEX:OPERAND? ASSERT
   s\" TRUSTED: char ( -- n ) char \\ x\n; kernel: char ( -- n ) char \\ y\n;"
   LINT-LEX:SOURCE
   LINT-LEX:COUNT 10 ASSERT=
   1 LINT-LEX:TOKEN s" char" ASSERT$      2 LINT-LEX:CONTENT s"  -- n " ASSERT$
   4 LINT-LEX:TOKEN s" ;" ASSERT$
   6 LINT-LEX:TOKEN s" char" ASSERT$      7 LINT-LEX:CONTENT s"  -- n " ASSERT$
   9 LINT-LEX:TOKEN s" ;" ASSERT$ ;

\ OPERAND scans the rest of the source again from its token with the locals that
\ are live there: the `char` after the operand it marks is still the local. A
\ `{:` taken as an operand opens no group, so the word after it is no name.
: TEST-LEXER-LOCAL-RESCAN ( -- )
   s" : P ( n -- n ) {: char :} create char char ;" LINT-LEX:SOURCE
   6 LINT-LEX:OPERAND
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 10 ASSERT=
   7 LINT-LEX:TOKEN s" char" ASSERT$      7 LINT-LEX:OPERAND? ASSERT
   8 LINT-LEX:TOKEN s" char" ASSERT$      8 LINT-LEX:OPERAND? 0= ASSERT
   9 LINT-LEX:TOKEN s" ;" ASSERT$         9 LINT-LEX:OPERAND? 0= ASSERT
   s" create {: x :}" LINT-LEX:SOURCE
   0 LINT-LEX:OPERAND
   LINT-LEX:COUNT 4 ASSERT=
   1 LINT-LEX:TOKEN s" {:" ASSERT$        1 LINT-LEX:OPERAND? ASSERT
   2 LINT-LEX:TOKEN s" x" ASSERT$         2 LINT-LEX:OPERAND? 0= ASSERT ;

: TEST-ONE-ENGINE-DELIM ( n -- ) {: c:n :}
   SRC-RESET
   s" LEFT" SRC+  c SRC-C+
   LPAREN-C SRC-C+  c SRC-C+  s" hidden )" SRC+
   c SRC-C+  s" RIGHT" SRC+
   LEX-SRC
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 3 ASSERT=
   0 LINT-LEX:TOKEN s" LEFT" ASSERT$
   1 LINT-LEX:KIND@ LINT-LEX:COMMENT ASSERT=
   1 LINT-LEX:CONTENT STR:DATA c@ c ASSERT=
   2 LINT-LEX:TOKEN s" RIGHT" ASSERT$ ;

: TEST-DELIM-RANGE ( n n -- ) {: lo:n hi:n :}
   lo begin dup hi < while
      dup TEST-ONE-ENGINE-DELIM
      1+
   repeat drop ;

\ Every engine-only control delimiter must separate top-level words and make a
\ following parenthesis a standalone comment opener.
: TEST-LEXER-ENGINE-DELIMS ( -- )
   0 $09 TEST-DELIM-RANGE
   $0B $0D TEST-DELIM-RANGE
   $0E $20 TEST-DELIM-RANGE ;

\ A clean scan must leave the generic diagnostic record at its cleared state, so
\ ERROR-KIND@ alone distinguishes "no diagnostic" from a real one.
: TEST-LEXER-NO-ERROR ( -- )
   LEX-FIX$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:ERROR-KIND@ LINT-LEX:BAD-STRING <> ASSERT
   LINT-LEX:ERROR-KIND@ 0 ASSERT=
   LINT-LEX:ERROR-BYTE@ 0 ASSERT=
   LINT-LEX:ERROR-LINE@ 0 ASSERT=
   LINT-LEX:ERROR-COL@ 0 ASSERT= ;

: TEST-LEXER-UNTERM-QUOTE ( -- )
   UNTERM-FIX$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? ASSERT
   LINT-LEX:ERROR-KIND@ LINT-LEX:BAD-STRING ASSERT=
   LINT-LEX:ERROR-BYTE@ 6 ASSERT=
   LINT-LEX:ERROR-LINE@ 1 ASSERT=
   LINT-LEX:ERROR-COL@ 7 ASSERT=
   2 LINT-LEX:CONTENT STR:LEN 0 ASSERT= ;

\ SOURCE clears prior state before every scan, so a good file scanned after a
\ malformed one reports no diagnostic and a full, exact token table. The
\ malformed scan is established here rather than inherited from a sibling test,
\ so reordering RUN cannot quietly turn the cleared-state pins into no-ops.
: TEST-LEXER-REUSE-AFTER-ERROR ( -- )
   UNTERM-FIX$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? ASSERT
   LEX-FIX$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:ERROR-KIND@ 0 ASSERT=
   LINT-LEX:ERROR-BYTE@ 0 ASSERT=
   LINT-LEX:ERROR-LINE@ 0 ASSERT=
   LINT-LEX:ERROR-COL@ 0 ASSERT=
   LINT-LEX:COUNT 7 ASSERT=
   0 LINT-LEX:TOKEN s" :" ASSERT$
   6 LINT-LEX:TOKEN s" ;" ASSERT$ ;

\ RELEASE unmaps the tables, and runs again with none mapped; the next SOURCE
\ maps them again and answers the same tokens.
: TEST-LEXER-RELEASE ( -- )
   LEX-FIX$ LINT-LEX:SOURCE
   LINT-LEX:RELEASE
   LINT-LEX:COUNT 0 ASSERT=
   LINT-LEX:RELEASE
   LEX-FIX$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 7 ASSERT=
   0 LINT-LEX:TOKEN s" :" ASSERT$
   6 LINT-LEX:TOKEN s" ;" ASSERT$ ;

\ src/core/checker.f names primitives `s"`, `c"`, `."`, `s\"`, `c\"`, `.\"`, `[']`
\ and `[char]`. The engine reads an entry's name with `parse-name`, so none of
\ those names opens a string; a word-at-a-time lexer that thinks otherwise eats
\ real source. Each entry form gets all eight names, and the definition after
\ the last entry proves the scanner handed the source back.
: EIGHT-BARE-ENTRIES$  ( -- str )
   SRC-RESET
   s" EPRIM: s" SRC+       SRC-Q            s"  PE-N EPRIM;" SRC+  SRC-NL
   s" EPRIM: c" SRC+       SRC-Q            s"  PE-N EPRIM;" SRC+  SRC-NL
   s" EPRIM: ." SRC+       SRC-Q            s"  PE-N EPRIM;" SRC+  SRC-NL
   s" EPRIM: s" SRC+  SRC-BS SRC-Q          s"  PE-N EPRIM;" SRC+  SRC-NL
   s" EPRIM: c" SRC+  SRC-BS SRC-Q          s"  PE-N EPRIM;" SRC+  SRC-NL
   s" EPRIM: ." SRC+  SRC-BS SRC-Q          s"  PE-N EPRIM;" SRC+  SRC-NL
   s" EPRIM: ['] PE-N EPRIM;" SRC+                               SRC-NL
   s" EPRIM: [char] PE-N EPRIM;" SRC+                            SRC-NL
   s" : AFTER dup ;" SRC+
   SRC$ ;

: EIGHT-PKG-ENTRIES$  ( -- str )
   SRC-RESET
   s" EPPRIM: PK s" SRC+       SRC-Q     s"  PE-N ECLOSE-PRIVATE" SRC+  SRC-NL
   s" EPPRIM: PK c" SRC+       SRC-Q     s"  PE-N ECLOSE-PRIVATE" SRC+  SRC-NL
   s" EPPRIM: PK ." SRC+       SRC-Q     s"  PE-N ECLOSE-PRIVATE" SRC+  SRC-NL
   s" EPPRIM: PK s" SRC+  SRC-BS SRC-Q   s"  PE-N ECLOSE-PRIVATE" SRC+  SRC-NL
   s" EPPRIM: PK c" SRC+  SRC-BS SRC-Q   s"  PE-N ECLOSE-PRIVATE" SRC+  SRC-NL
   s" EPPRIM: PK ." SRC+  SRC-BS SRC-Q   s"  PE-N ECLOSE-PRIVATE" SRC+  SRC-NL
   s" EPPRIM: PK ['] PE-N ECLOSE-PRIVATE" SRC+                    SRC-NL
   s" EPPRIM: PK [char] PE-N ECLOSE-PRIVATE" SRC+                 SRC-NL
   s" : AFTER drop ;" SRC+
   SRC$ ;

: TEST-ENTRY-QUOTE-NAMES ( -- )
   EIGHT-BARE-ENTRIES$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 12 ASSERT=
   REG-COUNT 8 ASSERT=
   0 1 21 ASSERT-BARE-ENTRY  1 2 21 ASSERT-BARE-ENTRY  2 3 21 ASSERT-BARE-ENTRY
   3 4 22 ASSERT-BARE-ENTRY  4 5 22 ASSERT-BARE-ENTRY  5 6 22 ASSERT-BARE-ENTRY
   6 7 22 ASSERT-BARE-ENTRY  7 8 25 ASSERT-BARE-ENTRY
   8 LINT-LEX:TOKEN s" :" ASSERT$      8 LINT-LEX:LINE@ 9 ASSERT=
   9 LINT-LEX:TOKEN s" AFTER" ASSERT$
   10 LINT-LEX:TOKEN s" dup" ASSERT$
   11 LINT-LEX:TOKEN s" ;" ASSERT$
   EIGHT-PKG-ENTRIES$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 12 ASSERT=
   REG-COUNT 8 ASSERT=
   0 1 33 ASSERT-PKG-ENTRY    1 2 33 ASSERT-PKG-ENTRY    2 3 33 ASSERT-PKG-ENTRY
   3 4 34 ASSERT-PKG-ENTRY    4 5 34 ASSERT-PKG-ENTRY    5 6 34 ASSERT-PKG-ENTRY
   6 7 34 ASSERT-PKG-ENTRY    7 8 37 ASSERT-PKG-ENTRY
   8 LINT-LEX:TOKEN s" :" ASSERT$      8 LINT-LEX:LINE@ 9 ASSERT=
   9 LINT-LEX:TOKEN s" AFTER" ASSERT$
   11 LINT-LEX:TOKEN s" ;" ASSERT$ ;

\ Openers and closers spelled in a top-level comment or string body never reach
\ the entry scanner at all, so no registry token appears and the paren comment
\ stays one COMMENT token.
: FAKE-ENTRIES$  ( -- str )
   SRC-RESET
   SRC-BS  s"  EPRIM: FAKE EPRIM;" SRC+  SRC-NL
   s" ( EPPRIM: PK FAKE2 ECLOSE-PRIVATE )" SRC+  SRC-NL
   s" : HOLDER s" SRC+  SRC-Q  s"  EPRIM: FAKE3 EPRIM;" SRC+  SRC-Q
   s"  drop ;" SRC+
   SRC$ ;

: TEST-ENTRY-FAKE-IN-COMMENT-AND-STRING ( -- )
   FAKE-ENTRIES$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   REG-COUNT 0 ASSERT=
   LINT-LEX:COUNT 6 ASSERT=
   0 LINT-LEX:KIND@ LINT-LEX:COMMENT ASSERT=
   0 LINT-LEX:LINE@ 2 ASSERT=
   1 LINT-LEX:TOKEN s" :" ASSERT$
   2 LINT-LEX:TOKEN s" HOLDER" ASSERT$
   4 LINT-LEX:TOKEN s" drop" ASSERT$
   5 LINT-LEX:TOKEN s" ;" ASSERT$ ;

\ Forth is case-insensitive, so the engine executes every spelling below.
: TEST-ENTRY-CASE-FOLD ( -- )
   SRC-RESET  s" eprim: foo PE-N EpRiM;" SRC+
   LEX-SRC  ASSERT-ONE-ENTRY
   SRC-RESET  s" EpPrIm: pk foo PE-N EcLoSe-PrIvAtE" SRC+
   LEX-SRC  ASSERT-ONE-ENTRY
   SRC-RESET  s" EPPRIM: PK FOO PE-N eclose-private" SRC+
   LEX-SRC  ASSERT-ONE-ENTRY ;

\ A header field names the primitive, so an opener or a closer standing there
\ means the header is missing. Every case reports the header field it rejects,
\ and the scan stops with no token from the entry or after it.
: TEST-ENTRY-BAD-HEADER ( -- )
   SRC-RESET  s" EPRIM: EPRIM: PE-N EPRIM;" SRC+
   LEX-SRC  7 1 8 ASSERT-BAD-AT  LINT-LEX:COUNT 0 ASSERT=
   SRC-RESET  s" EPRIM: EPRIM;" SRC+
   LEX-SRC  7 1 8 ASSERT-BAD-AT  LINT-LEX:COUNT 0 ASSERT=
   SRC-RESET  s" EPPRIM: ECLOSE-PRIVATE FOO PE-N ECLOSE-PRIVATE" SRC+
   LEX-SRC  8 1 9 ASSERT-BAD-AT  LINT-LEX:COUNT 0 ASSERT=
   SRC-RESET  s" EPPRIM: PK ECLOSE-PRIVATE" SRC+
   LEX-SRC  11 1 12 ASSERT-BAD-AT  LINT-LEX:COUNT 0 ASSERT= ;

\ The diagnostic names the token the rule rejects and the entry's opener; the
\ tokens before the entry survive while nothing at or after it is exposed.
: LATE-BAD-ENTRY$  ( -- str )
   SRC-RESET
   s" : FIRST dup ;" SRC+  SRC-NL
   s"    EPRIM: EPRIM;" SRC+  SRC-NL
   s" : NEVER-SEEN drop ;" SRC+
   SRC$ ;

: TEST-ENTRY-DIAGNOSTIC-SPAN ( -- )
   LATE-BAD-ENTRY$ LINT-LEX:SOURCE
   24 2 11 ASSERT-BAD-AT
   LINT-LEX:ENTRY-LINE@ 2 ASSERT=  LINT-LEX:ENTRY-COL@ 4 ASSERT=
   LINT-LEX:COUNT 4 ASSERT=
   0 LINT-LEX:TOKEN s" :" ASSERT$
   1 LINT-LEX:TOKEN s" FIRST" ASSERT$
   3 LINT-LEX:TOKEN s" ;" ASSERT$ ;

\ After one of these the engine consumes the next word as a parsed name and never
\ executes it, so `: EPRIM: ( -- )` declares the opener instead of opening an
\ entry, which would swallow the source up to the closer.
: DEFINER-POSITION$  ( -- str )
   SRC-RESET
   s" : EPRIM: dup ;" SRC+  SRC-NL
   s" : EPPRIM: drop ;" SRC+  SRC-NL
   s" ' EPRIM: : A drop ;" SRC+  SRC-NL
   s" : C undefine EPRIM: ;" SRC+  SRC-NL
   s" : D ['] EPRIM: drop ;" SRC+  SRC-NL
   s" : LAST over ;" SRC+
   SRC$ ;

: TEST-ENTRY-DEFINER-POSITION ( -- )
   DEFINER-POSITION$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   REG-COUNT 0 ASSERT=
   LINT-LEX:COUNT 29 ASSERT=
   1 LINT-LEX:TOKEN s" EPRIM:" ASSERT$   1 LINT-LEX:KIND@ LINT-LEX:WORD ASSERT=
   2 LINT-LEX:TOKEN s" dup" ASSERT$
   5 LINT-LEX:TOKEN s" EPPRIM:" ASSERT$
   25 LINT-LEX:TOKEN s" :" ASSERT$
   26 LINT-LEX:TOKEN s" LAST" ASSERT$
   27 LINT-LEX:TOKEN s" over" ASSERT$
   28 LINT-LEX:TOKEN s" ;" ASSERT$ ;

: TEST-ENTRY-REUSE-AFTER-ERROR ( -- )
   SRC-RESET  s" EPRIM: FOO PE-N PE-IN" SRC+
   LEX-SRC  21 1 22 ASSERT-BAD-AT
   EIGHT-BARE-ENTRIES$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:ERROR-KIND@ 0 ASSERT=
   LINT-LEX:ERROR-BYTE@ 0 ASSERT=
   LINT-LEX:ERROR-LINE@ 0 ASSERT=
   LINT-LEX:ERROR-COL@ 0 ASSERT=
   LINT-LEX:COUNT 12 ASSERT=
   REG-COUNT 8 ASSERT=
   11 LINT-LEX:TOKEN s" ;" ASSERT$ ;

\ The engine's table (src/habu/prims.f) writes `EPRIM: name ... EPRIM;` and
\ `EPPRIM: pkg name ... ECLOSE-PRIVATE`, and its opener parses the name, so an
\ entry named `create` or `:` is an entry: neither name defines the closer after
\ it. The definition after the entries proves the scanner handed the source
\ back.
: DEFINER-NAMED-ENTRIES$  ( -- str )
   SRC-RESET
   s" EPRIM: create EPRIM;" SRC+  SRC-NL
   s" EPRIM: : EPRIM;" SRC+  SRC-NL
   s" EPPRIM: PK create ECLOSE-PRIVATE" SRC+  SRC-NL
   s" EPPRIM: PK : PE-N PE-OUT ECLOSE-PRIVATE" SRC+  SRC-NL
   s" : AFTER dup ;" SRC+
   SRC$ ;

: TEST-ENTRY-DEFINER-NAMES ( -- )
   DEFINER-NAMED-ENTRIES$ LINT-LEX:SOURCE
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 8 ASSERT=
   REG-COUNT 4 ASSERT=
   0 1 20 ASSERT-ENTRY-SPAN  0 LINT-LEX:TOKEN s" EPRIM: create EPRIM;" ASSERT$
   1 2 15 ASSERT-ENTRY-SPAN  1 LINT-LEX:TOKEN s" EPRIM: : EPRIM;" ASSERT$
   2 3 32 ASSERT-ENTRY-SPAN
   2 LINT-LEX:TOKEN s" EPPRIM: PK create ECLOSE-PRIVATE" ASSERT$
   3 4 39 ASSERT-ENTRY-SPAN
   3 LINT-LEX:TOKEN s" EPPRIM: PK : PE-N PE-OUT ECLOSE-PRIVATE" ASSERT$
   4 LINT-LEX:TOKEN s" :" ASSERT$      4 LINT-LEX:LINE@ 5 ASSERT=
   5 LINT-LEX:TOKEN s" AFTER" ASSERT$
   7 LINT-LEX:TOKEN s" ;" ASSERT$ ;

\ An entry the source ends inside is malformed at the source's end.
: TEST-ENTRY-UNCLOSED ( -- )
   SRC-RESET  s" EPRIM: FOO PE-N" SRC+
   LEX-SRC  15 1 16 ASSERT-BAD-AT  LINT-LEX:COUNT 0 ASSERT=
   SRC-RESET  s" EPPRIM: PK FOO PE-N" SRC+
   LEX-SRC  19 1 20 ASSERT-BAD-AT  LINT-LEX:COUNT 0 ASSERT=
   SRC-RESET  s" EPRIM:" SRC+
   LEX-SRC  6 1 7 ASSERT-BAD-AT  LINT-LEX:COUNT 0 ASSERT=
   SRC-RESET  s" EPPRIM: PK" SRC+
   LEX-SRC  10 1 11 ASSERT-BAD-AT  LINT-LEX:COUNT 0 ASSERT= ;

\ An entry ends at the first closer of either kind, whichever entry it opened,
\ and the closer after it is a word of the source again.
: TEST-ENTRY-EITHER-CLOSER ( -- )
   SRC-RESET  s" EPRIM: FOO PE-N ECLOSE-PRIVATE EPRIM;" SRC+
   LEX-SRC
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 2 ASSERT=
   0 1 30 ASSERT-ENTRY-SPAN
   0 LINT-LEX:TOKEN s" EPRIM: FOO PE-N ECLOSE-PRIVATE" ASSERT$
   1 LINT-LEX:KIND@ LINT-LEX:WORD ASSERT=  1 LINT-LEX:TOKEN s" EPRIM;" ASSERT$
   SRC-RESET  s" EPPRIM: PK FOO PE-N EPRIM; ECLOSE-PRIVATE" SRC+
   LEX-SRC
   LINT-LEX:ERROR? 0= ASSERT
   LINT-LEX:COUNT 2 ASSERT=
   0 1 26 ASSERT-ENTRY-SPAN
   0 LINT-LEX:TOKEN s" EPPRIM: PK FOO PE-N EPRIM;" ASSERT$
   1 LINT-LEX:KIND@ LINT-LEX:WORD ASSERT=
   1 LINT-LEX:TOKEN s" ECLOSE-PRIVATE" ASSERT$ ;

\ A REF clause is `REF` and the token after it, so a closer there is its
\ operand and the entry closes at the second closer.
: TEST-ENTRY-REF-OPERAND ( -- )
   SRC-RESET  s" EPRIM: FOO PE-N REF EPRIM; EPRIM;" SRC+
   LEX-SRC  ASSERT-ONE-ENTRY ;

\ An entry body holds only atoms and REF clauses: a parsing word there makes the
\ entry malformed.
: TEST-ENTRY-PARSER-IN-BODY ( -- )
   SRC-RESET  s" EPRIM: FOO postpone EPRIM; PE-N EPRIM;" SRC+
   LEX-SRC  11 1 12 ASSERT-BAD-AT  LINT-LEX:COUNT 0 ASSERT= ;

: TEST-BIG-LEXER  ( -- )
   BIG-LEX$ LINT-LEX:SOURCE
   LINT-LEX:COUNT BIG-LEX-TOKENS ASSERT=
   0 LINT-LEX:TOKEN s" x" ASSERT$
   8192 LINT-LEX:TOKEN s" x" ASSERT$
   BIG-LEX-TOKENS 1- LINT-LEX:TOKEN s" x" ASSERT$ ;

: RUN  ( -- )
   1 TEST-N !
   INIT-FIXTURES
   TEST-LEXER-PROPERTY
   TEST-LEXER-PAREN-NAME
   TEST-LEXER-PAREN-CALL
   TEST-LEXER-OPERAND-NAMES-NOTHING
   TEST-LEXER-PARSER-OPERAND
   TEST-LEXER-LOCAL-NAMES
   TEST-LEXER-LOCAL-SCOPE
   TEST-LEXER-LOCAL-RESCAN
   TEST-LEXER-ENGINE-DELIMS
   TEST-LEXER-NO-ERROR
   TEST-LEXER-UNTERM-QUOTE
   TEST-LEXER-REUSE-AFTER-ERROR
   TEST-LEXER-RELEASE
   TEST-ENTRY-QUOTE-NAMES
   TEST-ENTRY-FAKE-IN-COMMENT-AND-STRING
   TEST-ENTRY-CASE-FOLD
   TEST-ENTRY-BAD-HEADER
   TEST-ENTRY-DIAGNOSTIC-SPAN
   TEST-ENTRY-DEFINER-POSITION
   TEST-ENTRY-REUSE-AFTER-ERROR
   TEST-ENTRY-DEFINER-NAMES
   TEST-ENTRY-UNCLOSED
   TEST-ENTRY-EITHER-CLOSER
   TEST-ENTRY-REF-OPERAND
   TEST-ENTRY-PARSER-IN-BODY
   TEST-BIG-LEXER
   FREE-FIXTURES
   s" source-lex-test: ok (" type TEST-N @ 1- FMT:.INT s"  assertions)" type cr ;

RUN

;package
