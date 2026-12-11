\ json-write-test.f - focused tests for the caller-owned checked JSON writer.
\ Run: bin/hb --load src/lib/json-write-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/property.f
require src/lib/fmt.f
require src/lib/json.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/memory.f
require src/lib/json/write.f

package JSON-TEST

10 constant JWT-LF
20 constant JWT-FILL-N

\ JWT-MAIN makes the outputs of JWT-A, JWT-B and JWT-STR-W, and JWT-STR-WANT,
\ JWT-STR-EXPECT and JWT-STR-CUTS, and deletes them;
\ each JWT-GROW-OPEN makes JWT-GROW-W's, which JWT-GROW-DONE deletes.
TYPED-VARIABLE JWT-OUT-A ^VEC:vector<u8>
TYPED-VARIABLE JWT-OUT-B ^VEC:vector<u8>
TYPED-VARIABLE JWT-A JSON:writer
TYPED-VARIABLE JWT-B JSON:writer

TYPED-VARIABLE JWT-GROW-OUT ^VEC:vector<u8>
TYPED-VARIABLE JWT-GROW-W JSON:writer
TYPED-VARIABLE JWT-MOVER ALLOC:allocator
variable JWT-MOVES   \ the blocks JWT-MOVE-RESIZE moved since JWT-GROW-OPEN
1024 BUFFER: JWT-LARGE-CHUNK
\ A source span's bytes, the output's first block and another source span's,
\ eight bytes each.
24 BUFFER: JWT-PLACE
TYPED-VARIABLE JWT-PLACER ALLOC:allocator

\ The text property's storage: its writer and output, what JSON.stringify
\ writes for the drawn text, the whole output expected, and the offsets the
\ text is split into parts at.
$40 constant JWT-STR-MAX-N   \ scalars in a drawn text
TYPED-VARIABLE JWT-STR-OUT ^VEC:vector<u8>
TYPED-VARIABLE JWT-STR-W JSON:writer
TYPED-VARIABLE JWT-STR-WANT ^VEC:vector<u8>
TYPED-VARIABLE JWT-STR-EXPECT ^VEC:vector<u8>
TYPED-VARIABLE JWT-STR-CUTS ^VEC:vector<n>
TYPED-VARIABLE JWT-STR-RUN PROP:config

\ Every escape kind: a quote, a backslash, a named control, and \u00XX with a
\ digit and with a letter.
create JWT-ESC-IN
   65 c, char " c, char \ c, JWT-LF c, 1 c, $1F c, 66 c,

create JWT-ESC-WANT
   char " c, 65 c, char \ c, char " c, char \ c, char \ c,
   char \ c, 110 c, char \ c, 117 c, char 0 c, char 0 c,
   char 0 c, 49 c, char \ c, 117 c, char 0 c, char 0 c, 49 c, 102 c,
   66 c, char " c,

create JWT-NAME
   65 c, char " c, 66 c,

\ A quoted and backslashed UTF-8 source crosses both grow thresholds when it
\ aliases the output: once for its plain width, again for its escaped width.
create JWT-RUN-IN
   65 c, char " c, $C3 c, $A9 c, char \ c, 66 c, 67 c,
create JWT-RUN-KEY-WANT
   65 c, char " c, $C3 c, $A9 c, char \ c, 66 c, 67 c,
   char " c, 65 c, char \ c, char " c, $C3 c, $A9 c,
   char \ c, char \ c, 66 c, 67 c, char " c, char : c,

: JWT-ESC-IN$ ( -- str )
   JWT-ESC-IN 7 >str ;

: JWT-ESC-WANT$ ( -- str )
   JWT-ESC-WANT 22 >str ;

: JWT-NAME$ ( -- str )
   JWT-NAME 3 >str ;

: JWT-TRUE ( -- bool )
   0 0= ;

: JWT-FALSE ( -- bool )
   JWT-TRUE 0= ;

: JWT-CHECK-REJECTS ( str -- )
   CHECK-QUIET-CANDIDATE! 0 T= ;

: JWT-CHECK-ACCEPTS ( str -- )
   CHECK-QUIET-CANDIDATE! -1 T= ;

: JWT-NEW ( -- ^VEC:vector<u8> )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

: JWT-OPEN-A ( -- ^JSON:writer )
   JWT-A JWT-OUT-A @ JSON:OPEN ;

: JWT-OPEN-B ( -- ^JSON:writer )
   JWT-B JWT-OUT-B @ JSON:OPEN ;

: JWT-EXPECTED-OBJECT$ ( -- str )
   SB-RESET
   [char] { SB-APPEND-C
   [char] " SB-APPEND-C s" name" SB-APPEND [char] " SB-APPEND-C [char] : SB-APPEND-C
   [char] " SB-APPEND-C 65 SB-APPEND-C [char] \ SB-APPEND-C [char] " SB-APPEND-C
   66 SB-APPEND-C [char] " SB-APPEND-C
   [char] , SB-APPEND-C
   [char] " SB-APPEND-C s" count" SB-APPEND [char] " SB-APPEND-C [char] : SB-APPEND-C
   s" 42" SB-APPEND
   [char] , SB-APPEND-C
   [char] " SB-APPEND-C s" ok" SB-APPEND [char] " SB-APPEND-C [char] : SB-APPEND-C
   s" true" SB-APPEND
   [char] , SB-APPEND-C
   [char] " SB-APPEND-C s" none" SB-APPEND [char] " SB-APPEND-C [char] : SB-APPEND-C
   s" null" SB-APPEND
   [char] } SB-APPEND-C
   SB$ ;

: JWT-EXPECTED-ARRAY$ ( -- str )
   SB-RESET
   [char] [ SB-APPEND-C
   s" 1" SB-APPEND
   [char] , SB-APPEND-C
   [char] " SB-APPEND-C 120 SB-APPEND-C [char] " SB-APPEND-C
   [char] , SB-APPEND-C
   s" false" SB-APPEND
   [char] ] SB-APPEND-C
   SB$ ;

: JWT-BUILD-OBJECT ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" name" JWT-NAME$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" count" 42 JSON:WRITE-FIELD-U
   JSON:WRITE-COMMA
   s" ok" JWT-TRUE JSON:WRITE-FIELD-BOOL
   JSON:WRITE-COMMA
   s" none" JSON:WRITE-FIELD-NULL
   JSON:WRITE-OBJECT-END ;

: JWT-BUILD-ARRAY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-ARRAY-START
   1 JSON:WRITE-U
   JSON:WRITE-COMMA
   s" x" JSON:WRITE-STRING
   JSON:WRITE-COMMA
   JWT-FALSE JSON:WRITE-BOOL
   JSON:WRITE-ARRAY-END ;

: JWT-TEST-OBJECT ( -- )
   JWT-OPEN-A JWT-BUILD-OBJECT
   JSON:WRITTEN$ JWT-EXPECTED-OBJECT$ T$= ;

: JWT-TEST-ARRAY ( -- )
   JWT-OPEN-A JWT-BUILD-ARRAY
   JSON:WRITTEN$ JWT-EXPECTED-ARRAY$ T$= ;

\ The point of caller-owned storage: two writers are alive at the same time over
\ different vectors, each document is interleaved with the other, and neither
\ sees the other's bytes.
: JWT-TEST-TWO-WRITERS ( -- )
   JWT-OPEN-A JSON:WRITE-OBJECT-START s" count" 42 JSON:WRITE-FIELD-U drop
   JWT-OPEN-B JSON:WRITE-ARRAY-START 1 JSON:WRITE-U JSON:WRITE-COMMA drop
   JWT-A JSON:WRITE-COMMA s" ok" JWT-TRUE JSON:WRITE-FIELD-BOOL JSON:WRITE-OBJECT-END drop
   JWT-B 2 JSON:WRITE-U JSON:WRITE-ARRAY-END drop
   JWT-A JSON:WRITTEN$ {: a:str :}
   JWT-B JSON:WRITTEN$ {: b:str :}
   a s\" {\"count\":42,\"ok\":true}" T$=
   b s" [1,2]" T$=
   a STR:DATA b STR:DATA <> TTRUE ;

: JWT-TEST-RESET ( -- )
   JWT-OPEN-A s" abc" JSON:WRITE-RAW drop
   JWT-A JSON:RESET drop
   JWT-A JSON:WRITTEN$ STR:LEN 0 T=
   JWT-A s" z" JSON:WRITE-RAW JSON:WRITTEN$ s" z" T$= ;

\ JWT-MOVER: an allocator whose every resize moves the block to a new heap
\ block and fills the old one with $EE before freeing it.
: JWT-MOVE-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   HEAP:ALLOCATOR len ALLOC:BYTES drop ;

\ JWT-PLACE's middle eight bytes are no heap block.
: JWT-MOVE-FREE ( ^u8 ^u8 -- )
   {: st:^ p:^ :}
   p JWT-PLACE 8 + = if exit then
   HEAP:ALLOCATOR p ALLOC:FREE ;

: JWT-MOVE-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ block:^ old:n new:n :}
   HEAP:ALLOCATOR new ALLOC:BYTES drop {: moved:^ :}
   block moved old new min BYTE-COPY
   $EE block old SPAN:MAKE SPAN:FILL
   st block JWT-MOVE-FREE
   1 JWT-MOVES +!
   moved ;

: JWT-MOVER-FILL ( -- )
   JWT-MOVER BYTE-VIEW
   [: JWT-MOVE-ALLOC ;] [: JWT-MOVE-RESIZE ;] [: JWT-MOVE-FREE ;]
   JWT-MOVER ALLOC:INIT ;

\ JWT-PLACER: JWT-MOVER, but a request for eight bytes, the output's first
\ block, gets JWT-PLACE's middle ones.
: JWT-PLACE-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   len 8 = if JWT-PLACE 8 + exit then
   st len JWT-MOVE-ALLOC ;

: JWT-PLACER-FILL ( -- )
   JWT-PLACER BYTE-VIEW
   [: JWT-PLACE-ALLOC ;] [: JWT-MOVE-RESIZE ;] [: JWT-MOVE-FREE ;]
   JWT-PLACER ALLOC:INIT ;

\ A vector on JWT-MOVER with room for eight bytes, so the cases outgrow it
\ and each growth moves the block.
: JWT-GROW-OPEN ( -- ^JSON:writer )
   JWT-MOVER 0 [type] u8 VEC:NEW {: v:^ :}
   v 8 VEC:RESERVE
   v JWT-GROW-OUT !
   0 JWT-MOVES !
   JWT-GROW-W v JSON:OPEN ;

\ The output's block moved since JWT-GROW-OPEN. A growth may land on a block
\ an earlier one freed, so the first block's address cannot tell.
: JWT-GROW-MOVED ( -- ) JWT-MOVES @ 0 > TTRUE ;

: JWT-GROW-DONE ( -- )
   JWT-GROW-W JSON:CLOSE
   JWT-GROW-OUT @ VEC:DELETE ;

: JWT-TEST-GROW-LIFECYCLE ( -- )
   JWT-NEW {: v:^ :}
   s" stale" v VEC:APPEND
   JWT-GROW-W v JSON:OPEN JSON:WRITTEN$ STR:LEN 0 T=
   JWT-GROW-W s" one" JSON:WRITE-RAW drop
   JWT-GROW-W JSON:RESET JSON:WRITTEN$ STR:LEN 0 T=
   JWT-GROW-W s" two" JSON:WRITE-RAW drop
   JWT-GROW-W JSON:CLOSE
   v VEC:BYTES s" two" T$=
   v VEC:DELETE ;

: JWT-TEST-GROW-ESCAPE ( -- )
   JWT-GROW-OPEN JWT-ESC-IN$ JSON:WRITE-STRING
   JSON:WRITTEN$ JWT-ESC-WANT$ T$=
   JWT-GROW-W JSON:RESET
   s" é" JSON:WRITE-STRING JSON:WRITTEN$ s\" \"é\"" T$=
   JWT-GROW-DONE ;

: JWT-TEST-GROW-OBJECT ( -- )
   JWT-GROW-OPEN JWT-BUILD-OBJECT
   JSON:WRITTEN$ JWT-EXPECTED-OBJECT$ T$=
   JWT-GROW-DONE ;

: JWT-TEST-GROW-RAW-ALIAS ( -- )
   JWT-GROW-OPEN s" abcdef" JSON:WRITE-RAW drop
   JWT-GROW-W JSON:WRITTEN$ {: a:str :}
   JWT-GROW-W a STR:DATA 1+ 5 >str JSON:WRITE-RAW
   JSON:WRITTEN$ s" abcdefbcdef" T$=
   JWT-GROW-MOVED JWT-GROW-DONE ;

: JWT-TEST-GROW-STRING-ALIAS ( -- )
   JWT-GROW-OPEN s" abcdef" JSON:WRITE-RAW drop
   JWT-GROW-W JSON:WRITTEN$ {: a:str :}
   JWT-GROW-W a STR:DATA 1+ 5 >str JSON:WRITE-STRING
   JSON:WRITTEN$ s\" abcdef\"bcdef\"" T$=
   JWT-GROW-MOVED JWT-GROW-DONE ;

: JWT-TEST-GROW-FIELD-ALIAS ( -- )
   JWT-GROW-OPEN s" abcdef" JSON:WRITE-RAW drop
   JWT-GROW-W JSON:WRITTEN$ {: a:str :}
   JWT-GROW-W a STR:DATA 3 >str a STR:DATA 3 + 3 >str
   JSON:WRITE-FIELD-S
   JSON:WRITTEN$ s\" abcdef\"abc\":\"def\"" T$=
   JWT-GROW-MOVED JWT-GROW-DONE ;

: JWT-TEST-GROW-KEY-ALIAS ( -- )
   JWT-GROW-OPEN s" abcdef" JSON:WRITE-RAW drop
   JWT-GROW-W JSON:WRITTEN$ {: a:str :}
   JWT-GROW-W a JSON:WRITE-KEY JSON:WRITTEN$ s\" abcdef\"abcdef\":" T$=
   JWT-GROW-MOVED JWT-GROW-DONE ;

: JWT-TEST-GROW-ESC-ALIAS ( -- )
   JWT-GROW-OPEN JWT-RUN-IN 7 >str JSON:WRITE-RAW drop
   JWT-GROW-W JSON:WRITTEN$ {: a:str :}
   JWT-GROW-W a JSON:WRITE-STRING JSON:WRITTEN$
   JWT-RUN-KEY-WANT 18 >str T$=
   JWT-GROW-MOVED JWT-GROW-DONE
   JWT-GROW-OPEN JWT-RUN-IN 7 >str JSON:WRITE-RAW drop
   JWT-GROW-W JSON:WRITTEN$ {: key:str :}
   JWT-GROW-W key JSON:WRITE-KEY JSON:WRITTEN$
   JWT-RUN-KEY-WANT 19 >str T$=
   JWT-GROW-MOVED JWT-GROW-DONE ;

: JWT-TEST-GROW-FIELD-RAW-ALIAS ( -- )
   JWT-GROW-OPEN s" abcdef" JSON:WRITE-RAW drop
   JWT-GROW-W JSON:WRITTEN$ {: a:str :}
   JWT-GROW-W a STR:DATA 3 >str a STR:DATA 3 + 3 >str
   JSON:WRITE-FIELD-RAW
   JSON:WRITTEN$ s\" abcdef\"abc\":def" T$=
   JWT-GROW-MOVED JWT-GROW-DONE ;

: JWT-TEST-GROW-LARGE ( -- )
   1024 0 ?do 65 JWT-LARGE-CHUNK i + c! loop
   JWT-GROW-OPEN JSON:WRITE-STRING-START
   1025 0 ?do JWT-LARGE-CHUNK 1024 >str JSON:WRITE-STRING-PART loop
   JSON:WRITE-STRING-END
   JSON:WRITTEN$ {: s:str :}
   s STR:LEN 1025 1024 * 2 + T=
   s STR:DATA c@ [char] " T=
   s STR:DATA 1+ c@ 65 T=
   s STR:DATA s STR:LEN 2 - + c@ 65 T=
   s STR:DATA s STR:LEN 1- + c@ [char] " T=
   JWT-GROW-DONE ;

\ Every ASCII byte value escaped, as a string and as a key, alone and after a
\ prefix in a vector it outgrows: the second output holds the first after its
\ prefix.
$80 constant JWT-EVERY-N

: JWT-EVERY-EMIT ( ^JSON:writer bool -- ^JSON:writer ) {: key:bool :}
   JWT-LARGE-CHUNK JWT-EVERY-N >str
   key if JSON:WRITE-KEY else JSON:WRITE-STRING then ;

: JWT-EVERY ( bool -- ) {: key:bool :}
   JWT-EVERY-N 0 ?do i >U8 JWT-LARGE-CHUNK i + c! loop
   JWT-OPEN-A key JWT-EVERY-EMIT JSON:WRITTEN$ {: f:str :}
   JWT-GROW-OPEN s" pre" JSON:WRITE-RAW key JWT-EVERY-EMIT
   JSON:WRITTEN$ {: g:str :}
   g STR:LEN f STR:LEN 3 + T=
   g STR:DATA 3 >str s" pre" T$=
   g STR:DATA 3 + g STR:LEN 3 - >str f T$=
   JWT-GROW-DONE ;

: JWT-TEST-GROW-EVERY-BYTE ( -- )
   JWT-FALSE JWT-EVERY
   JWT-TRUE JWT-EVERY ;

: JWT-TEST-GROW-ROOM ( -- )
   JWT-GROW-OPEN s" abcdefgh" JSON:WRITE-RAW s" i" JSON:WRITE-RAW
   JSON:WRITTEN$ s" abcdefghi" T$=
   JWT-GROW-OUT @ VEC:CAP 16 T=
   JWT-GROW-DONE ;

\ The output holds "AB" in JWT-PLACE's middle bytes, with "abcdefgh" just
\ below them and "stuvwxyz" just above.
: JWT-PLACE-OPEN ( -- ^JSON:writer )
   s" abcdefgh" STR:DATA JWT-PLACE 8 BYTE-COPY
   s" stuvwxyz" STR:DATA JWT-PLACE 16 + 8 BYTE-COPY
   JWT-PLACER 0 [type] u8 VEC:NEW {: v:^ :}
   v 8 VEC:RESERVE
   v JWT-GROW-OUT !
   0 JWT-MOVES !
   JWT-GROW-W v JSON:OPEN s" AB" JSON:WRITE-RAW ;

\ A span outside the output is read where it lies, though the write moves
\ the output's block: one ending at the block, one starting at its end.
: JWT-TEST-SPAN-BELOW ( -- )
   JWT-PLACE-OPEN JWT-PLACE 8 >str JSON:WRITE-RAW
   JSON:WRITTEN$ s" ABabcdefgh" T$=
   JWT-GROW-MOVED JWT-GROW-DONE ;

: JWT-TEST-SPAN-ABOVE ( -- )
   JWT-PLACE-OPEN JWT-PLACE 16 + 8 >str JSON:WRITE-RAW
   JSON:WRITTEN$ s" ABstuvwxyz" T$=
   JWT-GROW-MOVED JWT-GROW-DONE ;

: JWT-FILL-A ( -- )
   JWT-OPEN-A
   JWT-FILL-N 0 ?do s" a" JSON:WRITE-RAW loop
   drop ;

: JWT-TEST-SELF-RAW ( -- )
   JWT-FILL-A
   JWT-A JSON:WRITTEN$ {: a:str :}
   JWT-A a JSON:WRITE-RAW drop
   JWT-A JSON:WRITTEN$ {: b:str :}
   b STR:LEN JWT-FILL-N 2 * T=
   b STR:DATA c@ 97 T=
   b STR:DATA JWT-FILL-N + c@ 97 T=
   b STR:DATA b STR:LEN 1 - + c@ 97 T= ;

: JWT-TEST-SELF-STRING ( -- )
   JWT-FILL-A
   JWT-A JSON:WRITTEN$ {: a:str :}
   JWT-A a JSON:WRITE-STRING drop
   JWT-A JSON:WRITTEN$ {: b:str :}
   b STR:LEN JWT-FILL-N 2 * 2 + T=
   b STR:DATA c@ 97 T=
   b STR:DATA JWT-FILL-N 1 - + c@ 97 T=
   b STR:DATA JWT-FILL-N + c@ [char] " T=
   b STR:DATA JWT-FILL-N 1+ + c@ 97 T=
   b STR:DATA b STR:LEN 1 - + c@ [char] " T= ;

: JWT-REJECTED-KEEPS$ ( [ -- ] str -- )   \ rejection left the document untouched
   {: want:str :}
   E-JSON-WRITE-CAPACITY TTHROWSQ
   JWT-A JSON:WRITTEN$ want T$= ;

: JWT-U-NEG ( -- )
   JWT-OPEN-A -1 JSON:WRITE-U drop ;

: JWT-TEST-ERRORS ( -- )
   [: JWT-U-NEG ;] E-JSON-WRITE-BYTE TTHROWSQ ;

\ WRITE-INT writes every cell: zero, both ends of the range, and negatives such
\ as JSON-RPC's error codes, each compared with its exact decimal text.
: JWT-INT$ ( n -- str )
   {: v:n :}
   JWT-OPEN-A v JSON:WRITE-INT JSON:WRITTEN$ ;

: JWT-INT= ( n str -- )
   {: v:n s:str :}
   v JWT-INT$ s T$= ;

: JWT-TEST-INT ( -- )
   0 s" 0" JWT-INT=
   7 s" 7" JWT-INT=
   -7 s" -7" JWT-INT=
   -32601 s" -32601" JWT-INT=
   STR:MAX-I64 s" 9223372036854775807" JWT-INT=
   STR:MIN-I64 s" -9223372036854775808" JWT-INT=
   STR:MIN-I64 1+ s" -9223372036854775807" JWT-INT= ;

\ WRITE-U64 reads a cell's 64 bits unsigned: STR:MIN-I64 is 2^63 and -1
\ is 2^64-1.
: JWT-U64= ( n str -- )
   {: v:n s:str :}
   JWT-OPEN-A v JSON:WRITE-U64 JSON:WRITTEN$ s T$= ;

: JWT-TEST-U64 ( -- )
   0 s" 0" JWT-U64=
   STR:MAX-I64 s" 9223372036854775807" JWT-U64=
   STR:MIN-I64 s" 9223372036854775808" JWT-U64=
   -1 s" 18446744073709551615" JWT-U64= ;

: JWT-TEST-FIELD-INT ( -- )
   JWT-OPEN-A JSON:WRITE-OBJECT-START s" code" -32601 JSON:WRITE-FIELD-INT JSON:WRITE-OBJECT-END
   JSON:WRITTEN$ s\" {\"code\":-32601}" T$= ;

\ One scalar of a drawn text, its code point: printable ASCII, a control, a
\ quote or a backslash, DEL, or a scalar of two, three or four UTF-8 bytes.
: JWT-STR-SCALAR ( -- n )
   7 PROP:RND% {: kind:n :}
   kind 0= if 95 PROP:RND% 32 + exit then
   kind 1 = if 32 PROP:RND% exit then
   kind 2 = if 2 PROP:RND% 0= if 34 else 92 then exit then
   kind 3 = if 127 exit then
   kind 4 = if $780 PROP:RND% $80 + exit then
   kind 5 = if $F000 PROP:RND% $800 + dup $D800 >= if $800 + then exit then
   $100000 PROP:RND% $10000 + ;

\ The continuation byte holding bits shift..shift+5 of c.
: JWT-STR-CONT ( n n -- n ) {: c:n shift:n :}
   c shift rshift $3F and $80 or ;

\ Code point c as UTF-8 onto the property's buffer.
: JWT-STR-UTF8+ ( n -- ) {: c:n :}
   c $80 < if c PROP:BUF-C+ exit then
   c $800 < if c 6 rshift $C0 or PROP:BUF-C+  c 0 JWT-STR-CONT PROP:BUF-C+ exit then
   c $10000 < if
      c 12 rshift $E0 or PROP:BUF-C+
   else
      c 18 rshift $F0 or PROP:BUF-C+  c 12 JWT-STR-CONT PROP:BUF-C+
   then
   c 6 JWT-STR-CONT PROP:BUF-C+  c 0 JWT-STR-CONT PROP:BUF-C+ ;

: JWT-STR-PUT ( n -- ) >U8 JWT-STR-WANT @ VEC:PUSH c! ;

: JWT-STR-HEX ( n -- n ) dup 10 < if 48 + else 87 + then ;

\ The letter JSON.stringify escapes c with after a backslash, 0 for none.
: JWT-STR-LETTER ( n -- n ) {: c:n :}
   c 8 = if 98 exit then
   c 9 = if 116 exit then
   c 10 = if 110 exit then
   c 12 = if 102 exit then
   c 13 = if 114 exit then
   c 34 =  c 92 =  or if c exit then
   0 ;

\ What JSON.stringify writes for code point c, raw its UTF-8: a one-letter
\ escape, \u00xx in lowercase for another control, else the bytes themselves.
: JWT-STR-WANT+ ( str n -- ) {: raw:str c:n :}
   c JWT-STR-LETTER {: l:n :}
   l 0<> if 92 JWT-STR-PUT  l JWT-STR-PUT exit then
   c 32 < if
      s" \u00" JWT-STR-WANT @ VEC:APPEND
      c 4 rshift JWT-STR-HEX JWT-STR-PUT  c $F and JWT-STR-HEX JWT-STR-PUT exit
   then
   raw JWT-STR-WANT @ VEC:APPEND ;

\ Draws a text into the property's buffer and what JSON.stringify writes for it
\ into JWT-STR-WANT; JWT-STR-CUTS lists offsets between scalars to split it at.
: JWT-STR-DRAW ( -- )
   PROP:BUF-RESET  JWT-STR-WANT @ 0 VEC:RESIZE  JWT-STR-CUTS @ 0 VEC:RESIZE
   0 begin dup JWT-STR-MAX-N <  16 PROP:MORE?  and while
      PROP:BUF$ STR:LEN {: from:n :}
      3 PROP:RND% 1 = if from JWT-STR-CUTS @ VEC:PUSH ! then
      JWT-STR-SCALAR {: c:n :}
      c JWT-STR-UTF8+
      PROP:BUF$ STR:DATA from +  PROP:BUF$ STR:LEN from -  >str  c JWT-STR-WANT+
      1+
   repeat drop ;

\ Writes bytes from..to of s as a string part; answers to.
: JWT-STR-PART ( ^JSON:writer str n n -- n ) {: w s:str from:n to:n :}
   w  s STR:DATA from +  to from - >str  JSON:WRITE-STRING-PART drop
   to ;

\ The output of the drawn text written as one string, as a key or, for how 2,
\ as parts split at the cuts.
: JWT-STR-WRITE ( n -- str ) {: how:n :}
   JWT-STR-W JWT-STR-OUT @ JSON:OPEN {: w :}
   PROP:BUF$ {: s:str :}
   how 0= if w s JSON:WRITE-STRING JSON:WRITTEN$ exit then
   how 1 = if w JSON:WRITE-OBJECT-START s JSON:WRITE-KEY JSON:WRITTEN$ exit then
   w JSON:WRITE-STRING-START drop
   0 JWT-STR-CUTS @ VEC:COUNT 0 ?do w s rot JWT-STR-CUTS @ i VEC:AT @ JWT-STR-PART loop
   w s rot s STR:LEN JWT-STR-PART drop
   w JSON:WRITE-STRING-END JSON:WRITTEN$ ;

\ A drawn text written as a string, a compact key or parts is what
\ JSON.stringify writes for it, quoted, and for a key after `{` and before `:`.
: JWT-STR-OK? ( -- bool )
   JWT-STR-DRAW
   3 PROP:RND% {: how:n :}
   JWT-STR-EXPECT @ {: e:^ :}
   e 0 VEC:RESIZE
   how 1 = if s" {" e VEC:APPEND then
   s\" \"" e VEC:APPEND  JWT-STR-WANT @ VEC:BYTES e VEC:APPEND  s\" \"" e VEC:APPEND
   how 1 = if s" :" e VEC:APPEND then
   s" how " how PROP:NOTE-N
   how JWT-STR-WRITE  e VEC:BYTES  s" written" PROP:AGREE$ true ;

: JWT-TEST-TEXT ( -- )
   500 JWT-STR-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED JWT-STR-RUN PROP-CONFIG:SEED !
   s" JSON writer text" T-LABEL  JWT-STR-RUN [: JWT-STR-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

\ WRITE-STRING and WRITE-KEY take UTF-8 text: a malformed sequence is E-JSON-WRITE-BYTE and appends
\ nothing.
create JWT-FFFE $FF c, $FE c,
create JWT-LONE-CONT $80 c,
create JWT-TRUNCATED $E2 c, $82 c,
create JWT-OVERLONG $C0 c, $AF c,
create JWT-SURROGATE $ED c, $A0 c, $80 c,

: JWT-OPEN-AB ( -- ^JSON:writer )
   JWT-OPEN-A s" ab" JSON:WRITE-RAW ;

: JWT-BAD-FFFE ( -- )
   JWT-OPEN-AB JWT-FFFE 2 >str JSON:WRITE-STRING drop ;
: JWT-BAD-CONT ( -- )
   JWT-OPEN-AB JWT-LONE-CONT 1 >str JSON:WRITE-STRING drop ;
: JWT-BAD-TRUNCATED ( -- )
   JWT-OPEN-AB JWT-TRUNCATED 2 >str JSON:WRITE-STRING drop ;
: JWT-BAD-OVERLONG ( -- )
   JWT-OPEN-AB JWT-OVERLONG 2 >str JSON:WRITE-STRING drop ;
: JWT-BAD-SURROGATE ( -- )
   JWT-OPEN-AB JWT-SURROGATE 3 >str JSON:WRITE-STRING drop ;
: JWT-BAD-KEY ( -- )
   JWT-OPEN-AB JWT-FFFE 1 >str JSON:WRITE-KEY drop ;

: JWT-BYTE-REJECTED ( [ -- ] -- )
   E-JSON-WRITE-BYTE TTHROWSQ
   JWT-A JSON:WRITTEN$ s" ab" T$= ;

: JWT-TEST-UTF8 ( -- )
   [: JWT-BAD-FFFE ;] JWT-BYTE-REJECTED
   [: JWT-BAD-CONT ;] JWT-BYTE-REJECTED
   [: JWT-BAD-TRUNCATED ;] JWT-BYTE-REJECTED
   [: JWT-BAD-OVERLONG ;] JWT-BYTE-REJECTED
   [: JWT-BAD-SURROGATE ;] JWT-BYTE-REJECTED
   [: JWT-BAD-KEY ;] JWT-BYTE-REJECTED ;

\ é (2 bytes), € (3), 😀 (4), DEL, a quote, a tab, U+FFFF and U+10000: in
\ ASCII mode each scalar above U+007F and DEL is \uXXXX, one above U+FFFF a
\ surrogate pair.
: JWT-WIDE$ ( -- str )
   S\" \xC3\xA9\xE2\x82\xAC\xF0\x9F\x98\x80\x7F\"\t\xEF\xBF\xBF\xF0\x90\x80\x80" ;

: JWT-WIDE-ESC$ ( -- str )
   S\" \\u00e9\\u20ac\\ud83d\\ude00\\u007f\\\"\\t\\uffff\\ud800\\udc00" ;

: JWT-WIDE-WANT$ ( -- str )
   SB-RESET [char] { SB-APPEND-C
   [char] " SB-APPEND-C JWT-WIDE-ESC$ SB-APPEND [char] " SB-APPEND-C
   [char] : SB-APPEND-C
   [char] " SB-APPEND-C JWT-WIDE-ESC$ SB-APPEND [char] " SB-APPEND-C
   [char] } SB-APPEND-C SB$ ;

\ The value goes in two parts, split after é and €.
: JWT-TEST-ASCII ( -- )
   JWT-OPEN-A JWT-TRUE JSON:WRITE-ASCII!
   JSON:WRITE-OBJECT-START JWT-WIDE$ JSON:WRITE-KEY
   JSON:WRITE-STRING-START
   JWT-WIDE$ STR:DATA 5 >str JSON:WRITE-STRING-PART
   JWT-WIDE$ dup STR:DATA 5 + swap STR:LEN 5 - >str
   JSON:WRITE-STRING-PART
   JSON:WRITE-STRING-END JSON:WRITE-OBJECT-END
   JSON:WRITTEN$ JWT-WIDE-WANT$ T$= ;

: JWT-QUOTE$ ( str -- str )
   SB-RESET [char] " SB-APPEND-C SB-APPEND [char] " SB-APPEND-C SB$ ;

: JWT-TEST-ASCII-RESET ( -- )
   JWT-OPEN-A JWT-TRUE JSON:WRITE-ASCII! s" x" JSON:WRITE-STRING
   JSON:RESET JWT-WIDE$ JSON:WRITE-STRING
   JSON:WRITTEN$ JWT-WIDE-ESC$ JWT-QUOTE$ T$=
   JWT-OPEN-A JWT-WIDE$ JSON:WRITE-STRING JSON:WRITTEN$
   S\" \xC3\xA9\xE2\x82\xAC\xF0\x9F\x98\x80\x7F\\\"\\t\xEF\xBF\xBF\xF0\x90\x80\x80" JWT-QUOTE$ T$= ;

\ One nested document: a sub-object, an array of two numbers, an empty object
\ and an empty array. Width 2 breaks after each START and COMMA and closes on
\ its own line, except the empty pair; width 0 makes the same calls compact.
: JWT-NESTED ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" a" JSON:WRITE-KEY JSON:WRITE-OBJECT-START
   s" x" 1 JSON:WRITE-FIELD-U JSON:WRITE-COMMA s" y" JWT-TRUE JSON:WRITE-FIELD-BOOL
   JSON:WRITE-OBJECT-END JSON:WRITE-COMMA
   s" b" JSON:WRITE-KEY JSON:WRITE-ARRAY-START 2 JSON:WRITE-U JSON:WRITE-COMMA 3 JSON:WRITE-U JSON:WRITE-ARRAY-END
   JSON:WRITE-COMMA
   s" c" JSON:WRITE-KEY JSON:WRITE-OBJECT-START JSON:WRITE-OBJECT-END JSON:WRITE-COMMA
   s" d" JSON:WRITE-KEY JSON:WRITE-ARRAY-START JSON:WRITE-ARRAY-END
   JSON:WRITE-OBJECT-END ;

: JWT-INDENTED$ ( -- str )
   s\" {\n  \"a\": {\n    \"x\": 1,\n    \"y\": true\n  },\n  \"b\": [\n    2,\n    3\n  ],\n  \"c\": {},\n  \"d\": []\n}" ;

: JWT-TEST-INDENTED ( -- )
   JWT-OPEN-A 2 JSON:WRITE-INDENT! JWT-NESTED JSON:WRITTEN$ JWT-INDENTED$ T$=
   JWT-GROW-OPEN 2 JSON:WRITE-INDENT! JWT-NESTED JSON:WRITTEN$ JWT-INDENTED$ T$=
   JWT-GROW-DONE ;

\ Opening a writer again makes it compact, whatever width it had.
: JWT-COMPACT$ ( -- str )
   s\" {\"a\":{\"x\":1,\"y\":true},\"b\":[2,3],\"c\":{},\"d\":[]}" ;

: JWT-TEST-COMPACT ( -- )
   JWT-OPEN-A 2 JSON:WRITE-INDENT! drop
   JWT-OPEN-A JWT-NESTED JSON:WRITTEN$ JWT-COMPACT$ T$= ;

\ A string in parts never breaks, even after a part ending in a comma; the
\ COMMA after it puts the number on its own line.
: JWT-TEST-PART-LAYOUT ( -- )
   JWT-OPEN-A 2 JSON:WRITE-INDENT! JSON:WRITE-ARRAY-START
   JSON:WRITE-STRING-START s" a," JSON:WRITE-STRING-PART
   s" b" JSON:WRITE-STRING-PART JSON:WRITE-STRING-END
   JSON:WRITE-COMMA 1 JSON:WRITE-U JSON:WRITE-ARRAY-END
   JSON:WRITTEN$ s\" [\n  \"a,b\",\n  1\n]" T$= ;

\ RESET right after a START keeps the width and forgets the open object
\ and its due break.
: JWT-TEST-INDENT-RESET ( -- )
   JWT-OPEN-A 2 JSON:WRITE-INDENT! JSON:WRITE-OBJECT-START JSON:RESET
   JWT-NESTED JSON:WRITTEN$ JWT-INDENTED$ T$= ;

\ JWT-FENCED: JWT-MOVER with JWT-FENCE one byte past each block.
TYPED-VARIABLE JWT-FENCED ALLOC:allocator
$EE constant JWT-FENCE

: JWT-FENCE-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   HEAP:ALLOCATOR len 1+ ALLOC:BYTES drop {: p:^ :}
   JWT-FENCE p len + c!
   p ;

\ An END with no open container writes only its bracket, at any indent, after
\ bytes that fill the room: MEM-MAX-N times a depth below zero wraps a cell.
: JWT-TEST-END-UNMATCHED ( -- )
   JWT-FENCED BYTE-VIEW
   [: JWT-FENCE-ALLOC ;] [: JWT-MOVE-RESIZE ;] [: JWT-MOVE-FREE ;]
   JWT-FENCED ALLOC:INIT
   JWT-FENCED 8 [type] u8 VEC:NEW {: v:^ :}
   v VEC:CAP 8 T=
   JWT-B v JSON:OPEN 2 JSON:WRITE-INDENT! s" abcdefgh" JSON:WRITE-RAW
   JSON:WRITTEN$ STR:DATA 8 + {: fence:^ :}
   fence c@ JWT-FENCE T=
   JWT-B JSON:WRITE-ARRAY-END JSON:WRITTEN$ s" abcdefgh]" T$=
   JWT-B MEM-MAX-N JSON:WRITE-INDENT! JSON:WRITE-ARRAY-END
   JSON:WRITTEN$ s" abcdefgh]]" T$=
   JWT-B JSON:CLOSE
   v VEC:DELETE ;

: JWT-KEY-BAD ( -- )
   JWT-OPEN-A 2 JSON:WRITE-INDENT! JSON:WRITE-OBJECT-START
   JWT-TRUNCATED 1 >str JSON:WRITE-KEY drop ;
: JWT-TEST-KEY-REJECTED ( -- )
   [: JWT-KEY-BAD ;] E-JSON-WRITE-BYTE TTHROWSQ
   JWT-A JSON:WRITTEN$ s" {" T$=
   JWT-A JSON:WRITE-NULL JSON:WRITTEN$ s\" {\n  null" T$= ;

: JWT-PART-FF ( -- )
   JWT-OPEN-A JSON:WRITE-STRING-START
   JWT-FFFE 1 >str JSON:WRITE-STRING-PART drop ;
: JWT-PART-HALF ( -- )
   JWT-OPEN-A JSON:WRITE-STRING-START
   JWT-TRUNCATED 1 >str JSON:WRITE-STRING-PART drop ;
: JWT-INDENT!-NEG ( -- ) JWT-OPEN-AB -1 JSON:WRITE-INDENT! drop ;
: JWT-BREAK-WRAP ( -- )   \ two levels of MEM-MAX-N spaces overflow a cell
   JWT-OPEN-AB JSON:WRITE-ARRAY-START JSON:WRITE-ARRAY-START MEM-MAX-N JSON:WRITE-INDENT!
   1 JSON:WRITE-U drop ;
: JWT-BREAK-HALF ( -- )   \ one level of MEM-MAX-N spaces exceeds the widest break
   JWT-OPEN-AB MEM-MAX-N JSON:WRITE-INDENT! JSON:WRITE-ARRAY-START
   1 JSON:WRITE-U drop ;
: JWT-TEST-LAYOUT-REJECTIONS ( -- )
   [: JWT-PART-FF ;] E-JSON-WRITE-BYTE TTHROWSQ
   JWT-A JSON:WRITTEN$ s\" \"" T$=
   [: JWT-PART-HALF ;] E-JSON-WRITE-BYTE TTHROWSQ
   JWT-A JSON:WRITTEN$ s\" \"" T$=
   [: JWT-INDENT!-NEG ;] JWT-BYTE-REJECTED
   [: JWT-BREAK-WRAP ;] s" ab[[" JWT-REJECTED-KEEPS$
   [: JWT-BREAK-HALF ;] s" ab[" JWT-REJECTED-KEEPS$ ;


\ WRITE-COMMA before every element, the first included, writes what the same
\ calls without the first comma write.
: JWT-COMMA-ARRAY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-ARRAY-START JSON:WRITE-COMMA 1 JSON:WRITE-U JSON:WRITE-COMMA 2 JSON:WRITE-U
   JSON:WRITE-ARRAY-END ;


: JWT-COMMA-OBJECT ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START JSON:WRITE-COMMA s" a" 1 JSON:WRITE-FIELD-U
   JSON:WRITE-COMMA s" b" 2 JSON:WRITE-FIELD-U JSON:WRITE-OBJECT-END ;


: JWT-TEST-COMMA-FIRST ( -- )
   JWT-OPEN-A JWT-COMMA-ARRAY JSON:WRITTEN$ s" [1,2]" T$=
   JWT-OPEN-A 2 JSON:WRITE-INDENT! JWT-COMMA-ARRAY JSON:WRITTEN$ s\" [\n  1,\n  2\n]" T$=
   JWT-OPEN-A JWT-COMMA-OBJECT JSON:WRITTEN$ s\" {\"a\":1,\"b\":2}" T$=
   JWT-OPEN-A 2 JSON:WRITE-INDENT! JWT-COMMA-OBJECT JSON:WRITTEN$
   s\" {\n  \"a\": 1,\n  \"b\": 2\n}" T$= ;


: JWT-PIECED ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START s" k" JSON:WRITE-KEY JSON:WRITE-STRING-START
   s" a" JSON:WRITE-STRING-PART s" b" JSON:WRITE-STRING-PART JSON:WRITE-STRING-END
   JSON:WRITE-OBJECT-END ;

: JWT-PAIR ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-ARRAY-START 1 JSON:WRITE-U JSON:WRITE-COMMA s" x" JSON:WRITE-STRING JSON:WRITE-ARRAY-END ;


\ A string in pieces inside an object, and a comma before a string value.
: JWT-TEST-LAYOUT-STATES ( -- )
   JWT-OPEN-A JWT-PIECED JSON:WRITTEN$ s\" {\"k\":\"ab\"}" T$=
   JWT-OPEN-A JWT-PAIR JSON:WRITTEN$ s\" [1,\"x\"]" T$=
   JWT-OPEN-A 2 JSON:WRITE-INDENT! JWT-PAIR JSON:WRITTEN$ s\" [\n  1,\n  \"x\"\n]" T$= ;


\ The handle is nominal: a raw cell is not a writer.
: JWT-TEST-CHECKER ( -- )
   s" JWT-OK ( ^JSON:writer -- ^JSON:writer ) JSON:WRITE-OBJECT-START JSON:WRITE-OBJECT-END" JWT-CHECK-ACCEPTS
   s" JWT-OPEN-OK ( ^JSON:writer ^VEC:vector<u8> -- ^JSON:writer ) JSON:OPEN" JWT-CHECK-ACCEPTS
   s" JWT-OPEN-BAD ( ^JSON:writer ^u8 -- ^JSON:writer ) JSON:OPEN" JWT-CHECK-REJECTS
   s" JWT-BAD-CELL ( n ^u8 n -- n ) JSON:WRITE-RAW" JWT-CHECK-REJECTS
   s" JWT-BAD-BUF ( ^u8 ^u8 n -- ^u8 ) JSON:WRITE-RAW" JWT-CHECK-REJECTS ;

: JWT-MAIN ( -- )
   T-RESET
   JWT-MOVER-FILL
   JWT-PLACER-FILL
   JWT-NEW JWT-OUT-A !  JWT-NEW JWT-OUT-B !  JWT-NEW JWT-STR-OUT !
   JWT-NEW JWT-STR-WANT !  JWT-NEW JWT-STR-EXPECT !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW JWT-STR-CUTS !
   JWT-TEST-OBJECT
   JWT-TEST-ARRAY
   JWT-TEST-TWO-WRITERS
   JWT-TEST-RESET
   JWT-TEST-GROW-LIFECYCLE
   JWT-TEST-GROW-ESCAPE
   JWT-TEST-GROW-OBJECT
   JWT-TEST-GROW-RAW-ALIAS
   JWT-TEST-GROW-STRING-ALIAS
   JWT-TEST-GROW-FIELD-ALIAS
   JWT-TEST-GROW-KEY-ALIAS
   JWT-TEST-GROW-ESC-ALIAS
   JWT-TEST-GROW-FIELD-RAW-ALIAS
   JWT-TEST-GROW-LARGE
   JWT-TEST-GROW-EVERY-BYTE
   JWT-TEST-GROW-ROOM
   JWT-TEST-SPAN-BELOW
   JWT-TEST-SPAN-ABOVE
   JWT-TEST-SELF-RAW
   JWT-TEST-SELF-STRING
   JWT-TEST-ERRORS
   JWT-TEST-INT
   JWT-TEST-U64
   JWT-TEST-FIELD-INT
   JWT-TEST-TEXT
   JWT-TEST-UTF8
   JWT-TEST-INDENTED
   JWT-TEST-COMPACT
   JWT-TEST-PART-LAYOUT
   JWT-TEST-INDENT-RESET
   JWT-TEST-END-UNMATCHED
   JWT-TEST-ASCII
   JWT-TEST-ASCII-RESET
   JWT-TEST-KEY-REJECTED
   JWT-TEST-LAYOUT-REJECTIONS
   JWT-TEST-COMMA-FIRST
   JWT-TEST-LAYOUT-STATES
   JWT-TEST-CHECKER
   JWT-OUT-A @ VEC:DELETE  JWT-OUT-B @ VEC:DELETE  JWT-STR-OUT @ VEC:DELETE
   JWT-STR-WANT @ VEC:DELETE  JWT-STR-EXPECT @ VEC:DELETE  JWT-STR-CUTS @ VEC:DELETE
   T-REPORT
   s" json-write-test: ok" type cr ;

JWT-MAIN

false [if] \ off until dot habu-add-the-checks-a49d054d
\ Never opened: keeps the definer's zero image.
TYPED-VARIABLE JWT-FRESH JSON:writer

: JWT-CLOSED-WRITTEN ( -- )
   JWT-NEW {: v:^ :}
   JWT-GROW-W v JSON:OPEN JSON:CLOSE
   v VEC:DELETE
   [: JWT-GROW-W JSON:WRITTEN$ drop ;] E-JSON-WRITE-STATE TTHROWSQ ;

\ A writer CLOSE ran on after the caller deleted the vector stays closed.
: JWT-DISPOSED-CLOSED ( -- )
   JWT-GROW-OPEN s" x" JSON:WRITE-RAW drop
   JWT-GROW-OUT @ VEC:DELETE
   JWT-GROW-W JSON:CLOSE
   JWT-NEW JWT-GROW-OUT !
   [: JWT-GROW-W s" y" JSON:WRITE-RAW drop ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-GROW-W JSON:CLOSE ;] E-JSON-WRITE-STATE TTHROWSQ
   JWT-GROW-OUT @ VEC:DELETE ;

\ A writer that was never opened and one that was closed are both rejected by
\ name; neither reads or writes the caller's bytes.
: JWT-FRESH-RAW ( -- )
   JWT-FRESH s" x" JSON:WRITE-RAW drop ;

: JWT-FRESH-$ ( -- )
   JWT-FRESH JSON:WRITTEN$ drop ;

: JWT-FRESH-FIELD-S ( -- )
   JWT-FRESH s" k" s" v" JSON:WRITE-FIELD-S drop ;

: JWT-FRESH-FIELD-RAW ( -- )
   JWT-FRESH s" k" s" v" JSON:WRITE-FIELD-RAW drop ;

: JWT-CLOSED-RAW ( -- )
   JWT-OPEN-B JSON:CLOSE
   JWT-B s" x" JSON:WRITE-RAW drop ;

: JWT-CLOSED-TWICE ( -- )
   JWT-OPEN-B JSON:CLOSE
   JWT-B JSON:CLOSE ;

: JWT-TEST-STATE ( -- )
   [: JWT-FRESH-RAW ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-FRESH-$ ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-FRESH-FIELD-S ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-FRESH-FIELD-RAW ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-CLOSED-RAW ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-CLOSED-TWICE ;] E-JSON-WRITE-STATE TTHROWSQ
   JWT-OPEN-B s" ok" JSON:WRITE-RAW JSON:WRITTEN$ s" ok" T$= ;

\ RESET right after a START forgets the open object.
: JWT-RESET-END ( -- )
   JWT-OPEN-A 2 JSON:WRITE-INDENT! JSON:WRITE-OBJECT-START JSON:RESET
   JWT-NESTED drop
   [: JWT-A JSON:WRITE-OBJECT-END drop ;] E-JSON-WRITE-STATE TTHROWSQ
   JWT-A JSON:WRITTEN$ JWT-INDENTED$ T$= ;

: JWT-OBJECT-END-TOP ( -- ) JWT-OPEN-AB JSON:WRITE-OBJECT-END drop ;
: JWT-ARRAY-END-TOP ( -- ) JWT-OPEN-AB JSON:WRITE-ARRAY-END drop ;

: JWT-STATE-REJECTED ( [ -- ] -- )
   E-JSON-WRITE-STATE TTHROWSQ
   JWT-A JSON:WRITTEN$ s" ab" T$= ;

: JWT-FRESH-INDENT! ( -- ) JWT-FRESH 2 JSON:WRITE-INDENT! drop ;
: JWT-FRESH-START ( -- ) JWT-FRESH JSON:WRITE-STRING-START drop ;
: JWT-FRESH-PART ( -- ) JWT-FRESH s" x" JSON:WRITE-STRING-PART drop ;
: JWT-FRESH-END ( -- ) JWT-FRESH JSON:WRITE-STRING-END drop ;

: JWT-CLOSED ( -- ^JSON:writer ) JWT-OPEN-B JSON:CLOSE JWT-B ;
: JWT-CLOSED-INDENT! ( -- ) JWT-CLOSED 2 JSON:WRITE-INDENT! drop ;
: JWT-CLOSED-START ( -- ) JWT-CLOSED JSON:WRITE-STRING-START drop ;
: JWT-CLOSED-PART ( -- ) JWT-CLOSED s" x" JSON:WRITE-STRING-PART drop ;
: JWT-CLOSED-END ( -- ) JWT-CLOSED JSON:WRITE-STRING-END drop ;

: JWT-TEST-LAYOUT-CALLS ( -- )
   [: JWT-OBJECT-END-TOP ;] JWT-STATE-REJECTED
   [: JWT-ARRAY-END-TOP ;] JWT-STATE-REJECTED
   [: JWT-FRESH-INDENT! ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-FRESH-START ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-FRESH-PART ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-FRESH-END ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-CLOSED-INDENT! ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-CLOSED-START ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-CLOSED-PART ;] E-JSON-WRITE-STATE TTHROWSQ
   [: JWT-CLOSED-END ;] E-JSON-WRITE-STATE TTHROWSQ ;

: JWT-STATE-KEEPS$ ( [ -- ] str -- )   \ rejection left the document untouched
   {: want:str :}
   E-JSON-WRITE-STATE TTHROWSQ
   JWT-A JSON:WRITTEN$ want T$= ;

: JWT-COMMA-TWICE ( -- )
   JWT-OPEN-A JSON:WRITE-ARRAY-START 1 JSON:WRITE-U
   JSON:WRITE-COMMA JSON:WRITE-COMMA drop ;

: JWT-ARRAY-END-COMMA ( -- )
   JWT-OPEN-A JSON:WRITE-ARRAY-START 1 JSON:WRITE-U
   JSON:WRITE-COMMA JSON:WRITE-ARRAY-END drop ;

: JWT-OBJECT-END-COMMA ( -- )
   JWT-OPEN-A JSON:WRITE-OBJECT-START s" a" 1 JSON:WRITE-FIELD-U
   JSON:WRITE-COMMA JSON:WRITE-OBJECT-END drop ;

\ A writer closed right after a START still rejects a comma.
: JWT-CLOSED-OPEN-COMMA ( -- )
   JWT-OPEN-B JSON:WRITE-ARRAY-START JSON:CLOSE JWT-B JSON:WRITE-COMMA drop ;

: JWT-TEST-COMMA-REJECTIONS ( -- )
   [: JWT-COMMA-TWICE ;] s" [1," JWT-STATE-KEEPS$
   [: JWT-ARRAY-END-COMMA ;] s" [1," JWT-STATE-KEEPS$
   [: JWT-OBJECT-END-COMMA ;] s\" {\"a\":1," JWT-STATE-KEEPS$
   [: JWT-CLOSED-OPEN-COMMA ;] E-JSON-WRITE-STATE TTHROWSQ ;

\ Calls the layout rejects, each on JWT-A; JWT-KEYED$ and JWT-QUOTING$ are
\ what JWT-A holds when the rejected call comes.
: JWT-EMPTY$ ( -- str ) JWT-NAME 0 >str ;
: JWT-KEYED ( -- ^JSON:writer )
   JWT-OPEN-A JSON:WRITE-OBJECT-START s" k" JSON:WRITE-KEY ;
: JWT-KEYED$ ( -- str ) s\" {\"k\":" ;
: JWT-QUOTING ( -- ^JSON:writer )
   JWT-OPEN-A JSON:WRITE-STRING-START s" ab" JSON:WRITE-STRING-PART ;
: JWT-QUOTING$ ( -- str ) s\" \"ab" ;
: JWT-COMMA-FRESH ( -- ) JWT-OPEN-A JSON:WRITE-COMMA drop ;
: JWT-COMMA-RESET ( -- )
   JWT-OPEN-A s" x" JSON:WRITE-RAW JSON:RESET JSON:WRITE-COMMA drop ;
: JWT-COMMA-KEYED ( -- ) JWT-KEYED JSON:WRITE-COMMA drop ;
: JWT-COMMA-QUOTING ( -- ) JWT-QUOTING JSON:WRITE-COMMA drop ;
: JWT-PART-FRESH ( -- ) JWT-OPEN-A s" x" JSON:WRITE-STRING-PART drop ;
: JWT-END-FRESH ( -- ) JWT-OPEN-A JSON:WRITE-STRING-END drop ;
: JWT-PART-VALUED ( -- )
   JWT-OPEN-A 1 JSON:WRITE-U s" x" JSON:WRITE-STRING-PART drop ;
: JWT-END-VALUED ( -- ) JWT-OPEN-A 1 JSON:WRITE-U JSON:WRITE-STRING-END drop ;
: JWT-OBJECT-END-KEYED ( -- ) JWT-KEYED JSON:WRITE-OBJECT-END drop ;
: JWT-NULL-QUOTING ( -- ) JWT-QUOTING JSON:WRITE-NULL drop ;
: JWT-KEY-QUOTING ( -- ) JWT-QUOTING s" k" JSON:WRITE-KEY drop ;

\ A comma, string piece, END or token where JSON takes none is rejected whole.
: JWT-TEST-STATE-KEEPS ( -- )
   [: JWT-COMMA-FRESH ;] JWT-EMPTY$ JWT-STATE-KEEPS$
   [: JWT-COMMA-RESET ;] JWT-EMPTY$ JWT-STATE-KEEPS$
   [: JWT-COMMA-KEYED ;] JWT-KEYED$ JWT-STATE-KEEPS$
   [: JWT-COMMA-QUOTING ;] JWT-QUOTING$ JWT-STATE-KEEPS$
   [: JWT-PART-FRESH ;] JWT-EMPTY$ JWT-STATE-KEEPS$
   [: JWT-END-FRESH ;] JWT-EMPTY$ JWT-STATE-KEEPS$
   [: JWT-PART-VALUED ;] s" 1" JWT-STATE-KEEPS$
   [: JWT-END-VALUED ;] s" 1" JWT-STATE-KEEPS$
   [: JWT-OBJECT-END-KEYED ;] JWT-KEYED$ JWT-STATE-KEEPS$
   [: JWT-NULL-QUOTING ;] JWT-QUOTING$ JWT-STATE-KEEPS$
   [: JWT-KEY-QUOTING ;] JWT-QUOTING$ JWT-STATE-KEEPS$ ;

: JWT-CHECKS-MAIN ( -- )
   T-RESET
   JWT-NEW JWT-OUT-A !  JWT-NEW JWT-OUT-B !
   JWT-CLOSED-WRITTEN
   JWT-DISPOSED-CLOSED
   JWT-TEST-STATE
   JWT-RESET-END
   JWT-TEST-LAYOUT-CALLS
   JWT-TEST-COMMA-REJECTIONS
   JWT-TEST-STATE-KEEPS
   JWT-OUT-A @ VEC:DELETE  JWT-OUT-B @ VEC:DELETE
   T-REPORT ;

JWT-CHECKS-MAIN
[then]

;package
