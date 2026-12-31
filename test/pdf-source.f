require test/pdf-fixture.f
require src/lib/pdf.f
require src/lib/cursor.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/property.f
require src/lib/test/assert.f
require src/lib/zlib.f
require src/lib/span.f

package PDF-TEST
TYPED-VARIABLE CONFIG PROP:config
31 SPAN-BUFFER: CHUNK
: ASSERT-TOKEN ( ^CURSOR:cursor str -- bool ) {: c:^ wanted:str :} c PDF:TOKEN drop wanted STR:= ;
: CHECK-DOCUMENT ( ^ARENA:arena -- bool )
   {: a:^ :} a PDF-FIXTURE:DOCUMENT {: v:^ pages:n :}
   v VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   ix PDF:ROOT PDF-REFERENCE:UNMAKE {: root:n gen:n :}
   root 1 = gen 0= and 0= if false exit then
   ix ix PDF:ROOT c PDF:OBJECT
   c s" <<" ASSERT-TOKEN c s" /Type" ASSERT-TOKEN and c s" /Catalog" ASSERT-TOKEN and 0= if false exit then
   ix 2 0 PDF-REFERENCE:MAKE c PDF:OBJECT
   c s" <<" ASSERT-TOKEN c s" /Type" ASSERT-TOKEN and c s" /Pages" ASSERT-TOKEN and 0= if false exit then
   c s" /Count" ASSERT-TOKEN 0= if false exit then c PDF:TOKEN drop PDF:UNSIGNED pages <> if false exit then
   pages 0 ?do
      ix i 3 + 0 PDF-REFERENCE:MAKE c PDF:OBJECT
      c s" <<" ASSERT-TOKEN c s" /Type" ASSERT-TOKEN and c s" /Page" ASSERT-TOKEN and 0= if false unloop exit then
   loop true ;
: DOCUMENT? ( -- bool ) ARENA:NEW {: a:^ :} [: a CHECK-DOCUMENT ;] [: a ARENA:RELEASE ;] finally ;

: TOKENS ( ^ARENA:arena -- bool )
   {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   S\" % a comment that is not a token\r\n" v VEC:APPEND
   v VEC:COUNT {: at:n :} 40 v VEC:PUSH c!
   1 14 PROP:BETWEEN {: depth:n :}
   depth 0 ?do 40 v VEC:PUSH c! loop
   1 120 PROP:BETWEEN 0 ?do 97 122 PROP:BETWEEN >U8 v VEC:PUSH c! loop
   S\" \\(\\) % / [] <> " v VEC:APPEND
   depth 1+ 0 ?do 41 v VEC:PUSH c! loop
   v VEC:COUNT at - {: len:n :}
   S\"  /N#61me <0123456789abcdef ABCDEF> [ ] << >>\n" v VEC:APPEND
   v VEC:BYTES {: source:str :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   source c CURSOR:INIT c PDF:TOKEN drop {: token:str :}
   token source at len STR:SLICE STR:= token STR:DATA source STR:DATA at + = and
   c s" /N#61me" ASSERT-TOKEN and c s" <0123456789abcdef ABCDEF>" ASSERT-TOKEN and
   c s" [" ASSERT-TOKEN and c s" ]" ASSERT-TOKEN and
   c s" <<" ASSERT-TOKEN and c s" >>" ASSERT-TOKEN and
   c PDF:TOKEN drop STR:LEN 0= and c CURSOR:LEFT 0= and ;
: TOKENS? ( -- bool ) ARENA:NEW {: a:^ :} [: a TOKENS ;] [: a ARENA:RELEASE ;] finally ;

\ Independently known bytes, compressed as an ordinary zlib stream, then
\ consumed in separately generated input/output chunks. No whole output.
: DECODE ( str str ^ZLIB:zstream -- bool )
   {: plain:str packed:str z:^ :}
   0 0 begin {: in:n out:n :}
      packed STR:LEN in - 1 17 PROP:BETWEEN min {: want:n :}
      packed in want STR:SLICE {: part:str :}
      z part CHUNK 1 31 PROP:BETWEEN SPAN:TAKE ZLIB:INFLATE-STEP {: used:n made:n done:bool :}
      out made + plain STR:LEN > if false exit then
      CHUNK made SPAN:TAKE SPAN:$ plain out made STR:SLICE STR:= 0= if false exit then
      done if in used + packed STR:LEN = out made + plain STR:LEN = and exit then
      used made + 0= if false exit then in used + out made +
   again ;
: COMPRESSED ( ^ARENA:arena -- bool )
   {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: plain:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: packed:^ :}
   0 256 PROP:BETWEEN 0 ?do 0 255 PROP:BETWEEN >U8 plain VEC:PUSH c! loop
   plain VEC:BYTES packed ZLIB:DEFLATE-FRAMED
   plain VEC:BYTES packed VEC:BYTES [: DECODE ;] ZLIB:WITH-INFLATE-FRAMED ;
: COMPRESSED? ( -- bool ) ARENA:NEW {: a:^ :} [: a COMPRESSED ;] [: a ARENA:RELEASE ;] finally ;

: RUN ( -- )
   300 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: DOCUMENT? ;] PROP:CHECK TTRUE
   CONFIG [: TOKENS? ;] PROP:CHECK TTRUE
   CONFIG [: COMPRESSED? ;] PROP:CHECK TTRUE T-REPORT ;
RUN
;package
