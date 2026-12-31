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
: CHECK-OBJECTS ( ^VEC:vector<u8> n ^ARENA:arena -- bool )
   {: v:^ pages:n a:^ :}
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
: CHECK-DOCUMENT ( ^ARENA:arena -- bool ) {: a:^ :} a PDF-FIXTURE:DOCUMENT a CHECK-OBJECTS ;
: DOCUMENT? ( -- bool ) ARENA:NEW {: a:^ :} [: a CHECK-DOCUMENT ;] [: a ARENA:RELEASE ;] finally ;
: CHECK-STREAM ( ^ARENA:arena -- bool ) {: a:^ :} a PDF-FIXTURE:STREAM-DOCUMENT a CHECK-OBJECTS ;
: STREAM? ( -- bool ) ARENA:NEW {: a:^ :} [: a CHECK-STREAM ;] [: a ARENA:RELEASE ;] finally ;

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

\ The effective indexed graph agrees with a freshly authored document,
\ not just with a round trip from the reader. The old free object is dead.
: FREED-OBJECT ( ^PDF:index ^CURSOR:cursor -- )
   {: ix:^ c:^ :} ix 4 0 PDF-REFERENCE:MAKE c PDF:OBJECT ;
: PAGE-WIDTH ( ^PDF:index ^CURSOR:cursor -- n )
   {: ix:^ c:^ :} ix 3 0 PDF-REFERENCE:MAKE c PDF:OBJECT
   c s" <<" ASSERT-TOKEN c s" /Type" ASSERT-TOKEN and c s" /Page" ASSERT-TOKEN and 0= if PDF:E-SYNTAX throw then
   c s" /Parent" ASSERT-TOKEN c s" 2" ASSERT-TOKEN and c s" 0" ASSERT-TOKEN and c s" R" ASSERT-TOKEN and 0= if PDF:E-SYNTAX throw then
   c s" /MediaBox" ASSERT-TOKEN c s" [" ASSERT-TOKEN and c s" 0" ASSERT-TOKEN and c s" 0" ASSERT-TOKEN and 0= if PDF:E-SYNTAX throw then
   c PDF:TOKEN drop PDF:UNSIGNED ;
: SHARED-PAGE? ( ^PDF:index ^CURSOR:cursor -- bool )
   {: ix:^ c:^ :}
   ix 6 0 PDF-REFERENCE:MAKE c PDF:OBJECT c s" <<" ASSERT-TOKEN c s" >>" ASSERT-TOKEN and
   ix 5 0 PDF-REFERENCE:MAKE c PDF:OBJECT c s" <<" ASSERT-TOKEN and c s" /Type" ASSERT-TOKEN and c s" /Page" ASSERT-TOKEN and
   ix ix PDF:ROOT c PDF:OBJECT c s" <<" ASSERT-TOKEN and c s" /Type" ASSERT-TOKEN and c s" /Catalog" ASSERT-TOKEN and
   ix 2 0 PDF-REFERENCE:MAKE c PDF:OBJECT c s" <<" ASSERT-TOKEN and c s" /Type" ASSERT-TOKEN and c s" /Pages" ASSERT-TOKEN and
   c s" /Count" ASSERT-TOKEN and c s" 2" ASSERT-TOKEN and c s" /Resources" ASSERT-TOKEN and c s" 6" ASSERT-TOKEN and c s" 0" ASSERT-TOKEN and c s" R" ASSERT-TOKEN and
   c s" /Kids" ASSERT-TOKEN and c s" [" ASSERT-TOKEN and
   c s" 3" ASSERT-TOKEN and c s" 0" ASSERT-TOKEN and c s" R" ASSERT-TOKEN and
   c s" 5" ASSERT-TOKEN and c s" 0" ASSERT-TOKEN and c s" R" ASSERT-TOKEN and c s" ]" ASSERT-TOKEN and ;
: EFFECTIVE? ( ^PDF:index ^CURSOR:cursor n -- bool )
   {: ix:^ c:^ width:n :}
   ix c PAGE-WIDTH width = ix c SHARED-PAGE? and
   ix c [: FREED-OBJECT ;] catch PDF:E-REFERENCE = and ;
: REVISIONS ( ^ARENA:arena -- bool )
   {: a:^ :} a PDF-FIXTURE:REVISED {: appended:^ fresh:^ width:n :}
   appended VEC:BYTES a PDF:INDEX {: ix:^ :}
   fresh VEC:BYTES a PDF:INDEX {: iy:^ :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   ix c width EFFECTIVE? iy c width EFFECTIVE? and ;
: REVISIONS? ( -- bool ) ARENA:NEW {: a:^ :} [: a REVISIONS ;] [: a ARENA:RELEASE ;] finally ;
\ Compare the same intended effective object graph encoded differently.
: LOCATION? ( ^PDF:index -- bool )
   {: ix:^ :} ix 4 0 PDF-REFERENCE:MAKE PDF:LOCATION {: container:n ordinal:n compressed:bool :}
   container 5 = ordinal 0= and compressed and
   ix 3 0 PDF-REFERENCE:MAKE PDF:LOCATION {: offset:n slot:n compressed:bool :}
   offset 0 > slot 0= and compressed 0= and and ;
: HYBRID ( ^ARENA:arena -- bool )
   {: a:^ :} a true PDF-FIXTURE:COMPRESSED-DOCUMENT VEC:BYTES a PDF:INDEX {: hybrid:^ :}
   a false PDF-FIXTURE:COMPRESSED-DOCUMENT VEC:BYTES a PDF:INDEX {: pure:^ :}
   hybrid LOCATION? pure LOCATION? and
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   hybrid 4 0 PDF-REFERENCE:MAKE c PDF:OBJECT
   c s" <<" ASSERT-TOKEN and c s" /Producer" ASSERT-TOKEN and c s" (Habu)" ASSERT-TOKEN and c s" >>" ASSERT-TOKEN and
   c PDF:TOKEN drop STR:LEN 0= and ;
: HYBRID? ( -- bool ) ARENA:NEW {: a:^ :} [: a HYBRID ;] [: a ARENA:RELEASE ;] finally ;
: MULTI ( ^ARENA:arena -- bool )
   {: a:^ :} a PDF-FIXTURE:MULTI-OBJECT-DOCUMENT {: data:^ marker:n :}
   data VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   ix ix PDF:ROOT c PDF:OBJECT c PDF:TOKEN drop {: root:str :}
   root s" <<" STR:= c s" /Type" ASSERT-TOKEN and c s" /Catalog" ASSERT-TOKEN and
   c s" /Pages" ASSERT-TOKEN and c s" 2" ASSERT-TOKEN and c s" 0" ASSERT-TOKEN and c s" R" ASSERT-TOKEN and
   c s" >>" ASSERT-TOKEN and c PDF:TOKEN drop STR:LEN 0= and
   ix 2 0 PDF-REFERENCE:MAKE c PDF:OBJECT
   c s" <<" ASSERT-TOKEN and c s" /Type" ASSERT-TOKEN and c s" /Pages" ASSERT-TOKEN and
   c s" /Count" ASSERT-TOKEN and c s" 1" ASSERT-TOKEN and
   ix 4 0 PDF-REFERENCE:MAKE c PDF:OBJECT
   c s" <<" ASSERT-TOKEN and c s" /Producer" ASSERT-TOKEN and c s" (Habu)" ASSERT-TOKEN and
   c s" /Marker" ASSERT-TOKEN and c PDF:TOKEN drop PDF:UNSIGNED marker = and
   c s" /Note" ASSERT-TOKEN and c PDF:TOKEN drop {: note:str :}
   note STR:LEN marker 17 mod 0= if 40000 else marker 64 mod then 2 + = and
   note STR:DATA c@ 40 = and note STR:DATA note STR:LEN 1- + c@ 41 = and
   c s" >>" ASSERT-TOKEN and c PDF:TOKEN drop STR:LEN 0= and
   a ARENA:MARK {: stable:n :}
   ix ix PDF:ROOT c PDF:OBJECT c PDF:TOKEN drop STR:DATA root STR:DATA = and
   a ARENA:MARK stable = and ;
: MULTI? ( -- bool ) ARENA:NEW {: a:^ :} [: a MULTI ;] [: a ARENA:RELEASE ;] finally ;
: RUN ( -- )
   300 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: DOCUMENT? ;] PROP:CHECK TTRUE
   CONFIG [: TOKENS? ;] PROP:CHECK TTRUE
   CONFIG [: COMPRESSED? ;] PROP:CHECK TTRUE
   CONFIG [: REVISIONS? ;] PROP:CHECK TTRUE
   CONFIG [: STREAM? ;] PROP:CHECK TTRUE
   CONFIG [: HYBRID? ;] PROP:CHECK TTRUE
   CONFIG [: MULTI? ;] PROP:CHECK TTRUE T-REPORT ;
RUN
;package
