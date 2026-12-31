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
: PAGE-VALID? ( ^PDF:page -- bool )
   {: p:^ :}
   p PDF-PAGE:REF @ PDF-REFERENCE:UNMAKE {: id:n gen:n :}
   gen 0= id p PDF-PAGE:ORDINAL @ 2 + = and
   p PDF-PAGE:RESOURCES @ s" << >>" STR:= and
   p PDF-PAGE:MEDIA-BOX @ STR:LEN 0<> and
   p PDF-PAGE:CROP-BOX @ STR:DATA p PDF-PAGE:MEDIA-BOX @ STR:DATA = and ;
: PAGE-COUNT ( ^VEC:vector<u8> n ^ARENA:arena -- bool )
   {: v:^ expected:n a:^ :}
   v VEC:BYTES a PDF:INDEX [: PAGE-VALID? 0= if PDF:E-SYNTAX throw then ;] PDF:PAGES-EACH expected = ;
: TREE ( ^ARENA:arena -- bool )
   {: a:^ :} a PDF-FIXTURE:DOCUMENT a PAGE-COUNT
   a PDF-FIXTURE:STREAM-DOCUMENT a PAGE-COUNT and
   a PDF-FIXTURE:MULTI-OBJECT-DOCUMENT drop 1 a PAGE-COUNT and ;
: TREE? ( -- bool ) ARENA:NEW {: a:^ :} [: a TREE ;] [: a ARENA:RELEASE ;] finally ;
: INHERITED? ( ^PDF:page n ^str -- bool )
   {: p:^ left:n shared:^ :}
   p PDF-PAGE:REF @ PDF-REFERENCE:UNMAKE {: id:n gen:n :}
   p PDF-PAGE:ORDINAL @ {: ordinal:n :}
   gen 0= id ordinal 4 + = and
   ordinal left <= if
      p PDF-PAGE:MEDIA-BOX @ s" [0 0 500 700]" STR:= and
      p PDF-PAGE:CROP-BOX @ STR:DATA p PDF-PAGE:MEDIA-BOX @ STR:DATA = and
      p PDF-PAGE:ROTATE @ s" 0" STR:= and
   else
      p PDF-PAGE:MEDIA-BOX @ s" [0 0 600 800]" STR:= and
      p PDF-PAGE:CROP-BOX @ s" [0 0 400 600]" STR:= and
      p PDF-PAGE:ROTATE @ s" 90" STR:= and
   then
   id 2 mod 0= if p PDF-PAGE:RESOURCES @ s" << >>" STR:= and
   else
      p PDF-PAGE:RESOURCES @ {: resources:str :}
      resources s" << /ProcSet [/PDF] >>" STR:= and
      shared @ STR:LEN 0= if resources shared ! then
      shared @ STR:DATA resources STR:DATA = and
   then
   p PDF-PAGE:CONTENTS @ STR:LEN 0= and ;
: NESTED ( ^ARENA:arena -- bool )
   {: a:^ :} a PDF-FIXTURE:NESTED-DOCUMENT {: v:^ left:n right:n :}
   a ARENA:ALLOCATOR [type] str ALLOC:NEW {: shared:^ :} s" " shared !
   v VEC:BYTES a PDF:INDEX
   [: left shared INHERITED? 0= if PDF:E-SYNTAX throw then ;] PDF:PAGES-EACH left right + = ;
: NESTED? ( -- bool ) ARENA:NEW {: a:^ :} [: a NESTED ;] [: a ARENA:RELEASE ;] finally ;
: IGNORE-PAGES ( ^PDF:index -- ) [: drop ;] PDF:PAGES-EACH drop ;
: DUPLICATE ( ^ARENA:arena -- bool )
   {: a:^ :} a PDF-FIXTURE:NESTED-DOCUMENT 2drop VEC:BYTES {: source:str :}
   source s" [3 0 R 4 0 R]" STR:FIND-SUB MATCH option
      none OF false exit ENDOF
      some OF IDX>N 7 + source STR:DATA + 51 swap c! ENDOF
   ;MATCH
   source a PDF:INDEX [: IGNORE-PAGES ;] catch PDF:E-REFERENCE = ;
: DUPLICATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a DUPLICATE ;] [: a ARENA:RELEASE ;] finally ;
: REVISED-PAGE? ( ^PDF:page -- bool )
   {: p:^ :} p PDF-PAGE:REF @ PDF-REFERENCE:UNMAKE {: id:n gen:n :}
   gen 0= id p PDF-PAGE:ORDINAL @ 2 * 1+ = and
   p PDF-PAGE:RESOURCES @ s" 6 0 R" STR:= and ;
: REVISED-TREE ( ^ARENA:arena -- bool )
   {: a:^ :} a PDF-FIXTURE:REVISED {: appended:^ fresh:^ width:n :}
   appended VEC:BYTES a PDF:INDEX [: REVISED-PAGE? 0= if PDF:E-SYNTAX throw then ;] PDF:PAGES-EACH 2 =
   fresh VEC:BYTES a PDF:INDEX [: REVISED-PAGE? 0= if PDF:E-SYNTAX throw then ;] PDF:PAGES-EACH 2 = and ;
: REVISED-TREE? ( -- bool ) ARENA:NEW {: a:^ :} [: a REVISED-TREE ;] [: a ARENA:RELEASE ;] finally ;
: COUNT-ERROR ( ^ARENA:arena -- bool )
   {: a:^ :} a PDF-FIXTURE:NESTED-DOCUMENT 2drop VEC:BYTES {: source:str :}
   s" /Type /P#61ges /Count " {: marker:str :}
   source marker STR:FIND-SUB MATCH option
      none OF false exit ENDOF
      some OF IDX>N marker STR:LEN + source STR:DATA + {: p:^ :}
         p c@ 57 = if 56 else 57 then p c! ENDOF
   ;MATCH
   source a PDF:INDEX [: IGNORE-PAGES ;] catch PDF:E-SYNTAX = ;
: COUNT-ERROR? ( -- bool ) ARENA:NEW {: a:^ :} [: a COUNT-ERROR ;] [: a ARENA:RELEASE ;] finally ;

: KNOWN-CONTENT ( n ^ARENA:arena -- str )
   {: size:n a:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   size 0= if s" " exit then
   s" %" v VEC:APPEND
   size 0 ?do 32 126 PROP:BETWEEN >U8 v VEC:PUSH c! loop
   S\" \nq Q\n" v VEC:APPEND
   v VEC:BYTES ;
: READ-CONTENT ( ^PDF:index ^PDF:page ^VEC:vector<u8> -- )
   {: ix:^ p:^ read:^ :}
   ix p [: read VEC:APPEND ;] PDF:CONTENTS-EACH read VEC:COUNT <> if PDF:E-SYNTAX throw then ;

: CONTENT-RESULT ( str str n n n ^ARENA:arena -- str )
   {: first:str second:str form:n m1:n m2:n a:^ :}
   first second form m1 m2 a PDF-FIXTURE:CONTENT-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: read:^ :}
   ix [: ix swap read READ-CONTENT ;] PDF:PAGES-EACH 1 <> if PDF:E-SYNTAX throw then
   read VEC:BYTES ;
: CONTENTS ( ^ARENA:arena -- bool )
   {: a:^ :}
   0 17 PROP:BETWEEN {: size:n :}
   size 0= if 33000 else size 19 * then a KNOWN-CONTENT {: first:str :}
   0 500 PROP:BETWEEN a KNOWN-CONTENT {: second:str :}
   0 2 PROP:BETWEEN {: form:n :} form 0<> {: array:bool :}
   first second form 0 7 PROP:BETWEEN 0 7 PROP:BETWEEN a CONTENT-RESULT {: result:str :}
   first STR:LEN array if second STR:LEN + 1+ then result STR:LEN <> if false exit then
   result 0 first STR:LEN STR:SLICE first STR:=
   array if result first STR:LEN 1 STR:SLICE S\" \n" STR:= and
      result first STR:LEN 1+ second STR:LEN STR:SLICE second STR:= and then ;
\ Adjacent member streams divide at lexical token boundaries, but an
\ arbitrary decoder/raw chunk may divide inside the same number.
: BOUNDARIES ( ^ARENA:arena -- bool )
   {: a:^ :} S\" q 20\n40 m 50 60 l S Q" {: expected:str :}
   expected s" " 0 0 0 a CONTENT-RESULT expected STR:=
   s" q 20" s" 40 m 50 60 l S Q" 1 0 3 a CONTENT-RESULT expected STR:= and
   s" q 20" s" 40 m 50 60 l S Q" 2 3 0 a CONTENT-RESULT expected STR:= and
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   16383 0 ?do 32 v VEC:PUSH c! loop s" 20 40 m n" v VEC:APPEND
   v VEC:BYTES {: program:str :}
   program s" " 0 0 0 a CONTENT-RESULT program STR:= and
   program s" " 0 1 0 a CONTENT-RESULT program STR:= and ;
: BOUNDARIES? ( -- bool ) ARENA:NEW {: a:^ :} [: a BOUNDARIES ;] [: a ARENA:RELEASE ;] finally ;
: CONTENTS? ( -- bool ) ARENA:NEW {: a:^ :} [: a CONTENTS ;] [: a ARENA:RELEASE ;] finally ;
: RUN ( -- )
   300 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: DOCUMENT? ;] PROP:CHECK TTRUE
   CONFIG [: TOKENS? ;] PROP:CHECK TTRUE
   CONFIG [: COMPRESSED? ;] PROP:CHECK TTRUE
   CONFIG [: REVISIONS? ;] PROP:CHECK TTRUE
   CONFIG [: STREAM? ;] PROP:CHECK TTRUE
   CONFIG [: HYBRID? ;] PROP:CHECK TTRUE
   CONFIG [: MULTI? ;] PROP:CHECK TTRUE
   CONFIG [: TREE? ;] PROP:CHECK TTRUE
   CONFIG [: NESTED? ;] PROP:CHECK TTRUE
   CONFIG [: DUPLICATE? ;] PROP:CHECK TTRUE
   CONFIG [: REVISED-TREE? ;] PROP:CHECK TTRUE
   CONFIG [: COUNT-ERROR? ;] PROP:CHECK TTRUE
   BOUNDARIES? TTRUE
   CONFIG [: CONTENTS? ;] PROP:CHECK TTRUE T-REPORT ;
RUN
;package
