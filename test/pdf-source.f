require test/lzw-fixture.f
require src/lib/lzw.f
require test/pdf-fixture.f
require src/lib/pdf-encoding.f
require src/lib/glyph-names.f
require src/lib/encoding.f
require src/lib/encoding/data.f
require src/lib/pdf-cmap.f
require src/lib/pdf-sfnt.f
require src/lib/be.f
require src/lib/pdf-font.f
require src/lib/pdf-text.f
require src/lib/pdf-graphics.f
require src/lib/pdf-content.f
require src/lib/pdf.f
require src/lib/cursor.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/property.f
require src/lib/test/assert.f
require src/lib/zlib.f
require src/lib/hex.f
require src/lib/span.f
require src/lib/fmt.f
require src/lib/utf8-scalar.f
require src/lib/font.f
require src/lib/float32.f
require src/lib/fs.f
require src/lib/spool.f
require src/lib/fd.f
require src/lib/os-file.f

package PDF-TEST
TYPED-VARIABLE CONFIG PROP:config
: NAME-SCALAR ( str -- n )
   {: raw:str :} raw STR:LEN 0= if -1 exit then
   raw 0 UTF8:NEXT MATCH UTF8:scalar-step scalar OF drop ENDOF raw-byte OF 2drop -1 ENDOF ;MATCH ;
: NAME-CHECK-IN ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   a ARENA:ALLOCATOR 1 [type] u8 VEC:NEW-N {: raw:^ :}
   s" windows-1252" ENCODING:LABEL MATCH option none OF -1 throw ENDOF some OF ENDOF ;MATCH {: ansi:ENCODING:encoding :}
   3 0 ?do 256 0 ?do
      j 0= if i PDF-ENCODING:STANDARD-NAME else j 1 = if i PDF-ENCODING:MACROMAN-NAME else i PDF-ENCODING:WINANSI-NAME then then {: name:str :}
      out 0 VEC:RESIZE-N
      name STR:LEN 0<> if name out GLYPH-NAMES:APPEND drop then
      out VEC:BYTES NAME-SCALAR {: actual:n :}
      j 0= if
         i PDF-ENCODING:STANDARD
         else j 1 = if i PDF-ENCODING:MACROMAN
         else
            i 32 < if -1 else i 160 = if 32 else i 173 = if 45 else
               i 127 = i 129 = or i 141 = or i 143 = or i 144 = or i 157 = or if $2022 else
                  i >U8 raw 0 VEC:AT c! out 0 VEC:RESIZE-N raw VEC:BYTES ansi out ENCODING:DECODE out VEC:BYTES NAME-SCALAR
               then then then then
         then
      then {: expected:n :}
      actual expected T=
   loop loop ;
: NAME-CHECK ( -- ) ARENA:NEW {: a:^ :} [: a NAME-CHECK-IN ;] [: a ARENA:RELEASE ;] finally
   s" Euro" PDF-ENCODING:MACOS-CODE 219 T= s" apple" PDF-ENCODING:MACOS-CODE 240 T=
   s" currency" PDF-ENCODING:MACOS-CODE -1 T= s" space" PDF-ENCODING:MACOS-CODE 32 T=
   s" guilsinglright" PDF-ENCODING:MACOS-CODE 221 T= ;
31 SPAN-BUFFER: CHUNK
: SFNT16! ( n str n -- ) {: value:n bytes:str at:n :} value bytes STR:DATA at + BE:U16! ;
: SFNT32! ( n str n -- ) {: value:n bytes:str at:n :} value bytes STR:DATA at + BE:U32! ;
: CMAP-RECORD ( n n n str n -- )
   {: platform:n encoding:n offset:n bytes:str at:n :}
   platform bytes at SFNT16! encoding bytes at 2 + SFNT16! offset bytes at 4 + SFNT32! ;
: SFNT-FIXTURE ( n n n ^ARENA:arena -- str )
   {: start:n delta:n gid:n a:^ :}
   a ARENA:ALLOCATOR 428 ALLOC:BYTES >str {: font:str :}
   $10000 font 0 SFNT32! 1 font 4 SFNT16!
   $636D6170 font 12 SFNT32! 28 font 20 SFNT32! 400 font 24 SFNT32!
   font 28 400 STR:SLICE {: cmap:str :} 4 cmap 2 SFNT16!
   3 1 36 cmap 4 CMAP-RECORD 3 0 82 cmap 12 CMAP-RECORD 1 0 98 cmap 20 CMAP-RECORD 3 10 360 cmap 28 CMAP-RECORD
   cmap 36 46 STR:SLICE {: f4:str :}
   4 f4 0 SFNT16! 46 f4 2 SFNT16! 6 f4 6 SFNT16! 4 f4 8 SFNT16! 1 f4 10 SFNT16! 2 f4 12 SFNT16!
   start 2 + f4 14 SFNT16! $102 f4 16 SFNT16! $FFFF f4 18 SFNT16!
   start f4 22 SFNT16! $100 f4 24 SFNT16! $FFFF f4 26 SFNT16!
   delta f4 28 SFNT16! 2 f4 30 SFNT16! 1 f4 32 SFNT16!
   4 f4 36 SFNT16! gid f4 40 SFNT16! 0 f4 42 SFNT16! gid 2 + f4 44 SFNT16!
   cmap 82 16 STR:SLICE {: f6:str :}
   6 f6 0 SFNT16! 16 f6 2 SFNT16! $F041 f6 6 SFNT16! 3 f6 8 SFNT16!
   10 f6 10 SFNT16! 11 f6 12 SFNT16! 12 f6 14 SFNT16!
   cmap 98 262 STR:SLICE {: f0:str :}
   262 f0 2 SFNT16! 99 >U8 f0 STR:DATA 71 + c!
   cmap 360 40 STR:SLICE {: f12:str :}
   12 f12 0 SFNT16! 40 f12 4 SFNT32! 2 f12 12 SFNT32!
   $10000 f12 16 SFNT32! $10002 f12 20 SFNT32! 20 f12 24 SFNT32!
   $10100 f12 28 SFNT32! $10101 f12 32 SFNT32! 50 f12 36 SFNT32!
   font ;
: SFNT-PROPERTY ( ^ARENA:arena -- bool )
   {: a:^ :} 32 240 PROP:BETWEEN {: start:n :} 1 30 PROP:BETWEEN start - {: delta:n :} 1 50 PROP:BETWEEN {: gid:n :}
   start delta gid a SFNT-FIXTURE PDF-SFNT:CMAP {: cmap:str :}
   cmap 3 1 PDF-SFNT:SUBTABLE {: f4:str :}
   start 4 + start 2 - ?do
      f4 i PDF-SFNT:GLYPH i start >= i start 2 + <= and if i delta + else 0 then <> if false unloop exit then
   loop
   f4 $100 PDF-SFNT:GLYPH gid 2 + =
   f4 $101 PDF-SFNT:GLYPH 0= and f4 $102 PDF-SFNT:GLYPH gid 4 + = and
   f4 $103 PDF-SFNT:GLYPH 0= and f4 $FFFF PDF-SFNT:GLYPH 0= and
   cmap 3 0 PDF-SFNT:SUBTABLE $F042 PDF-SFNT:GLYPH 11 = and
   cmap 1 0 PDF-SFNT:SUBTABLE 65 PDF-SFNT:GLYPH 99 = and
   cmap 3 10 PDF-SFNT:SUBTABLE {: f12:str :}
   f12 $10001 PDF-SFNT:GLYPH 21 = and f12 $10003 PDF-SFNT:GLYPH 0= and f12 $10101 PDF-SFNT:GLYPH 51 = and ;
: SFNT? ( -- bool ) ARENA:NEW {: a:^ :} [: a SFNT-PROPERTY ;] [: a ARENA:RELEASE ;] finally ;
: SFNT-BAD ( ^ARENA:arena -- )
   {: a:^ :}
   65 -64 5 a SFNT-FIXTURE {: broken:str :}
   $FFFFFFF0 broken 20 SFNT32!
   [: broken PDF-SFNT:CMAP drop ;] PDF:E-SYNTAX TTHROWSQ
   65 -64 5 a SFNT-FIXTURE PDF-SFNT:CMAP {: invalid:str :}
   65534 invalid 72 SFNT16!
   [: invalid 3 1 PDF-SFNT:SUBTABLE drop ;] PDF:E-SYNTAX TTHROWSQ
   65 -64 5 a SFNT-FIXTURE {: empty:str :} 0 empty 24 SFNT32!
   [: empty PDF-SFNT:CMAP drop ;] PDF:E-SYNTAX TTHROWSQ ;
\ The fixture's last subtable ends the font's bytes, 6 past the length its
\ cmap table states.
: SFNT-SHORT ( ^ARENA:arena -- )
   {: a:^ :}
   65 -64 5 a SFNT-FIXTURE {: font:str :} 394 font 24 SFNT32!
   font PDF-SFNT:CMAP 3 10 PDF-SFNT:SUBTABLE $10101 PDF-SFNT:GLYPH 51 T=
   [: font 0 422 STR:SLICE PDF-SFNT:CMAP 3 10 PDF-SFNT:SUBTABLE drop ;] PDF:E-SYNTAX TTHROWSQ ;
: SFNT-CASES ( -- ) ARENA:NEW {: a:^ :} [: a SFNT-BAD a SFNT-SHORT ;] [: a ARENA:RELEASE ;] finally ;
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
: FREED? ( ^PDF:index ^CURSOR:cursor -- bool )
   {: ix:^ c:^ :} ix 4 0 PDF-REFERENCE:MAKE c PDF:OBJECT c PDF:VALUE s" null" STR:= ;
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
   ix c FREED? and ;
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
   p PDF-PAGE:FIRST @ p PDF-PAGE:ORDINAL @ = and
   p PDF-PAGE:RESOURCES @ s" << >>" STR:= and
   p PDF-PAGE:MEDIA-BOX @ STR:LEN 0<> and
   p PDF-PAGE:CROP-BOX @ STR:DATA p PDF-PAGE:MEDIA-BOX @ STR:DATA = and ;
: PAGE-COUNT ( ^VEC:vector<u8> n ^ARENA:arena -- bool )
   {: v:^ expected:n a:^ :}
   v VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix PDF:DECLARED-PAGES expected = ix [: PAGE-VALID? 0= if PDF:E-SYNTAX throw then ;] PDF:PAGES-EACH expected = and ;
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
: REPEATED-PAGE ( ^PDF:page -- )
   {: p:^ :} p PDF-PAGE:ORDINAL @ case
      1 of p PDF-PAGE:FIRST @ 1 T= endof
      2 of p PDF-PAGE:FIRST @ 2 T= endof
      3 of p PDF-PAGE:FIRST @ 1 T= endof
      4 of p PDF-PAGE:FIRST @ 4 T= endof
      5 of p PDF-PAGE:FIRST @ 2 T= endof
      PDF:E-SYNTAX throw
   endcase ;
: REPEATED ( ^ARENA:arena -- )
   {: a:^ :} 5 a PDF-FIXTURE:REPEATED-DOCUMENT VEC:BYTES a PDF:INDEX
   dup PDF:DECLARED-PAGES 5 T= [: REPEATED-PAGE ;] PDF:PAGES-EACH 5 T=
   $FFFF a PDF-FIXTURE:REPEATED-DOCUMENT VEC:BYTES a PDF:INDEX {: wide:^ :}
   wide PDF:DECLARED-PAGES $FFFF T= wide [: REPEATED-PAGE ;] PDF:PAGES-EACH 5 T= ;
: REVISED-PAGE? ( ^PDF:page -- bool )
   {: p:^ :} p PDF-PAGE:REF @ PDF-REFERENCE:UNMAKE {: id:n gen:n :}
   gen 0= id p PDF-PAGE:ORDINAL @ 2 * 1+ = and
   p PDF-PAGE:RESOURCES @ s" 6 0 R" STR:= and ;
: REVISED-TREE ( ^ARENA:arena -- bool )
   {: a:^ :} a PDF-FIXTURE:REVISED {: appended:^ fresh:^ width:n :}
   appended VEC:BYTES a PDF:INDEX [: REVISED-PAGE? 0= if PDF:E-SYNTAX throw then ;] PDF:PAGES-EACH 2 =
   fresh VEC:BYTES a PDF:INDEX [: REVISED-PAGE? 0= if PDF:E-SYNTAX throw then ;] PDF:PAGES-EACH 2 = and ;
: REVISED-TREE? ( -- bool ) ARENA:NEW {: a:^ :} [: a REVISED-TREE ;] [: a ARENA:RELEASE ;] finally ;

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

STRUCTURE expected-token DERIVE addr
   FIELD text str
   FIELD kind n
;STRUCTURE
: KIND-ID ( PDF:token-kind -- n )
   MATCH PDF:token-kind
      eof of 0 endof word of 1 endof name of 2 endof literal of 3 endof
      hex-string of 4 endof array-open of 5 endof array-close of 6 endof
      dict-open of 7 endof dict-close of 8 endof
   ;MATCH ;
: EXPECT-TOKEN ( str n ^VEC:vector<u8> ^VEC:vector<expected-token> -- )
   {: text:str kind:n bytes:^ wants:^ :}
   wants VEC:PUSH {: want:^ :} text want EXPECTED-TOKEN-TEXT ! kind want EXPECTED-TOKEN-KIND !
   text bytes VEC:APPEND
   0 2 PROP:BETWEEN {: sep:n :}
   sep 0= if s"  " else sep 1 = if S\" \r\n" else S\" % lexical layout\r" then then bytes VEC:APPEND ;
: LITERAL-TOKEN ( ^ARENA:arena -- str )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   1 15 PROP:BETWEEN {: depth:n :}
   depth 0 ?do 40 v VEC:PUSH c! loop
   S\" \\(\\) / % " v VEC:APPEND
   0 200 PROP:BETWEEN 0 ?do 97 122 PROP:BETWEEN >U8 v VEC:PUSH c! loop
   depth 0 ?do 41 v VEC:PUSH c! loop v VEC:BYTES ;
: TOKEN-CHOICE ( ^ARENA:arena -- str n )
   {: a:^ :} 0 9 PROP:BETWEEN {: choice:n :}
   choice 0= if s" 20.125" 1 exit then
   choice 1 = if s" Tf" 1 exit then
   choice 2 = if s" /F#31" 2 exit then
   choice 3 = if a LITERAL-TOKEN 3 exit then
   choice 4 = if s" <Af 01 2>" 4 exit then
   choice 5 = if s" [" 5 exit then
   choice 6 = if s" ]" 6 exit then
   choice 7 = if s" <<" 7 exit then
   choice 8 = if s" >>" 8 exit then
   s" -" 1 ;
: LEX-CHECK ( str PDF:token-kind ^VEC:vector<expected-token> ^n -- )
   {: text:str kind:PDF:token-kind wants:^ at:^ :}
   at @ wants VEC:COUNT >= if PDF:E-SYNTAX throw then
   wants at @ VEC:AT {: expected:^ :}
   text expected EXPECTED-TOKEN-TEXT @ STR:= kind KIND-ID expected EXPECTED-TOKEN-KIND @ = and 0= if PDF:E-SYNTAX throw then
   1 at +! ;
: FRAGMENT-CHECK ( str PDF:token-kind bool ^VEC:vector<expected-token> ^n ^n -- )
   {: part:str kind:PDF:token-kind final:bool wants:^ at:^ off:^ :}
   at @ wants VEC:COUNT >= if PDF:E-SYNTAX throw then
   wants at @ VEC:AT {: expected:^ :} expected EXPECTED-TOKEN-TEXT @ {: want:str :}
   off @ part STR:LEN + want STR:LEN > if PDF:E-SYNTAX throw then
   part want off @ part STR:LEN STR:SLICE STR:= kind KIND-ID expected EXPECTED-TOKEN-KIND @ = and
   0= if PDF:E-SYNTAX throw then
   part STR:LEN off +!
   final if off @ want STR:LEN <> if PDF:E-SYNTAX throw then 0 off ! 1 at +! then ;
: FRAGMENTS ( str ^VEC:vector<expected-token> ^ARENA:arena -- bool )
   {: source:str wants:^ a:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: at:^ :} 0 at !
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: off:^ :} 0 off !
   a PDF:LEXER {: l:^ :}
   0 begin dup source STR:LEN < while {: pos:n :}
      1 31 PROP:BETWEEN source STR:LEN pos - min {: len:n :}
      l source pos len STR:SLICE [: wants at off FRAGMENT-CHECK ;] PDF:FEED-FRAGMENTS pos len +
   repeat drop
   l [: wants at off FRAGMENT-CHECK ;] PDF:FINISH-FRAGMENTS at @ wants VEC:COUNT = off @ 0= and ;
: LEX-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: bytes:^ :}
   a ARENA:ALLOCATOR 0 [type] expected-token VEC:NEW {: wants:^ :}
   10 70 PROP:BETWEEN 0 ?do
      a TOKEN-CHOICE bytes wants EXPECT-TOKEN
   loop
   \ No trailing layout on the final word exercises EOF flushing.
   wants VEC:PUSH {: last:^ :} s" Q" last EXPECTED-TOKEN-TEXT ! 1 last EXPECTED-TOKEN-KIND !
   s" Q" bytes VEC:APPEND bytes VEC:BYTES {: source:str :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: at:^ :} 0 at !
   a PDF:LEXER {: l:^ :}
   0 begin dup source STR:LEN < while {: pos:n :}
      1 31 PROP:BETWEEN source STR:LEN pos - min {: len:n :}
      l source pos len STR:SLICE [: wants at LEX-CHECK ;] PDF:FEED pos len +
   repeat drop
   l [: wants at LEX-CHECK ;] PDF:FINISH at @ wants VEC:COUNT =
   source wants a FRAGMENTS and ;
: LEX-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a LEX-GENERATE ;] [: a ARENA:RELEASE ;] finally ;

: CHECK-NEXT ( str PDF:token-kind ^CURSOR:cursor -- )
   {: text:str kind:PDF:token-kind expected:^ :}
   expected PDF:TOKEN {: want:str wanted:PDF:token-kind :}
   text want STR:= kind KIND-ID wanted KIND-ID = and 0= if PDF:E-SYNTAX throw then ;
: CHECK-SPLIT ( str ^CURSOR:cursor ^ARENA:arena n -- bool )
   {: raw:str expected:^ a:^ split:n :}
   raw expected CURSOR:INIT a PDF:LEXER {: l:^ :}
   [: expected CHECK-NEXT ;] {: sink :}
   l raw 0 split STR:SLICE sink PDF:FEED l s" " sink PDF:FEED
   l raw split raw STR:LEN split - STR:SLICE sink PDF:FEED l sink PDF:FINISH
   expected PDF:TOKEN drop STR:LEN 0= ;
: EVERY-SPLIT ( ^ARENA:arena -- bool )
   {: a:^ :}
   S\" % comment\r<< /A#20B [(-nested (literal) \\(x\\) \\n) <Af 0>] >> 20 Tf" {: raw:str :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: expected:^ :}
   raw STR:LEN 1+ 0 ?do
      a ARENA:MARK {: mark:n :}
      raw expected a i CHECK-SPLIT {: ok:bool :}
      a mark ARENA:CUT ok 0= if false unloop exit then
   loop true ;
: EVERY-SPLIT? ( -- bool ) ARENA:NEW {: a:^ :} [: a EVERY-SPLIT ;] [: a ARENA:RELEASE ;] finally ;
: LEX-LIFETIME ( ^ARENA:arena -- bool )
   {: a:^ :} a PDF:LEXER {: l:^ :}
   \ A partial token is copied once; subsequent same-size tokens reuse it.
   l s" 20" [: 2drop ;] PDF:FEED l s"  " [: 2drop ;] PDF:FEED
   a ARENA:MARK {: before:n :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: calls:^ :} 0 calls !
   a ARENA:MARK {: mark:n :}
   1000 0 ?do
      l s" 20" [: 2drop ;] PDF:FEED
      l s"  " [: drop s" 20" STR:= 0= if PDF:E-SYNTAX throw then 1 calls +! ;] PDF:FEED
      s" q " {: raw:str :}
      l raw [: drop STR:DATA raw STR:DATA <> if PDF:E-SYNTAX throw then 1 calls +! ;] PDF:FEED
   loop
   l [: 2drop ;] PDF:FINISH
   a ARENA:MARK mark = calls @ 2000 = and before mark <= and ;
: LEX-LIFETIME? ( -- bool ) ARENA:NEW {: a:^ :} [: a LEX-LIFETIME ;] [: a ARENA:RELEASE ;] finally ;
: COUNT-FRAGMENT ( str PDF:token-kind bool ^n str n -- )
   {: part:str kind:PDF:token-kind final:bool count:^ want:str tag:n :}
   part want STR:= kind KIND-ID tag = and final 0= and 0= if PDF:E-SYNTAX throw then
   part STR:LEN count +! ;
: FINAL-FRAGMENT ( str PDF:token-kind bool str n -- )
   {: part:str kind:PDF:token-kind final:bool want:str tag:n :}
   part want STR:= kind KIND-ID tag = and final and 0= if PDF:E-SYNTAX throw then ;
: FRAGMENT-LIFETIME ( n bool ^ARENA:arena -- bool )
   {: n:n hex:bool a:^ :}
   a PDF:LEXER {: l:^ :} a ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :} 0 count !
   hex if s" <" 4 else s" (" 3 then {: open:str tag:n :}
   hex if s" Af 01 2" else S\" a\\(b\\) (c)" then {: piece:str :}
   l open [: drop drop drop ;] PDF:FEED-FRAGMENTS
   \ For a split '<', the next fragment resolves the possible dictionary prefix.
   l piece [: drop drop drop ;] PDF:FEED-FRAGMENTS
   a ARENA:MARK {: mark:n :}
   n 0 ?do l piece [: count piece tag COUNT-FRAGMENT ;] PDF:FEED-FRAGMENTS loop
   hex if s" >" else s" )" then {: last:str :}
   l last [: last tag FINAL-FRAGMENT ;] PDF:FEED-FRAGMENTS
   l [: 2drop drop ;] PDF:FINISH-FRAGMENTS
   a ARENA:MARK mark = count @ n piece STR:LEN * = and ;
: FRAGMENT-LIFETIME? ( n bool -- bool )
   {: n:n hex:bool :} ARENA:NEW {: a:^ :}
   [: n hex a FRAGMENT-LIFETIME ;] [: a ARENA:RELEASE ;] finally ;
: CONTENT-FRAGMENTS-CHECK ( ^ARENA:arena -- bool )
   {: a:^ :} s" (abc" s" def) Tj" 2 3 0 a PDF-FIXTURE:CONTENT-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR 0 [type] expected-token VEC:NEW {: wants:^ :}
   wants VEC:PUSH {: w:^ :} S\" (abc\ndef)" w EXPECTED-TOKEN-TEXT ! 3 w EXPECTED-TOKEN-KIND !
   wants VEC:PUSH {: op:^ :} s" Tj" op EXPECTED-TOKEN-TEXT ! 1 op EXPECTED-TOKEN-KIND !
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: at:^ :} 0 at !
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: off:^ :} 0 off !
   ix [: ix swap [: wants at off FRAGMENT-CHECK ;] PDF:CONTENT-FRAGMENTS ;] PDF:PAGES-EACH 1 =
   at @ 2 = and off @ 0= and ;
: CONTENT-FRAGMENTS? ( -- bool ) ARENA:NEW {: a:^ :} [: a CONTENT-FRAGMENTS-CHECK ;] [: a ARENA:RELEASE ;] finally ;
: CONTENT-LEX ( ^ARENA:arena -- bool )
   {: a:^ :} s" q 20" s" 40 m 50 60 l S Q" 2 3 0 a PDF-FIXTURE:CONTENT-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: expected:^ :}
   s" q 20 40 m 50 60 l S Q" expected CURSOR:INIT
   ix [: ix swap [: expected CHECK-NEXT ;] PDF:CONTENT-TOKENS ;] PDF:PAGES-EACH 1 =
   expected PDF:TOKEN drop STR:LEN 0= and ;
: CONTENT-LEX? ( -- bool ) ARENA:NEW {: a:^ :} [: a CONTENT-LEX ;] [: a ARENA:RELEASE ;] finally ;

: OPERANDS-CHECK ( str ^PDF-CONTENT:operands ^CURSOR:cursor ^n -- )
   {: op:str operands:^ expected:^ count:^ :}
   expected PDF:TOKEN {: want:str kind:PDF:token-kind :}
   want op STR:= kind KIND-ID 1 = and 0= if PDF:E-SYNTAX throw then
   expected PDF:TOKEN drop {: raw:str :}
   raw STR:DATA c@ 48 - {: n-ops:n :}
   n-ops operands PDF-CONTENT:OPERANDS# <> if PDF:E-SYNTAX throw then
   n-ops 0 ?do
      expected PDF:TOKEN {: text:str k:PDF:token-kind :}
      operands i PDF-CONTENT:OPERAND {: seen:str got:PDF:token-kind :}
      text seen STR:= k KIND-ID got KIND-ID = and 0= if PDF:E-SYNTAX throw then
   loop 1 count +! ;
STRUCTURE expected-stream OPAQUE DERIVE addr
   FIELD cursor ^CURSOR:cursor
   FIELD text str
   FIELD kind PDF:token-kind
   FIELD offset n
   FIELD count n
;STRUCTURE
: STREAM-CHECK-PIECE ( str PDF:token-kind bool ^expected-stream -- )
   {: part:str kind:PDF:token-kind final:bool check:^ :}
   check EXPECTED-STREAM-OFFSET @ 0= if
      check EXPECTED-STREAM-CURSOR @ PDF:TOKEN check EXPECTED-STREAM-KIND ! check EXPECTED-STREAM-TEXT !
   then
   check EXPECTED-STREAM-TEXT @ {: want:str :} check EXPECTED-STREAM-OFFSET @ {: at:n :}
   at part STR:LEN + want STR:LEN > if PDF:E-SYNTAX throw then
   part want at part STR:LEN STR:SLICE STR:= kind KIND-ID check EXPECTED-STREAM-KIND @ KIND-ID = and
   0= if PDF:E-SYNTAX throw then
   part STR:LEN check EXPECTED-STREAM-OFFSET +!
   final if check EXPECTED-STREAM-OFFSET @ want STR:LEN <> if PDF:E-SYNTAX throw then
      0 check EXPECTED-STREAM-OFFSET ! 1 check EXPECTED-STREAM-COUNT +!
   then ;
: STREAM-CHECK ( str ^PDF-CONTENT:stream ^expected-stream ^n -- )
   {: op:str stream:^ check:^ count:^ :}
   check EXPECTED-STREAM-CURSOR @ {: expected:^ :}
   expected PDF:TOKEN {: want:str kind:PDF:token-kind :}
   want op STR:= kind KIND-ID 1 = and 0= if PDF:E-SYNTAX throw then
   expected PDF:TOKEN drop PDF:UNSIGNED {: n:n :}
   stream PDF-CONTENT:STREAM# n <> if PDF:E-SYNTAX throw then
   0 check EXPECTED-STREAM-OFFSET ! 0 check EXPECTED-STREAM-COUNT !
   stream [: check STREAM-CHECK-PIECE ;] PDF-CONTENT:STREAM-EACH
   check EXPECTED-STREAM-COUNT @ n <> check EXPECTED-STREAM-OFFSET @ 0<> or if PDF:E-SYNTAX throw then
   1 count +! ;
: STREAM-CHECK-DOC ( ^PDF:index str n ^ARENA:arena -- bool )
   {: ix:^ wants:str n-ops:n a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al [type] CURSOR:cursor ALLOC:NEW {: expected:^ :}
   wants expected CURSOR:INIT al [type] expected-stream ALLOC:NEW {: check:^ :}
   expected check EXPECTED-STREAM-CURSOR ! al [type] n ALLOC:NEW {: count:^ :} 0 count !
   ix [: ix swap [: check count STREAM-CHECK ;] PDF-CONTENT:OPERATORS-STREAMED ;] PDF:PAGES-EACH 1 =
   count @ n-ops = and expected PDF:TOKEN drop STR:LEN 0= and ;
: OP-CASE ( n -- str str )
   case
      0 of s" q " s" q 0 " endof
      1 of s" -1.25 +.5 m " s" m 2 -1.25 +.5 " endof
      2 of s" /F1 12 Tf " s" Tf 2 /F1 12 " endof
      3 of s" [(AB) -10 <cD>] TJ " s" TJ 5 [ (AB) -10 <cD> ] " endof
      4 of s" /Span << /A true >> DP " s" DP 5 /Span << /A true >> " endof
      5 of s" Q " s" Q 0 " endof
      s" (x) Tj " s" Tj 1 (x) " rot
   endcase ;
: OPS-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: source:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: wants:^ :}
   1 100 PROP:BETWEEN {: n-ops:n :}
   0 n-ops 1- PROP:BETWEEN {: cut:n :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: cut-pos:^ :} 0 cut-pos !
   n-ops 0 ?do i cut = if source VEC:COUNT cut-pos ! then
      0 6 PROP:BETWEEN OP-CASE wants VEC:APPEND source VEC:APPEND
   loop
   source VEC:BYTES {: body:str :} cut-pos @ {: split:n :}
   body 0 split STR:SLICE body split body STR:LEN split - STR:SLICE
   1 2 PROP:BETWEEN 0 7 PROP:BETWEEN 0 7 PROP:BETWEEN a PDF-FIXTURE:CONTENT-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: expected:^ :}
   wants VEC:BYTES expected CURSOR:INIT
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :} 0 count !
   ix [: ix swap [: expected count OPERANDS-CHECK ;] PDF-CONTENT:OPERATORS-EACH ;] PDF:PAGES-EACH 1 =
   count @ n-ops = and expected PDF:TOKEN drop STR:LEN 0= and
   ix wants VEC:BYTES n-ops a STREAM-CHECK-DOC and ;
: OPS-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a OPS-GENERATE ;] [: a ARENA:RELEASE ;] finally ;
EXPORT PDF-CONTENT:STREAM-PAGE
: STREAM-MARK-DOC ( ^PDF:index str n ^ARENA:arena ^ARENA:arena -- n )
   {: ix:^ wants:str n-ops:n a:^ owner:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al [type] CURSOR:cursor ALLOC:NEW {: expected:^ :}
   wants expected CURSOR:INIT al [type] expected-stream ALLOC:NEW {: check:^ :}
   expected check EXPECTED-STREAM-CURSOR ! al [type] n ALLOC:NEW {: count:^ :} 0 count !
   ix [: ix swap [: check count STREAM-CHECK ;] owner STREAM-PAGE ;] PDF:PAGES-EACH 1 =
   count @ n-ops = and expected PDF:TOKEN drop STR:LEN 0= and 0= if PDF:E-SYNTAX throw then
   owner ARENA:PEAK ;
: STREAM-LARGE ( n ^ARENA:arena ^ARENA:arena -- n )
   {: n:n a:^ owner:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: body:^ :} al VEC:NEW-BYTES {: wants:^ :}
   s" [" body VEC:APPEND
   n 0 ?do s" (A) -10 " body VEC:APPEND loop
   s" (" body VEC:APPEND
   n 0 ?do s" abcdefghijklmnop" body VEC:APPEND loop
   s" ) ] TJ q Q" body VEC:APPEND
   SB-RESET s" TJ " SB-APPEND n 2 * 3 + FMT:SB-INT 32 SB-APPEND-C SB$ wants VEC:APPEND
   body VEC:BYTES 0 body VEC:COUNT 6 - STR:SLICE wants VEC:APPEND
   s"  q 0 Q 0 " wants VEC:APPEND
   body VEC:BYTES s" " 1 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX
   wants VEC:BYTES 3 a owner STREAM-MARK-DOC ;
: STREAM-LARGE-MARK ( n -- n )
   {: n:n :} ARENA:NEW {: a:^ :} ARENA:NEW {: owner:^ :}
   [: n a owner STREAM-LARGE ;] [: owner ARENA:RELEASE a ARENA:RELEASE ;] finally ;
: STREAM-LARGE? ( -- bool ) 4096 STREAM-LARGE-MARK 65536 STREAM-LARGE-MARK = ;
: HEX-DIGIT ( n -- u8 ) dup 10 < if 48 + else 55 + then >U8 ;
: DECODE-CHECK ( str PDF:token-kind str ^ARENA:arena -- bool )
   {: raw:str kind:PDF:token-kind want:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: got:^ :} a PDF-CONTENT:DECODER {: d:^ :}
   kind d PDF-CONTENT:DECODE-START
   0 begin dup raw STR:LEN < while {: at:n :}
      1 31 PROP:BETWEEN raw STR:LEN at - min {: n:n :}
      raw at n STR:SLICE at n + raw STR:LEN = d [: got VEC:APPEND ;] PDF-CONTENT:DECODE-FEED at n +
   repeat drop got VEC:BYTES want STR:= ;
: DECODE-SPLITS ( str PDF:token-kind str ^ARENA:arena -- bool )
   {: raw:str kind:PDF:token-kind want:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: got:^ :} a PDF-CONTENT:DECODER {: d:^ :}
   raw STR:LEN 1 ?do
      got 0 VEC:RESIZE-N kind d PDF-CONTENT:DECODE-START
      raw 0 i STR:SLICE false d [: got VEC:APPEND ;] PDF-CONTENT:DECODE-FEED
      raw i raw STR:LEN i - STR:SLICE true d [: got VEC:APPEND ;] PDF-CONTENT:DECODE-FEED
      got VEC:BYTES want STR:= 0= if false unloop exit then
   loop true ;
: STRINGS-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: raw:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: expected:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: actual:^ :}
   60 raw VEC:PUSH c!
   0 150 PROP:BETWEEN 0 ?do
      0 255 PROP:BETWEEN {: n-byte:n :}
      n-byte >U8 expected VEC:PUSH c!
      n-byte 16 / HEX-DIGIT raw VEC:PUSH c!
      0 1 PROP:BETWEEN 0<> if 32 raw VEC:PUSH c! then
      n-byte 15 and HEX-DIGIT raw VEC:PUSH c!
   loop
   0 1 PROP:BETWEEN 0<> if
      0 15 PROP:BETWEEN {: last:n :}
      last HEX-DIGIT raw VEC:PUSH c! last 16 * >U8 expected VEC:PUSH c!
   then
   62 raw VEC:PUSH c!
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   raw VEC:BYTES c CURSOR:INIT c PDF:TOKEN actual PDF-CONTENT:STRING+
   actual VEC:BYTES expected VEC:BYTES STR:=
   raw VEC:BYTES PDF-TOKEN--KIND:HEX-STRING expected VEC:BYTES a DECODE-CHECK and ;
: STRINGS-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a STRINGS-GENERATE ;] [: a ARENA:RELEASE ;] finally ;

: LITERAL-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: raw:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: expected:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: actual:^ :}
   40 raw VEC:PUSH c!
   0 200 PROP:BETWEEN 0 ?do
      0 255 PROP:BETWEEN {: byte:n :}
      byte >U8 expected VEC:PUSH c!
      92 raw VEC:PUSH c!
      byte 64 / 48 + >U8 raw VEC:PUSH c!
      byte 8 / 7 and 48 + >U8 raw VEC:PUSH c!
      byte 7 and 48 + >U8 raw VEC:PUSH c!
      0 4 PROP:BETWEEN 0= if 92 raw VEC:PUSH c! 13 raw VEC:PUSH c! 10 raw VEC:PUSH c! then
   loop
   41 raw VEC:PUSH c!
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   raw VEC:BYTES c CURSOR:INIT c PDF:TOKEN actual PDF-CONTENT:STRING+
   actual VEC:BYTES expected VEC:BYTES STR:=
   raw VEC:BYTES PDF-TOKEN--KIND:LITERAL expected VEC:BYTES a DECODE-CHECK and ;
: LITERAL-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a LITERAL-GENERATE ;] [: a ARENA:RELEASE ;] finally ;
: LITERAL-FORMS ( ^ARENA:arena -- bool )
   {: a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: actual:^ :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   S\" (a\\n\\r\\t\\b\\f\\(\\)\\\\(x)\r\nZ\rW)" c CURSOR:INIT
   c PDF:TOKEN actual PDF-CONTENT:STRING+
   actual VEC:BYTES S\" a\n\r\t\b\f()\\(x)\nZ\nW" STR:= ;
: LITERAL-FORMS? ( -- bool ) ARENA:NEW {: a:^ :} [: a LITERAL-FORMS ;] [: a ARENA:RELEASE ;] finally ;

: DECODE-LARGE-CHECK ( str ^n str -- )
   {: part:str count:^ want:str :}
   part STR:LEN 8192 > if PDF:E-SYNTAX throw then
   part STR:LEN 0 ?do
      part STR:DATA i + c@ want STR:DATA count @ want STR:LEN mod + c@ <> if PDF:E-SYNTAX throw then
      1 count +!
   loop ;
: DECODE-LARGE ( bool ^ARENA:arena -- bool )
   {: hex:bool a:^ :}
   a PDF-CONTENT:DECODER {: d:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :} 0 count !
   hex if PDF-TOKEN--KIND:HEX-STRING else PDF-TOKEN--KIND:LITERAL then d PDF-CONTENT:DECODE-START
   hex if s" <" s" 4120422043" s" A B C" else s" (" S\" A\\040B\\040C" s" A B C" then
   {: open:str raw:str want:str :}
   open false d [: count want DECODE-LARGE-CHECK ;] PDF-CONTENT:DECODE-FEED
   4096 0 ?do raw false d [: count want DECODE-LARGE-CHECK ;] PDF-CONTENT:DECODE-FEED loop
   a ARENA:MARK {: warm:n :}
   100000 0 ?do raw false d [: count want DECODE-LARGE-CHECK ;] PDF-CONTENT:DECODE-FEED loop
   hex if s" >" else s" )" then true d [: count want DECODE-LARGE-CHECK ;] PDF-CONTENT:DECODE-FEED
   count @ 104096 want STR:LEN * = a ARENA:MARK warm = and ;
: DECODE-BOUND? ( -- bool )
   ARENA:NEW {: a:^ :}
   [: false a DECODE-LARGE true a DECODE-LARGE and ;] [: a ARENA:RELEASE ;] finally ;
: DECODE-FORMS? ( -- bool )
   ARENA:NEW {: a:^ :}
   [: S\" (a\\n\\r\\t\\b\\f\\(\\)\\\\(x)\r\nZ\rW\\1X\\12Y\\377)" PDF-TOKEN--KIND:LITERAL
      S\" a\n\r\t\b\f()\\(x)\nZ\nW\x01X\nY\xff" a DECODE-SPLITS
      s" <Af 01 2>" PDF-TOKEN--KIND:HEX-STRING S\" \xaf\x01\x20" a DECODE-SPLITS and ;]
   [: a ARENA:RELEASE ;] finally ;
: IGNORE-OPERATORS ( ^PDF:index -- )
   {: ix:^ :} ix [: ix swap [: 2drop ;] PDF-CONTENT:OPERATORS-EACH ;] PDF:PAGES-EACH drop ;
: OPS-ERROR ( str n ^ARENA:arena -- bool )
   {: raw:str code:n a:^ :}
   raw s" " 0 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX
   [: IGNORE-OPERATORS ;] catch code = ;
: OPS-ERRORS ( ^ARENA:arena -- bool )
   {: a:^ :}
   s" [1 2 m" PDF:E-SYNTAX a OPS-ERROR
   s" 1 2" PDF:E-SYNTAX a OPS-ERROR and
   s" [>>" PDF:E-SYNTAX a OPS-ERROR and
   s" BI" PDF:E-STREAM-FORM a OPS-ERROR and ;
: OPS-ERRORS? ( -- bool ) ARENA:NEW {: a:^ :} [: a OPS-ERRORS ;] [: a ARENA:RELEASE ;] finally ;

: FONT-ID ( str -- n ) s" /F1" STR:= if 17 else -1 then ;
: NUMBER+ ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} n FMT:INT$ v VEC:APPEND 32 v VEC:PUSH c! ;
: NEAR? ( r r -- bool ) f- fabs 0.000000001 f< ;
: CHECK-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^n n n -- r )
   {: bytes:str g:^ m:PDF-GRAPHICS:matrix at:^ x:n y:n :}
   at @ {: ix:n :} ix 5 >= if PDF:E-SYNTAX throw then
   bytes STR:LEN 1 <> if PDF:E-SYNTAX throw then
   bytes STR:DATA c@ 65 ix + <> if PDF:E-SYNTAX throw then
   g PDF--TEXT-TEXT--STATE:FONT @ 17 <>
   g PDF--TEXT-TEXT--STATE:SIZE @ 10.0 f= 0= or
   g PDF--TEXT-TEXT--STATE:SCALE @ 0.5 f= 0= or
   g PDF--TEXT-TEXT--STATE:RISE @ 1.0 f= 0= or if PDF:E-SYNTAX throw then
   g PDF--TEXT-TEXT--STATE:CHAR-SPACE @ ix 4 = if 1.0 else 2.0 then f= 0= if PDF:E-SYNTAX throw then
   g PDF--TEXT-TEXT--STATE:WORD-SPACE @ ix 4 = if 9.0 else 3.0 then f= 0= if PDF:E-SYNTAX throw then
   g m PDF-TEXT:POSITION {: px:r py:r :}
   g m 2.0 1000 PDF-TEXT:GLYPH-MATRIX 100.0 200.0 PDF-GRAPHICS:POINT {: gx:r gy:r :}
   gx px 3.0 f+ NEAR? 0= gy py 6.0 f+ NEAR? 0= or if PDF:E-SYNTAX throw then
   x 2 * 5 + s>f ix 1 = if 7.0 f+ then ix 2 = if 12.0 f+ then
   px NEAR? 0= if PDF:E-SYNTAX throw then
   y 1+ 3 * -6 + s>f ix 3 = if 12.0 f- then ix 4 = if 24.0 f- then
   py NEAR? 0= if PDF:E-SYNTAX throw then
   1 at +! 5.0 g PDF--TEXT-TEXT--STATE:CHAR-SPACE @ f+ ;
: STREAM-TEXT ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix -- r ] -- )
   [: drop drop 2drop ;] [: 2drop PDF:E-STREAM-FORM throw ;] [: drop ;] PDF-TEXT:PAGE-VISIT-STREAMED ;
: TEXT-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :} -1000 1000 PROP:BETWEEN {: x:n :} -1000 1000 PROP:BETWEEN {: y:n :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: body:^ :}
   s" q 2 0 0 3 5 -6 cm BT /F1 10 Tf 2 Tc 3 Tw 50 Tz 4 TL 1 Ts 1 0 0 1 " body VEC:APPEND
   x body NUMBER+ y body NUMBER+
   s" Tm (A) Tj [<42> 200 (C)] TJ (D) ' " body VEC:APPEND
   body VEC:BYTES S\" 9 1 (E) \" ET Q" 1 2 PROP:BETWEEN 0 7 PROP:BETWEEN 0 7 PROP:BETWEEN a PDF-FIXTURE:CONTENT-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: at:^ :} 0 at !
   ix [: ix swap [: drop FONT-ID ;] [: at x y CHECK-SHOW ;] PDF-TEXT:TEXT-EACH ;] PDF:PAGES-EACH 1 = at @ 5 = and
   0 at ! ix [: ix swap [: drop FONT-ID ;] [: at x y CHECK-SHOW ;] STREAM-TEXT ;] PDF:PAGES-EACH 1 = at @ 5 = and and ;
: TEXT-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a TEXT-GENERATE ;] [: a ARENA:RELEASE ;] finally ;

: TWO-FONTS ( str -- n )
   dup s" /F1" STR:= if drop 17 exit then s" /F2" STR:= if 23 else -1 then ;
: STATE-CHECK ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^n -- r )
   {: bytes:str g:^ m:PDF-GRAPHICS:matrix at:^ :}
   at @ {: ix:n :}
   ix 3 >= if PDF:E-SYNTAX throw then
   bytes STR:LEN 1 <> if PDF:E-SYNTAX throw then
   bytes STR:DATA c@ 65 ix + <> if PDF:E-SYNTAX throw then
   g PDF--TEXT-TEXT--STATE:FONT @ ix 1 = if 23 else 17 then <> if PDF:E-SYNTAX throw then
   g PDF--TEXT-TEXT--STATE:SIZE @ ix 1 = if 7.5 else 10.0 then NEAR? 0= if PDF:E-SYNTAX throw then
   g PDF--TEXT-TEXT--STATE:MODE @ ix 1 = if 3 else 0 then <> if PDF:E-SYNTAX throw then
   g m PDF-TEXT:POSITION {: x:r y:r :}
   ix 1 = if x 6.25 NEAR? y 5.75 NEAR? and else x 2.25 NEAR? y -0.5 NEAR? and then 0= if PDF:E-SYNTAX throw then
   1 at +! 0.0 ;
: TEXT-STATE ( ^ARENA:arena -- bool )
   {: a:^ :}
   s" /F1 10 Tf BT 1 0 0 1 +2.25 -.5 Tm (A) Tj ET q /F2 7.5 Tf 3 Tr 1 0 0 1 4 6.25 cm BT 1 0 0 1 2.25 -.5 Tm (B) Tj ET Q"
   s" BT 1 0 0 1 2.25 -.5 Tm (C) Tj ET" 1 3 6 a PDF-FIXTURE:CONTENT-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: at:^ :} 0 at !
   ix [: ix swap [: drop TWO-FONTS ;] [: at STATE-CHECK ;] PDF-TEXT:TEXT-EACH ;] PDF:PAGES-EACH 1 = at @ 3 = and ;
: TEXT-STATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a TEXT-STATE ;] [: a ARENA:RELEASE ;] finally ;
: IGNORE-TEXT ( ^PDF:index -- )
   {: ix:^ :} ix [: ix swap [: drop FONT-ID ;] [: drop 2drop 0.0 ;] PDF-TEXT:TEXT-EACH ;] PDF:PAGES-EACH drop ;
: TEXT-ERROR ( str n ^ARENA:arena -- bool )
   {: raw:str code:n a:^ :}
   raw s" " 0 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX
   [: IGNORE-TEXT ;] catch code = ;
: TEXT-ERRORS ( ^ARENA:arena -- bool )
   {: a:^ :}
   s" BT (A) Tj ET" PDF:E-SYNTAX a TEXT-ERROR
   s" /F2 10 Tf" PDF:E-REFERENCE a TEXT-ERROR and
   s" /Form Do" PDF:E-REFERENCE a TEXT-ERROR and
   s" /S gs" PDF:E-REFERENCE a TEXT-ERROR and
   s" [0 0] 0 d" PDF:E-SYNTAX a TEXT-ERROR and ;
: TEXT-ERRORS? ( -- bool ) ARENA:NEW {: a:^ :} [: a TEXT-ERRORS ;] [: a ARENA:RELEASE ;] finally ;

\ What the visitors report of a page: shown text, [ and ] for paint flags 8 and
\ 16, I for an image, and . and Q for the check of ET and Q.
: EVENT-PAINT ( ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n ^VEC:vector<u8> -- )
   {: p:^ g:^ m:PDF-GRAPHICS:matrix flags:n out:^ :}
   flags 8 = if s" [" out VEC:APPEND then flags 16 = if s" ]" out VEC:APPEND then ;
: EVENT-CHECK ( str ^VEC:vector<u8> -- )
   {: op:str out:^ :}
   op s" ET" STR:= if s" ." out VEC:APPEND then op s" Q" STR:= if op out VEC:APPEND then ;
: EVENT-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^VEC:vector<u8> -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix out:^ :} raw out VEC:APPEND 5.0 ;
: EVENTS ( ^PDF:index ^PDF:page bool ^VEC:vector<u8> -- )
   {: ix:^ p:^ streamed:bool out:^ :} out 0 VEC:RESIZE-N
   ix p [: drop FONT-ID ;] [: out EVENT-SHOW ;] [: out EVENT-PAINT ;]
   [: 2drop s" I" out VEC:APPEND ;] [: out EVENT-CHECK ;]
   streamed if PDF-TEXT:PAGE-VISIT-STREAMED else PDF-TEXT:PAGE-VISIT-CHECKED then ;
: READS ( str str str ^ARENA:arena -- )
   {: want:str body:str form:str a:^ :}
   body form a PDF-FIXTURE:DRAWN-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   ix [: ix swap false out EVENTS ;] PDF:PAGES-EACH 1 T= out VEC:BYTES want T$=
   ix [: ix swap true out EVENTS ;] PDF:PAGES-EACH 1 T= out VEC:BYTES want T$= ;
: UNBALANCED-IN ( ^ARENA:arena -- )
   {: a:^ :}
   s" [ABC.Q]" s" q BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET" s" " a READS
   s" ABC.Q" s" BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET Q" s" " a READS
   s" ABC." s" BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET 0 0 m" s" " a READS
   s" ABIC." s" BT /F1 10 Tf (AB) Tj /I Do (C) Tj ET" s" " a READS
   s" AB[F.]C." s" BT /F1 10 Tf (AB) Tj /A Do (C) Tj ET" s" BT /F1 10 Tf (F) Tj ET" a READS
   s" [[ABC.Q]Q]" s" q q BT /F1 10 Tf (ABC) Tj" s" " a READS
   \ Form A's own Q and q stay in it.
   s" [[QF.]A.Q]" s" q /A Do BT /F1 10 Tf (A) Tj ET Q" s" Q BT /F1 10 Tf (F) Tj ET" a READS
   s" [[[F.Q]]A.Q]" s" q /A Do BT /F1 10 Tf (A) Tj ET Q" s" q BT /F1 10 Tf (F) Tj 0 0 m" a READS ;
: UNBALANCED ( -- ) ARENA:NEW {: a:^ :} [: a UNBALANCED-IN ;] [: a ARENA:RELEASE ;] finally ;

: CHECK-OP ( str ^n ^n n str -- )
   {: op:str all:^ matched:^ stop:n target:str :}
   1 all +!
   op target STR:= if
      1 matched +! matched @ stop = if PDF:E-STREAM-FORM throw then
   then ;
: CHECKED-RUN ( ^PDF:index ^n ^n ^n n str bool -- )
   {: ix:^ shown:^ all:^ matched:^ stop:n target:str streamed:bool :}
   ix [: ix swap [: drop FONT-ID ;] [: 2drop drop 1 shown +! 0.0 ;]
      [: drop drop 2drop ;] [: 2drop PDF:E-SYNTAX throw ;]
      [: all matched stop target CHECK-OP ;] streamed if PDF-TEXT:PAGE-VISIT-STREAMED else PDF-TEXT:PAGE-VISIT-CHECKED then ;]
   PDF:PAGES-EACH drop ;
: CHECKED-CASE ( ^ARENA:arena -- bool )
   {: a:^ :} 0 32 PROP:BETWEEN {: n:n :}
   a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: body:^ :}
   n 0 ?do s" q Q " body VEC:APPEND loop
   s" BT /F1 10 Tf (A) Tj ET" body VEC:APPEND
   body VEC:BYTES s" " 0 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   al [type] n ALLOC:NEW {: shown:^ :} al [type] n ALLOC:NEW {: all:^ :}
   al [type] n ALLOC:NEW {: matched:^ :}
   0 shown ! 0 all ! 0 matched !
   ix shown all matched -1 s" Tj" false CHECKED-RUN
   shown @ 1 = all @ n 2 * 4 + = and matched @ 1 = and
   0 shown ! 0 all ! 0 matched !
   [: ix shown all matched 1 s" Tj" false CHECKED-RUN ;] catch PDF:E-STREAM-FORM = and
   shown @ 0= and all @ n 2 * 3 + = and matched @ 1 = and
   0 shown ! 0 all ! 0 matched !
   ix shown all matched -1 s" Tj" true CHECKED-RUN
   shown @ 1 = all @ n 2 * 4 + = and matched @ 1 = and and
   0 shown ! 0 all ! 0 matched !
   [: ix shown all matched 1 s" Tj" true CHECKED-RUN ;] catch PDF:E-STREAM-FORM = and
   shown @ 0= and all @ n 2 * 3 + = and matched @ 1 = and ;
: CHECKED? ( -- bool ) ARENA:NEW {: a:^ :} [: a CHECKED-CASE ;] [: a ARENA:RELEASE ;] finally ;
: CHECKED-FORMS ( ^ARENA:arena -- bool )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   1 false a PDF-FIXTURE:FORM-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   al [type] n ALLOC:NEW {: shown:^ :} al [type] n ALLOC:NEW {: all:^ :}
   al [type] n ALLOC:NEW {: matched:^ :}
   0 shown ! 0 all ! 0 matched !
   [: ix shown all matched 2 s" Do" false CHECKED-RUN ;] catch PDF:E-STREAM-FORM =
   shown @ 2 = and matched @ 2 = and
   0 shown ! 0 all ! 0 matched !
   [: ix shown all matched 2 s" Do" true CHECKED-RUN ;] catch PDF:E-STREAM-FORM = and
   shown @ 2 = and matched @ 2 = and ;
: CHECKED-FORMS? ( -- bool ) ARENA:NEW {: a:^ :} [: a CHECKED-FORMS ;] [: a ARENA:RELEASE ;] finally ;

: TAG-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^n -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix seen:^ :}
   raw s" A" STR:= 0= if PDF:E-SYNTAX throw then 1 seen +! 5.0 ;
: TAG-RUN ( ^PDF:index bool ^n ^n -- )
   {: ix:^ streamed:bool shown:^ all:^ :} 0 shown ! 0 all !
   ix [: ix swap [: drop FONT-ID ;] [: shown TAG-SHOW ;]
      [: drop drop 2drop ;] [: 2drop PDF:E-SYNTAX throw ;] [: drop 1 all +! ;]
      streamed if PDF-TEXT:PAGE-VISIT-STREAMED else PDF-TEXT:PAGE-VISIT-CHECKED then ;] PDF:PAGES-EACH drop ;
: TAGGED-STREAM ( ^ARENA:arena -- bool )
   {: a:^ :}
   s" /P << /MCID 0 >> BDC BT /F1 10 Tf (A) Tj ET EMC /Span << /Lang (en) /ActualText <4142> /Properties [1 2 3] >> DP"
   s" " 0 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al [type] n ALLOC:NEW {: shown:^ :} al [type] n ALLOC:NEW {: all:^ :}
   ix false shown all TAG-RUN shown @ 1 = all @ 7 = and
   ix true shown all TAG-RUN shown @ 1 = all @ 7 = and and
   s" [0 0] 0 d" s" " 0 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX {: dash:^ :}
   [: dash false shown all TAG-RUN ;] catch PDF:E-SYNTAX = and
   [: dash true shown all TAG-RUN ;] catch PDF:E-SYNTAX = and ;
: TAGGED-STREAM? ( -- bool ) ARENA:NEW {: a:^ :} [: a TAGGED-STREAM ;] [: a ARENA:RELEASE ;] finally ;
EXPORT PDF-TEXT:TEXT-IN
EXPORT PDF-TEXT:STREAMED-IN
: TEXT-NOOP ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^n -- r )
   {: bytes:str g:^ m:PDF-GRAPHICS:matrix seen:^ :}
   bytes s" a" STR:= 0= if PDF:E-SYNTAX throw then 1 seen +! 5.0 ;
: TEXT-LIFETIME ( n bool ^ARENA:arena ^ARENA:arena -- n )
   {: count:n streamed:bool a:^ work:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: body:^ :}
   s" BT /F1 10 Tf " body VEC:APPEND
   count 0 ?do s" (a) Tj " body VEC:APPEND loop
   s" ET" body VEC:APPEND
   body VEC:BYTES s" " 0 1 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: seen:^ :} 0 seen !
   ix [: ix swap [: drop FONT-ID ;] [: seen TEXT-NOOP ;] streamed if [: drop drop 2drop ;] [: drop 2drop PDF:E-STREAM-FORM throw ;] [: drop ;] false work STREAMED-IN else work TEXT-IN then ;] PDF:PAGES-EACH 1 <> if PDF:E-SYNTAX throw then
   seen @ count <> if PDF:E-SYNTAX throw then work ARENA:PEAK ;
: TEXT-LIFE-MARK ( n bool -- n )
   {: n:n streamed:bool :} ARENA:NEW {: a:^ :} ARENA:NEW {: work:^ :}
   [: n streamed a work TEXT-LIFETIME ;] [: work ARENA:RELEASE a ARENA:RELEASE ;] finally ;
: TEXT-LIFETIME? ( -- bool )
   100 false TEXT-LIFE-MARK dup 65536 <= swap 10000 false TEXT-LIFE-MARK = and
   100 true TEXT-LIFE-MARK 10000 true TEXT-LIFE-MARK = and ;
EXPORT PDF-TEXT:NEW
EXPORT PDF-TEXT:DASH-VALUES
EXPORT PDF-TEXT:DASH-SET
EXPORT PDF-TEXT:SAVE
EXPORT PDF-TEXT:RESTORE
EXPORT PDF-TEXT:PAGE-STATE-DASH-ARENA
EXPORT PDF-TEXT:PAGE-STATE-GRAPHICS
: DASH-PROBE ( ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- )
   {: path:^ style:^ matrix:PDF-GRAPHICS:matrix flags:n :}
   flags 1 T= style PDF--GRAPHICS-STYLE:PHASE @ -1.0 f= TTRUE
   style PDF--GRAPHICS-STYLE:DASH @ {: d:^ :}
   d VEC:COUNT 2 T= d 0 VEC:AT @ 2.0 f= TTRUE d 1 VEC:AT @ 3.0 f= TTRUE ;
: DASH-PARSE ( ^ARENA:arena -- )
   {: a:^ :}
   s" [2 3] -1 d 0 0 m 10 10 l S" s" " 0 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap [: drop FONT-ID ;] [: 2drop drop 0.0 ;] ['] DASH-PROBE
      [: 2drop PDF:E-SYNTAX throw ;] [: drop ;] PDF-TEXT:PAGE-VISIT-CHECKED ;] PDF:PAGES-EACH 1 T=
   ix [: ix swap [: drop FONT-ID ;] [: 2drop drop 0.0 ;] ['] DASH-PROBE
      [: 2drop PDF:E-SYNTAX throw ;] [: drop ;] PDF-TEXT:PAGE-VISIT-STREAMED ;] PDF:PAGES-EACH 1 T= ;
: DASH-MEMORY-IN ( ^ARENA:arena -- )
   {: a:^ :}
   NULL-PTR s" " NULL-PTR NULL-PTR a a NEW {: s:^ :}
   s DASH-VALUES {: initial:^ :} 32 0 ?do 2.0 initial VEC:PUSH ! loop initial 1.0 s DASH-SET
   s PAGE-STATE-DASH-ARENA @ ARENA:PEAK {: peak:n :}
   1000 0 ?do
      s DASH-VALUES {: values:^ :} 32 0 ?do 2.0 values VEC:PUSH ! loop values 1.0 s DASH-SET
   loop
   s PAGE-STATE-DASH-ARENA @ ARENA:PEAK peak T=
   s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT PDF--GRAPHICS-STYLE:DASH @ {: parent:^ :}
   s SAVE
   s DASH-VALUES {: child:^ :} 3.0 child VEC:PUSH ! child 0.0 s DASH-SET
   s 0 RESTORE
   s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT PDF--GRAPHICS-STYLE:DASH @ parent = TTRUE
   parent VEC:COUNT 32 T= parent 0 VEC:AT @ 2.0 f= TTRUE
   s" active dash arena peak bytes: " type peak . cr ;
: DASH-MEMORY ( -- ) ARENA:NEW {: a:^ :} [: a DASH-PARSE a DASH-MEMORY-IN ;] [: a ARENA:RELEASE ;] finally ;
: CMAP-FORMS ( ^ARENA:arena -- bool )
   {: a:^ :}
   s" 2 begincodespacerange <00> <7F> <8100> <81FF> endcodespacerange 3 beginbfchar <01> <0041> <02> <00660069> <03> <D83DDE00> endbfchar 3 beginbfrange <10> <1F> <0061> <20> <22> [<0042> <0043> <0044>] <8100> <8103> <03FF> endbfrange" a PDF-CMAP:PARSE {: m:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: in:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   1 in VEC:PUSH c! 2 in VEC:PUSH c! 5 in VEC:PUSH c! 3 in VEC:PUSH c!
   16 in VEC:PUSH c! 31 in VEC:PUSH c! 32 in VEC:PUSH c! 34 in VEC:PUSH c!
   $81 in VEC:PUSH c! 1 in VEC:PUSH c!
   in VEC:BYTES {: raw:str :}
   0 begin dup raw STR:LEN < while m raw rot out PDF-CMAP:NEXT repeat drop
   out VEC:BYTES s" Afi😀apBDЀ" STR:= ;
: CMAP-FORMS? ( -- bool ) ARENA:NEW {: a:^ :} [: a CMAP-FORMS ;] [: a ARENA:RELEASE ;] finally ;
: HEX+ ( n ^VEC:vector<u8> -- )
   {: v:n out:^ :} v 16 / HEX-DIGIT out VEC:PUSH c! v 15 and HEX-DIGIT out VEC:PUSH c! ;
: CMAP-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: raw:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: in:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: expected:^ :}
   0 32 PROP:BETWEEN {: lo:n :} 1 63 PROP:BETWEEN {: len:n :}
   0 12000 PROP:BETWEEN {: base:n :}
   s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfrange <" raw VEC:APPEND
   lo raw HEX+ s" ><" raw VEC:APPEND lo len + raw HEX+ s" ><" raw VEC:APPEND
   base 256 / raw HEX+ base 255 and raw HEX+ s" > endbfrange" raw VEC:APPEND
   0 1 PROP:BETWEEN 0= if raw VEC:BYTES a PDF-CMAP:PARSE
   else raw VEC:BYTES s" " 0 0 7 PROP:BETWEEN 0 a PDF-FIXTURE:CONTENT-DOCUMENT
      VEC:BYTES a PDF:INDEX 4 0 PDF-REFERENCE:MAKE a PDF-CMAP:READ then {: m:^ :}
   1 80 PROP:BETWEEN 0 ?do
      0 len PROP:BETWEEN {: off:n :} lo off + >U8 in VEC:PUSH c!
      base off + expected UTF8:APPEND-SCALAR
   loop
   in VEC:BYTES {: codes:str :} 0 begin dup codes STR:LEN < while m codes rot out PDF-CMAP:NEXT repeat drop
   out VEC:BYTES expected VEC:BYTES STR:= ;
: CMAP-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a CMAP-GENERATE ;] [: a ARENA:RELEASE ;] finally ;

: GLYPH-CHECK ( str n r r r ^VEC:vector<u8> -- )
   {: text:str code:n offset:r width:r advance:r out:^ :}
   code 65 < code 67 > or if PDF:E-SYNTAX throw then
   code 60 - s>f width NEAR? 0= width 0.5 f+ advance NEAR? 0= or if PDF:E-SYNTAX throw then
   offset code 66 = if 5.5 else 0.0 then NEAR? 0= if PDF:E-SYNTAX throw then
   text out VEC:APPEND ;
: FONT-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> ^n -- r )
   {: raw:str g:^ matrix:PDF-GRAPHICS:matrix f:^ out:^ count:^ :}
   g matrix PDF-TEXT:POSITION {: x:r y:r :}
   count @ 0= if 1.0 else 13.0 then x NEAR? 0= y 2.0 NEAR? 0= or if PDF:E-SYNTAX throw then
   f g PDF--TEXT-TEXT--STATE:FONT @ PDF-FONT:METRICS {: name:str ascent:r descent:r declared:bool :}
   name s" /Helvetica" PDF:NAME= 0= declared or if PDF:E-SYNTAX throw then
   1 count +! raw g f [: out GLYPH-CHECK ;] PDF-FONT:GLYPHS-EACH ;
: FONT-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^VEC:vector<u8> ^n -- )
   {: ix:^ page:^ a:^ out:^ count:^ :}
   ix page a PDF-FONT:OPEN {: f:^ :}
   ix page [: f PDF-FONT:RESOLVE ;] [: f out count FONT-SHOW ;] PDF-TEXT:TEXT-EACH ;
: FONT-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :} 0 1 PROP:BETWEEN 0<> {: mapped:bool :}
   s" BT /F1 10 Tf 0.5 Tc 1 0 0 1 1 2 Tm (AB) Tj <43> Tj ET"
   mapped if s" 1 begincodespacerange <00><FF> endcodespacerange 3 beginbfchar <41><0041> <42><00660069> <43><D83DDE00> endbfchar" else s" " then
   0 7 PROP:BETWEEN 0 1 PROP:BETWEEN a PDF-FIXTURE:FONT-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :} 0 count !
   ix [: ix swap a text count FONT-PAGE ;] PDF:PAGES-EACH 1 = count @ 2 = and
   text VEC:BYTES mapped if s" Afi😀" else s" ABC" then STR:= and ;
: FONT-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a FONT-GENERATE ;] [: a ARENA:RELEASE ;] finally ;

\ The texts a damaged ToUnicode CMap gives some codes, each ended by a slash.
: LEFT= ( str str str ^ARENA:arena -- )
   {: raw:str codes:str expected:str a:^ :}
   raw a PDF-CMAP:PARSE {: m:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   codes STR:LEN 0 ?do m 1 codes STR:DATA i + c@ out PDF-CMAP:APPEND-CODE s" /" out VEC:APPEND loop
   out VEC:BYTES expected T$= ;
: DAMAGED-CMAPS ( ^ARENA:arena -- )
   {: a:^ :} s" a damaged ToUnicode" T-LABEL
   s" 1 beginbfchar <41> <0041> endbfchar" s" AB" s" A//" a LEFT=
   s" beginbfchar <41> <0041> <42> <0042>" s" AB" s" A/B/" a LEFT=
   s" 9 beginbfchar <41> <0041> endbfchar 1 beginbfrange <42> <43> <0042> endbfrange" s" ABC" s" A/B/C/" a LEFT=
   s" 1 beginbfrange <41><44> [<0058> /gone <0059>] endbfrange" s" ABCD" s" X//Y//" a LEFT=
   s" 1 beginbfrange <41><42> [<0058> <0059> <005A>] <43> <43> <0043> endbfrange" s" ABC" s" X/Y/C/" a LEFT=
   s" 3 beginbfchar <41> <D800> <42> <004200> <43> <> <44> /D <4142434445> <0045> <46> <0046> endbfchar" s" ABCDEF" s" /////F/" a LEFT=
   s" 2 beginbfrange <42> <41> <0058> <43> <0044> <0059> <45> <45> <0045> endbfrange" s" ABCDE" s" ////E/" a LEFT=
   s" 2 beginbfchar <41> <0041> <42> [<0043> <0044>] <45> <0045> endbfchar 1 beginbfchar <46> <0046> endbfchar" s" ABCDEF" s" A/////F/" a LEFT=
   s" 2 beginbfchar <41> <58> <42> <000059> endbfchar" s" AB" s" X//" a LEFT=
   s" 1 beginbfchar <41> <0041> endbfchar 1 beginbfchar <42> <00#" s" AB" s" A//" a LEFT=
   s" 1 begincodespacerange <00> <FFFF> endcodespacerange 1 begincidrange <41> <42> 7 endcidrange 1 beginbfchar <43> <0043> endbfchar" s" AC" s" /C/" a LEFT= ;
: CMAP-ERROR ( str n ^ARENA:arena -- bool )
   {: raw:str code:n a:^ :} raw a [: PDF-CMAP:PARSE drop ;] catch code = ;
: CMAP-ERRORS ( ^ARENA:arena -- bool )
   {: a:^ :} [: a DAMAGED-CMAPS ;] T-CASE
   s" /Other usecmap" PDF:E-STREAM-FORM a CMAP-ERROR ;
: CMAP-ERRORS? ( -- bool ) ARENA:NEW {: a:^ :} [: a CMAP-ERRORS ;] [: a ARENA:RELEASE ;] finally ;
: ANSI-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix f:^ text:^ :} raw g f text PDF-FONT:SHOW+ ;
 : ANSI-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^VEC:vector<u8> -- )
   {: ix:^ page:^ a:^ text:^ :} ix page a PDF-FONT:OPEN {: f:^ :}
   ix page [: f PDF-FONT:RESOLVE ;] [: f text ANSI-SHOW ;] PDF-TEXT:TEXT-EACH ;
: ANSI-SOURCE ( ^ARENA:arena -- bool )
   {: a:^ :}
   s" BT /F1 10 Tf <A0AD8180> Tj ET" s" " 3 1 a PDF-FIXTURE:FONT-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   ix [: ix swap a text ANSI-PAGE ;] PDF:PAGES-EACH 1 =
   text VEC:BYTES s"  -•€" STR:= and ;
: ANSI-SOURCE? ( -- bool ) ARENA:NEW {: a:^ :} [: a ANSI-SOURCE ;] [: a ARENA:RELEASE ;] finally ;

: CID-GLYPH-CHECK ( str n r r r ^VEC:vector<u8> -- )
   {: raw:str code:n offset:r width:r advance:r out:^ :}
   code case
      1 of 0.0 5.0 endof 2 of 5.5 6.0 endof 10 of 12.0 7.0 endof
      32 of 19.5 9.0 endof 12 of 0.0 7.0 endof PDF:E-SYNTAX throw
   endcase {: want-offset:r want-width:r :}
   offset want-offset NEAR? 0= width want-width NEAR? 0= or advance want-width 0.5 f+ NEAR? 0= or if PDF:E-SYNTAX throw then
   raw out VEC:APPEND ;
: CID-SHOW-CHECK ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> ^n -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix f:^ out:^ count:^ :}
   g m PDF-TEXT:POSITION {: x:r y:r :}
   count @ 0= if 1.0 else 30.0 then x NEAR? 0= y 2.0 NEAR? 0= or if PDF:E-SYNTAX throw then
   1 count +! raw g f [: out CID-GLYPH-CHECK ;] PDF-FONT:GLYPHS-EACH ;
: CID-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^VEC:vector<u8> ^n -- )
   {: ix:^ page:^ a:^ out:^ count:^ :}
   ix page a PDF-FONT:OPEN {: f:^ :}
   ix page [: f PDF-FONT:RESOLVE ;] [: f out count CID-SHOW-CHECK ;] PDF-TEXT:TEXT-EACH ;
: CID-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :}
   s" BT /F1 10 Tf 0.5 Tc 100 Tw 1 0 0 1 1 2 Tm <00010002000A0020> Tj <000C> Tj ET"
   s" 1 begincodespacerange <0000><FFFF> endcodespacerange 1 beginbfchar <0020><0020> endbfchar 2 beginbfrange <0001><0002><0041> <000A><000C> [<0043><0044><D83DDE00>] endbfrange"
   0 7 PROP:BETWEEN 0 1 PROP:BETWEEN a PDF-FIXTURE:CID-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :} 0 count !
   ix [: ix swap a text count CID-PAGE ;] PDF:PAGES-EACH 1 = count @ 2 = and
   text VEC:BYTES s" ABC 😀" STR:= and ;
: CID-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a CID-GENERATE ;] [: a ARENA:RELEASE ;] finally ;

: CID-LARGE-GLYPH ( str n r r r ^n -- )
   {: raw:str code:n offset:r width:r advance:r within:^ :}
   within @ {: at:n :}
   at 2 mod 0= if code 1 = raw s" A" STR:= and 5.0 else code 12 = raw s" 😀" STR:= and 7.0 then
   {: valid:bool want-width:r :}
   valid width want-width NEAR? and advance want-width NEAR? and
   offset at 2 / 12 * at 2 mod 5 * + s>f NEAR? and 0= if PDF:E-SYNTAX throw then
   1 within +! ;
: CID-LARGE-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^n ^n n -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix f:^ pairs:^ within:^ first:n :}
   raw STR:LEN dup 8192 > swap 4 mod 0<> or if PDF:E-SYNTAX throw then
   g m PDF-TEXT:POSITION {: x:r y:r :}
   pairs @ {: done:n :}
   done first < if done 12 * else first 12 * done first - 13 * + then s>f
   x NEAR? y 0.0 NEAR? and 0= if PDF:E-SYNTAX throw then
   0 within !
   raw g f [: within CID-LARGE-GLYPH ;] PDF-FONT:GLYPHS-EACH
   within @ raw STR:LEN 2 / <> if PDF:E-SYNTAX throw then
   raw STR:LEN 4 / pairs +! ;
: CID-LARGE-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^n ^n n -- )
   {: ix:^ page:^ a:^ pairs:^ within:^ first:n :}
   ix page a PDF-FONT:OPEN {: f:^ :}
   [: ix page [: f PDF-FONT:RESOLVE ;] [: f pairs within first CID-LARGE-SHOW ;] STREAM-TEXT ;]
   [: f PDF-FONT:CLOSE ;] finally ;
: CID-LARGE ( ^ARENA:arena -- bool )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: body:^ :}
   30000 {: first:n :} 8000 {: rest:n :}
   s" BT /F1 10 Tf <" body VEC:APPEND
   first 0 ?do s" 0001000C" body VEC:APPEND loop
   s" > Tj [" body VEC:APPEND
   rest 1- 0 ?do s" <0001000C> -100 " body VEC:APPEND loop
   s" <0001000C>] TJ ET" body VEC:APPEND
   body VEC:BYTES s" 1 begincodespacerange <0000><FFFF> endcodespacerange 2 beginbfchar <0001><0041> <000C><D83DDE00> endbfchar"
   1 0 a PDF-FIXTURE:CID-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   al [type] n ALLOC:NEW {: pairs:^ :} 0 pairs !
   al [type] n ALLOC:NEW {: within:^ :}
   ix [: ix swap a pairs within first CID-LARGE-PAGE ;] PDF:PAGES-EACH 1 = pairs @ first rest + = and ;
: CID-LARGE? ( -- bool ) ARENA:NEW {: a:^ :} [: a CID-LARGE ;] [: a ARENA:RELEASE ;] finally ;
: FORM-SHOW-CHECK ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> ^n -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix f:^ out:^ count:^ :}
   count @ {: n:n :} n 6 >= if PDF:E-SYNTAX throw then
   g m PDF-TEXT:POSITION {: x:r y:r :}
   n case 0 of 1.0 2.0 endof 1 of 12.0 26.0 endof 2 of 22.0 44.0 endof 3 of 12.0 26.0 endof 4 of 22.0 44.0 endof 5 of 3.0 4.0 endof 0.0 0.0 rot endcase
   {: want-x:r want-y:r :}
   x want-x NEAR? 0= y want-y NEAR? 0= or if PDF:E-SYNTAX throw then
   1 count +! raw g f out PDF-FONT:SHOW+ dup n 0 > n 5 < and if 8.0 else 5.0 then NEAR? 0= if PDF:E-SYNTAX throw then ;
: FORM-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^VEC:vector<u8> ^n -- )
   {: ix:^ page:^ a:^ out:^ count:^ :}
   ix page a PDF-FONT:OPEN {: f:^ :}
   ix page [: f PDF-FONT:RESOLVE ;] [: f out count FORM-SHOW-CHECK ;] PDF-TEXT:TEXT-EACH ;
: FORM-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :} 0 1 PROP:BETWEEN false a PDF-FIXTURE:FORM-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :} 0 count !
   ix [: ix swap a text count FORM-PAGE ;] PDF:PAGES-EACH 1 = count @ 6 = and
   text VEC:BYTES s" ABNBNC" STR:= and ;
: FORM-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a FORM-GENERATE ;] [: a ARENA:RELEASE ;] finally ;
: FORM-CYCLE ( ^ARENA:arena -- bool )
   {: a:^ :} 1 true a PDF-FIXTURE:FORM-DOCUMENT VEC:BYTES a PDF:INDEX
   [: IGNORE-TEXT ;] catch PDF:E-REFERENCE = ;
: FORM-CYCLE? ( -- bool ) ARENA:NEW {: a:^ :} [: a FORM-CYCLE ;] [: a ARENA:RELEASE ;] finally ;

: PAINT-CHECK ( ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n ^n n n -- )
   {: p:^ g:^ m:PDF-GRAPHICS:matrix flags:n at:^ x:n y:n :}
   at @ {: ix:n :} 1 at +!
   ix 0= if flags 8 <> p PDF-GRAPHICS:COUNT 0<> or if PDF:E-SYNTAX throw then exit then
   ix 2 = if flags 16 <> p PDF-GRAPHICS:COUNT 0<> or if PDF:E-SYNTAX throw then exit then
   ix 3 = if
      flags 1 <> p PDF-GRAPHICS:COUNT 2 <> or
      g PDF--GRAPHICS-STYLE:WIDTH @ 1.0 f= 0= or if PDF:E-SYNTAX throw then
      p 1 PDF-GRAPHICS:ELEMENT {: e:^ :}
      e PDF--GRAPHICS-ELEMENT:X1 @ 1.0 NEAR? 0= e PDF--GRAPHICS-ELEMENT:Y1 @ 1.0 NEAR? 0= or if PDF:E-SYNTAX throw then exit
   then
   ix 1 <> flags 5 <> or p PDF-GRAPHICS:COUNT 4 <> or p PDF-GRAPHICS:CLIP 1 <> or if PDF:E-SYNTAX throw then
   g PDF--GRAPHICS-STYLE:WIDTH @ 2.0 NEAR? 0= g PDF--GRAPHICS-STYLE:CAP @ 1 <> or
   g PDF--GRAPHICS-STYLE:JOIN @ 2 <> or if PDF:E-SYNTAX throw then
   g PDF--GRAPHICS-STYLE:STROKE {: c:^ :}
   c PDF--GRAPHICS-COLOUR:COMPONENTS @ 3 <> c PDF--GRAPHICS-COLOUR:A @ .5 NEAR? 0= or
   c PDF--GRAPHICS-COLOUR:B @ .25 NEAR? 0= or c PDF--GRAPHICS-COLOUR:C @ .75 NEAR? 0= or if PDF:E-SYNTAX throw then
   p 0 PDF-GRAPHICS:ELEMENT {: start:^ :}
   start PDF--GRAPHICS-ELEMENT:X1 @ x 2 + s>f NEAR? 0=
   start PDF--GRAPHICS-ELEMENT:Y1 @ y 6 + s>f NEAR? 0= or if PDF:E-SYNTAX throw then
   p 2 PDF-GRAPHICS:ELEMENT {: curve:^ :}
   curve PDF--GRAPHICS-ELEMENT:X1 @ x 10 + s>f NEAR? 0=
   curve PDF--GRAPHICS-ELEMENT:Y1 @ y 18 + s>f NEAR? 0= or
   curve PDF--GRAPHICS-ELEMENT:X2 @ x 14 + s>f NEAR? 0= or
   curve PDF--GRAPHICS-ELEMENT:Y2 @ y 24 + s>f NEAR? 0= or
   curve PDF--GRAPHICS-ELEMENT:X3 @ x 18 + s>f NEAR? 0= or
   curve PDF--GRAPHICS-ELEMENT:Y3 @ y 30 + s>f NEAR? 0= or if PDF:E-SYNTAX throw then ;
: PAINT-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :} -1000 1000 PROP:BETWEEN {: x:n :} -1000 1000 PROP:BETWEEN {: y:n :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: body:^ :}
   s" q 2 0 0 3 " body VEC:APPEND x body NUMBER+ y body NUMBER+
   s" cm 2 w 1 J 2 j .5 .25 .75 RG .8 g 1 2 m 3 4 l 5 6 7 8 9 10 c h W B* Q " body VEC:APPEND
   body VEC:BYTES s" 0 0 m 1 1 l S" 1 2 PROP:BETWEEN 0 7 PROP:BETWEEN 0 7 PROP:BETWEEN a PDF-FIXTURE:CONTENT-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: at:^ :} 0 at !
   ix [: ix swap [: drop FONT-ID ;] [: drop 2drop 0.0 ;] [: at x y PAINT-CHECK ;] PDF-TEXT:PAGE-EACH ;] PDF:PAGES-EACH 1 = at @ 4 = and ;
: PAINT-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a PAINT-GENERATE ;] [: a ARENA:RELEASE ;] finally ;


: FORM-PAINT ( ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n ^n -- )
   {: p:^ g:^ m:PDF-GRAPHICS:matrix flags:n seen:^ :}
   seen @ 6 mod {: step:n :} 1 seen +!
   step 0= step 2 = or if flags 8 <> if PDF:E-SYNTAX throw then exit then
   step 4 >= if flags 16 <> if PDF:E-SYNTAX throw then exit then
   flags 0<> p PDF-GRAPHICS:COUNT 5 <> or p PDF-GRAPHICS:CLIP 1 <> or if PDF:E-SYNTAX throw then
   p 0 PDF-GRAPHICS:ELEMENT {: first:^ :} p 2 PDF-GRAPHICS:ELEMENT {: third:^ :}
   step 1 = if 10.0 20.0 else 20.0 38.0 then {: x:r y:r :}
   first PDF--GRAPHICS-ELEMENT:X1 @ x NEAR? 0= first PDF--GRAPHICS-ELEMENT:Y1 @ y NEAR? 0= or
   third PDF--GRAPHICS-ELEMENT:X1 @ x 200.0 f+ NEAR? 0= or third PDF--GRAPHICS-ELEMENT:Y1 @ y 300.0 f+ NEAR? 0= or if PDF:E-SYNTAX throw then ;
: FORM-PAINT-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^n -- )
   {: ix:^ p:^ a:^ seen:^ :} ix p a PDF-FONT:OPEN {: f:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   ix p [: f PDF-FONT:RESOLVE ;] [: drop f out PDF-FONT:SHOW+ ;] [: seen FORM-PAINT ;] PDF-TEXT:PAGE-EACH ;
: FORM-PAINT-CASE ( ^ARENA:arena -- bool )
   {: a:^ :} 1 false a PDF-FIXTURE:FORM-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: seen:^ :} 0 seen !
   ix [: ix swap a seen FORM-PAINT-PAGE ;] PDF:PAGES-EACH 1 = seen @ 12 = and ;
: FORM-PAINT? ( -- bool ) ARENA:NEW {: a:^ :} [: a FORM-PAINT-CASE ;] [: a ARENA:RELEASE ;] finally ;
EXPORT PDF-TEXT:PAGE-IN
: PAINT-LIFETIME ( n ^ARENA:arena ^ARENA:arena -- n )
   {: count:n a:^ work:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: body:^ :}
   count 0 ?do s" 1 2 m 3 4 l 5 6 7 8 9 10 c h W B* " body VEC:APPEND loop
   body VEC:BYTES s" " 0 1 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: seen:^ :} 0 seen !
   ix [: ix swap [: drop FONT-ID ;] [: drop 2drop 0.0 ;]
      [: drop drop 2drop 1 seen +! ;] [: 2drop PDF:E-SYNTAX throw ;] work PAGE-IN ;] PDF:PAGES-EACH 1 <> if PDF:E-SYNTAX throw then
   seen @ count <> if PDF:E-SYNTAX throw then work ARENA:PEAK ;
: PAINT-LIFETIME? ( -- bool )
   ARENA:NEW {: a:^ :} ARENA:NEW {: work:^ :} ARENA:NEW {: large:^ :}
   [: 100 a work PAINT-LIFETIME dup 65536 <= swap 10000 a large PAINT-LIFETIME = and ;]
   [: large ARENA:RELEASE work ARENA:RELEASE a ARENA:RELEASE ;] finally ;

\ Images are borrowed from the index, not decoded or retained per paint.
: IMAGE-CHECK ( PDF-TEXT:image PDF-GRAPHICS:matrix n n bool ^n ^str -- )
   {: info:PDF-TEXT:image m:PDF-GRAPHICS:matrix w:n h:n mask:bool seen:^ first:^ :}
   info PDF--TEXT-IMAGE:UNMAKE {: ref:PDF:reference dict:str width:n height:n stencil:bool :}
   ref PDF-REFERENCE:UNMAKE {: id:n generation:n :}
   id 8 <> generation 0<> or w width <> or h height <> or mask stencil xor or if PDF:E-SYNTAX throw then
   seen @ 0= if dict first ! else dict STR:DATA first @ STR:DATA <> if PDF:E-SYNTAX throw then then
   m PDF--GRAPHICS-MATRIX:UNMAKE {: a:r b:r c:r d:r e:r f:r :}
   b f0= c f0= and 0= if PDF:E-SYNTAX throw then
   seen @ 2 mod 0= if
      a 2.0 f= d 3.0 f= and e 11.0 f= and f 17.0 f= and
   else
      a 4.0 f= d 5.0 f= and e 23.0 f= and f 29.0 f= and
   then 0= if PDF:E-SYNTAX throw then 1 seen +! ;
: IMAGES ( n n bool n ^ARENA:arena ^ARENA:arena -- n )
   {: width:n height:n mask:bool count:n a:^ work:^ :}
   width height mask count a PDF-FIXTURE:IMAGE-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: seen:^ :} 0 seen !
   a ARENA:ALLOCATOR [type] str ALLOC:NEW {: first:^ :}
   ix [: ix swap [: drop FONT-ID ;] [: drop 2drop 0.0 ;]
      [: drop drop 2drop ;] [: width height mask seen first IMAGE-CHECK ;] work PAGE-IN ;] PDF:PAGES-EACH 1 <> if PDF:E-SYNTAX throw then
   seen @ count 2 * <> if PDF:E-SYNTAX throw then work ARENA:PEAK ;
: IMAGE-GENERATE? ( -- bool )
   ARENA:NEW {: a:^ :} ARENA:NEW {: work:^ :}
   [: 1 24 PROP:BETWEEN 1 24 PROP:BETWEEN 0 1 PROP:BETWEEN 0<> 1 12 PROP:BETWEEN a work IMAGES 0 > ;]
   [: work ARENA:RELEASE a ARENA:RELEASE ;] finally ;
: IMAGE-LIFETIME? ( -- bool )
   ARENA:NEW {: a:^ :} ARENA:NEW {: work:^ :} ARENA:NEW {: large:^ :}
   [: 17 19 false 100 a work IMAGES 17 19 false 2000 a large IMAGES = ;]
   [: large ARENA:RELEASE work ARENA:RELEASE a ARENA:RELEASE ;] finally ;

: METRIC-CHECK ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> bool -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix f:^ out:^ composite:bool :}
   f g PDF--TEXT-TEXT--STATE:FONT @ PDF-FONT:METRICS {: name:str ascent:r descent:r known:bool :}
   known 0= ascent 750.0 NEAR? 0= or descent -250.0 NEAR? 0= or if PDF:E-SYNTAX throw then
   name composite if s" /Example" else s" /Helvetica" then PDF:NAME= 0= if PDF:E-SYNTAX throw then
   raw g f out PDF-FONT:SHOW+ ;
: METRIC-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^VEC:vector<u8> bool -- )
   {: ix:^ p:^ a:^ out:^ composite:bool :}
   ix p a PDF-FONT:OPEN {: f:^ :}
   ix p [: f PDF-FONT:RESOLVE ;] [: f out composite METRIC-CHECK ;] PDF-TEXT:TEXT-EACH ;
: METRIC-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :} 0 1 PROP:BETWEEN 0<> {: composite:bool :}
   composite if
      s" BT /F1 10 Tf <0001> Tj ET"
      s" 1 begincodespacerange <0000><FFFF> endcodespacerange 1 beginbfchar <0001><0041> endbfchar"
      s" << /Type /Font /Subtype /Type0 /BaseFont /Example /Encoding /Identity-H /DescendantFonts [9 0 R]"
      s" << /Type /Font /Subtype /CIDFontType2 /DW 500 /FontDescriptor << /Ascent 750 /Descent -250 >> >>"
   else
      s" BT /F1 10 Tf (A) Tj ET" s" "
      s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 65 /LastChar 65 /Widths 9 0 R /FontDescriptor << /Ascent 750 /Descent -250 >>"
      s" [500]"
   then
   0 7 PROP:BETWEEN 0 1 PROP:BETWEEN a PDF-FIXTURE:FONT-DOCUMENT-IN VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   ix [: ix swap a out composite METRIC-PAGE ;] PDF:PAGES-EACH 1 = out VEC:BYTES s" A" STR:= and ;
: METRIC-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a METRIC-GENERATE ;] [: a ARENA:RELEASE ;] finally ;
TYPED-VARIABLE GEOMETRY-FONT FONT:font
TYPED-VARIABLE GEOMETRY-BYTES str
: SAME-BOX? ( ^PDF-FONT:fonts n n n -- bool )
   {: f:^ id:n code:n gid:n :}
   GEOMETRY-FONT @ gid FONT:GLYPH-BOUNDS {: x:n y:n x1:n y1:n units:n found:bool :}
   f id code PDF-FONT:GLYPH-BOUNDS {: a:n b:n c:n d:n em:n here:bool :}
   found here and x a = and y b = and x1 c = and y1 d = and units em = and ;
CAST: >OUTLINE-POINTS ( ^u8 -- ^VEC:vector<n> )
: OUTLINE-KIND ( FONT:outline-op -- n )
   MATCH FONT:outline-op move OF 1 ENDOF line OF 2 ENDOF quadratic OF 3 ENDOF cubic OF 4 ENDOF close OF 5 ENDOF ;MATCH ;
: OUTLINE-POINTS ( r r r r r r FONT:outline-op ^u8 -- )
   {: x0:r y0:r x1:r y1:r x2:r y2:r op:FONT:outline-op data:^ :}
   data >OUTLINE-POINTS {: v:^ :}
   op OUTLINE-KIND v VEC:PUSH !
   x0 F32:NARROW v VEC:PUSH ! y0 F32:NARROW v VEC:PUSH ! x1 F32:NARROW v VEC:PUSH !
   y1 F32:NARROW v VEC:PUSH ! x2 F32:NARROW v VEC:PUSH ! y2 F32:NARROW v VEC:PUSH ! ;
: SAME-OUTLINE? ( ^PDF-FONT:fonts n n n ^ARENA:arena -- bool )
   {: f:^ id:n code:n gid:n a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] n VEC:NEW {: want:^ :} al 0 [type] n VEC:NEW {: got:^ :}
   a FONT:OUTLINE {: o:^ :}
   GEOMETRY-FONT @ gid o want BYTE-VIEW ['] OUTLINE-POINTS FONT:GLYPH-OUTLINE {: u:n have:bool :}
   f id code o got BYTE-VIEW ['] OUTLINE-POINTS PDF-FONT:GLYPH-OUTLINE {: v:n found:bool :}
   have found and u v = and want VEC:COUNT got VEC:COUNT = and 0= if false exit then
   want VEC:COUNT 0 ?do want i VEC:AT @ got i VEC:AT @ <> if false unloop exit then loop true ;
: GEOMETRY-CHECK ( ^PDF-FONT:fonts ^PDF:page n n n ^ARENA:arena -- )
   {: f:^ page:^ code:n gid:n mode:n a:^ :}
   s" /F1" page PDF-PAGE:RESOURCES @ f PDF-FONT:RESOLVE {: id:n :}
   f id code gid SAME-BOX? 0= if PDF:E-SYNTAX throw then
   f id code gid SAME-BOX? 0= if PDF:E-SYNTAX throw then
   f id code gid a SAME-OUTLINE? 0= if PDF:E-SYNTAX throw then
   mode 2 >= if f id code 1+ PDF-FONT:GLYPH-BOUNDS
      if PDF:E-SYNTAX throw then 2drop 2drop drop then ;
: GEOMETRY-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena n n n -- )
   {: ix:^ page:^ a:^ code:n gid:n mode:n :}
   ix page a PDF-FONT:OPEN {: f:^ :}
   [: f page code gid mode a GEOMETRY-CHECK ;] [: f PDF-FONT:CLOSE ;] finally ;
: GEOMETRY-GENERATE ( ^ARENA:arena -- bool )
   {: a:^ :}
   GEOMETRY-FONT @ 0 1 PROP:BETWEEN 0<> if 65 else 106 then FONT:GLYPH-ID
   0= if drop false exit then {: gid:n :}
   0 3 PROP:BETWEEN {: mode:n :}
   mode 2 >= if 1 32 PROP:BETWEEN else gid then {: code:n :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: map:^ :}
   mode 2 >= if
      code 1+ 2 * 0 ?do 0 map VEC:PUSH c! loop
      gid 8 rshift >U8 map code 2 * VEC:AT c! gid 255 and >U8 map code 2 * 1+ VEC:AT c!
   then
   GEOMETRY-BYTES @ map VEC:BYTES mode a PDF-FIXTURE:CID-GEOMETRY-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a code gid mode GEOMETRY-PAGE ;] PDF:PAGES-EACH 1 = ;
: GEOMETRY-GENERATE? ( -- bool ) ARENA:NEW {: a:^ :} [: a GEOMETRY-GENERATE ;] [: a ARENA:RELEASE ;] finally ;

: SIMPLE-BOX? ( ^PDF-FONT:fonts n n n -- bool )
   {: f:^ id:n code:n scalar:n :}
   GEOMETRY-FONT @ scalar FONT:GLYPH-ID if {: gid:n :}
      f id code gid SAME-BOX?
   else drop false then ;
: SIMPLE-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix f:^ out:^ :}
   raw g f out PDF-FONT:SHOW+ ;
: SYSTEM-SYMBOL ( -- n )
   GEOMETRY-BYTES @ PDF-SFNT:CMAP {: cmap:str :}
   cmap 3 0 PDF-SFNT:SUBTABLE {: symbol:str :}
   symbol STR:LEN 0= if cmap 1 0 PDF-SFNT:SUBTABLE 65 PDF-SFNT:GLYPH exit then
   0 4 0 ?do {: found:n :}
      symbol i 0= if 65 else $F041 i 1- 8 lshift + then PDF-SFNT:GLYPH {: gid:n :}
      found 0<> gid 0<> and found gid <> and if 0 unloop exit then found gid max
   loop ;
: SIMPLE-CHECK ( ^PDF:index ^PDF:page ^ARENA:arena n bool ^PDF-FONT:fonts -- )
   {: ix:^ page:^ a:^ flags:n mapped:bool f:^ :}
   s" /F1" page PDF-PAGE:RESOURCES @ f PDF-FONT:RESOLVE {: id:n :}
   flags 32 = if
      f id 65 65 SIMPLE-BOX? f id 106 106 SIMPLE-BOX? and
      f id 128 $20AC SIMPLE-BOX? and f id 160 32 SIMPLE-BOX? and
      f id 173 45 SIMPLE-BOX? and f id 127 $2022 SIMPLE-BOX? and 0= if PDF:E-SYNTAX throw then
   else SYSTEM-SYMBOL dup 0<> if {: gid:n :} f id 65 gid SAME-BOX? 0= if PDF:E-SYNTAX throw then
      else drop f id 65 PDF-FONT:GLYPH-BOUNDS if PDF:E-SYNTAX throw then 2drop 2drop drop then then
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   ix page [: f PDF-FONT:RESOLVE ;] [: f out SIMPLE-SHOW ;] PDF-TEXT:TEXT-EACH
   mapped if s" XXXXXX" else s" Aj€ -•" then out VEC:BYTES STR:= 0= if PDF:E-SYNTAX throw then ;
: SIMPLE-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena n bool -- )
   {: ix:^ page:^ a:^ flags:n mapped:bool :}
   ix page a PDF-FONT:OPEN {: f:^ :}
   [: ix page a flags mapped f SIMPLE-CHECK ;] [: f PDF-FONT:CLOSE ;] finally ;
: SIMPLE-GEOMETRY-IN ( n bool ^ARENA:arena -- bool )
   {: flags:n mapped:bool a:^ :}
   GEOMETRY-BYTES @ flags mapped a PDF-FIXTURE:SIMPLE-GEOMETRY-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a flags mapped SIMPLE-PAGE ;] PDF:PAGES-EACH 1 = ;
: SIMPLE-GEOMETRY ( n bool -- bool )
   {: flags:n mapped:bool :} ARENA:NEW {: a:^ :}
   [: flags mapped a SIMPLE-GEOMETRY-IN ;] [: a ARENA:RELEASE ;] finally ;
: FONT-RECORD ( str n -- n )
   {: bytes:str tag:n :}
   bytes STR:DATA 4 + BE:U16@ 0 ?do
      12 i 16 * + {: at:n :}
      bytes STR:DATA at + BE:U32@ tag = if at unloop exit then
   loop PDF:E-SYNTAX throw ;
: SFNT-SUM ( str -- n )
   {: bytes:str :} 0 bytes STR:LEN 4 / 0 ?do bytes STR:DATA i 4 * + BE:U32@ + loop $FFFFFFFF and ;
: FONT-WITH-CMAP ( str ^ARENA:arena -- str )
   {: table:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: font:^ :}
   GEOMETRY-BYTES @ font VEC:APPEND
   font VEC:COUNT 4 mod dup 0<> if 4 swap - 0 ?do 0 >U8 font VEC:PUSH c! loop else drop then
   font VEC:COUNT {: offset:n :} table font VEC:APPEND
   font VEC:COUNT 4 mod dup 0<> if 4 swap - 0 ?do 0 >U8 font VEC:PUSH c! loop else drop then
   font VEC:BYTES {: bytes:str :}
   bytes $636D6170 FONT-RECORD {: record:n :}
   bytes offset bytes STR:LEN offset - STR:SLICE SFNT-SUM bytes record 4 + SFNT32!
   offset bytes record 8 + SFNT32! table STR:LEN bytes record 12 + SFNT32!
   bytes $68656164 FONT-RECORD {: head:n :} bytes STR:DATA head 8 + + BE:U32@ 8 + {: adjustment:n :}
   0 bytes adjustment SFNT32! $B1B0AFBA bytes SFNT-SUM - bytes adjustment SFNT32! bytes ;
: SUB6 ( str n n -- )
   {: bytes:str first:n gid:n :}
   6 bytes 0 SFNT16! 12 bytes 2 SFNT16! first bytes 6 SFNT16! 1 bytes 8 SFNT16! gid bytes 10 SFNT16! ;
: SYMBOL-CMAP ( n n ^ARENA:arena -- str )
   {: unicode-gid:n symbol-gid:n a:^ :} a ARENA:ALLOCATOR 44 ALLOC:BYTES >str {: cmap:str :}
   2 cmap 2 SFNT16! 3 0 20 cmap 4 CMAP-RECORD 3 1 32 cmap 12 CMAP-RECORD
   cmap 20 12 STR:SLICE $F141 symbol-gid SUB6
   cmap 32 12 STR:SLICE 65 unicode-gid SUB6 cmap ;
: MACROMAN-CMAP ( n n ^ARENA:arena -- str )
   {: preferred:n other:n a:^ :} a ARENA:ALLOCATOR 60 ALLOC:BYTES >str {: cmap:str :}
   2 cmap 2 SFNT16! 3 1 20 cmap 4 CMAP-RECORD 3 10 32 cmap 12 CMAP-RECORD
   cmap 20 12 STR:SLICE $A4 preferred SUB6
   cmap 32 28 STR:SLICE {: full:str :}
   12 full 0 SFNT16! 28 full 4 SFNT32! 1 full 12 SFNT32!
   $A4 full 16 SFNT32! $A4 full 20 SFNT32! other full 24 SFNT32! cmap ;
: MAC-ONLY-CMAP ( n ^ARENA:arena -- str )
   {: wrong:n a:^ :} a ARENA:ALLOCATOR 274 ALLOC:BYTES >str {: cmap:str :}
   1 cmap 2 SFNT16! 1 0 12 cmap 4 CMAP-RECORD
   262 cmap 14 SFNT16! wrong >U8 cmap STR:DATA 12 6 + 219 + + c! cmap ;
: EXACT-CMAP-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena n n str ^PDF-FONT:fonts -- )
   {: ix:^ page:^ a:^ code:n gid:n text:str fonts:^ :}
   s" /F1" page PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE {: id:n :}
   fonts id code gid SAME-BOX? TTRUE
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   ix page [: fonts PDF-FONT:RESOLVE ;] [: fonts out SIMPLE-SHOW ;] PDF-TEXT:TEXT-EACH
   out VEC:BYTES text T$= ;
: EXACT-CMAP-CHECK ( ^PDF:index ^PDF:page ^ARENA:arena n n str -- )
   {: ix:^ page:^ a:^ code:n gid:n text:str :} ix page a PDF-FONT:OPEN {: fonts:^ :}
   [: ix page a code gid text fonts EXACT-CMAP-PAGE ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: EXACT-CMAP-DOCUMENT ( str n str str str ^ARENA:arena n n str -- )
   {: cmap:str flags:n encoding:str body:str unicode:str a:^ code:n gid:n text:str :}
   cmap a FONT-WITH-CMAP flags encoding body unicode a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a code gid text EXACT-CMAP-CHECK ;] PDF:PAGES-EACH 1 T= ;
: EMBEDDED-SYMBOL-CASE ( ^ARENA:arena -- )
   {: a:^ :}
   GEOMETRY-FONT @ 65 FONT:GLYPH-ID 0= if PDF:E-SYNTAX throw then {: gid-a:n :}
   GEOMETRY-FONT @ 66 FONT:GLYPH-ID 0= if PDF:E-SYNTAX throw then {: gid-b:n :}
   gid-a gid-b a SYMBOL-CMAP 4 s" /MacRomanEncoding" s" BT /F1 10 Tf <41> Tj ET"
   s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfchar <41><005A> endbfchar"
   a 65 gid-b s" Z" EXACT-CMAP-DOCUMENT ;
: EMBEDDED-MAC-CASE ( ^ARENA:arena -- )
   {: a:^ :}
   GEOMETRY-FONT @ 65 FONT:GLYPH-ID 0= if PDF:E-SYNTAX throw then {: gid-a:n :}
   GEOMETRY-FONT @ 66 FONT:GLYPH-ID 0= if PDF:E-SYNTAX throw then {: gid-b:n :}
   gid-b gid-a a MACROMAN-CMAP 32 s" /MacRomanEncoding" s" BT /F1 10 Tf <DB> Tj ET" s" "
   a 219 gid-b s" ¤" EXACT-CMAP-DOCUMENT ;
: DIFFERENCE-CMAP ( ^ARENA:arena -- )
   {: a:^ :} GEOMETRY-FONT @ 66 FONT:GLYPH-ID 0= if PDF:E-SYNTAX throw then {: gid-b:n :}
   a ARENA:ALLOCATOR 24 ALLOC:BYTES >str {: cmap:str :}
   1 cmap 2 SFNT16! 3 1 12 cmap 4 CMAP-RECORD cmap 12 12 STR:SLICE 65 gid-b SUB6
   cmap 32 s" << /BaseEncoding /WinAnsiEncoding /Differences [65 /A] >>" s" BT /F1 10 Tf <41> Tj ET" s" " a 65 gid-b s" A" EXACT-CMAP-DOCUMENT ;
: DICT-BASE-CMAP ( ^ARENA:arena -- )
   {: a:^ :} GEOMETRY-FONT @ $203A FONT:GLYPH-ID 0= if PDF:E-SYNTAX throw then {: gid:n :}
   a ARENA:ALLOCATOR 24 ALLOC:BYTES >str {: cmap:str :}
   1 cmap 2 SFNT16! 3 1 12 cmap 4 CMAP-RECORD cmap 12 12 STR:SLICE $203A gid SUB6
   cmap 32 s" << /BaseEncoding /MacRomanEncoding >>" s" BT /F1 10 Tf <AD> Tj ET" s" " a 173 gid s" ›" EXACT-CMAP-DOCUMENT ;
: EMBEDDED-MAC-POST ( ^ARENA:arena -- )
   {: a:^ :}
   GEOMETRY-FONT @ 65 FONT:GLYPH-ID 0= if PDF:E-SYNTAX throw then {: gid-a:n :}
   GEOMETRY-FONT @ s" currency" FONT:GLYPH-NAMED if {: currency:n :}
      gid-a a MAC-ONLY-CMAP 32 s" /MacRomanEncoding" s" BT /F1 10 Tf <DB> Tj ET" s" "
      a 219 currency s" ¤" EXACT-CMAP-DOCUMENT
   else drop then ;
EXPORT PDF-FONT:FONTS-HELD
\ A font program is borrowed or mapped, never copied into an arena.
: FONT-LIFETIME-IN ( ^PDF-FONT:fonts n n -- )
   {: fonts:^ id:n gid:n :}
   fonts id 65 gid SAME-BOX? TTRUE
   fonts FONTS-HELD @ ARENA:PEAK 16384 <= TTRUE
   fonts PDF-FONT:CLOSE fonts FONTS-HELD @ NULL-PTR = TTRUE
   fonts id 65 gid SAME-BOX? TTRUE ;
: FONT-LIFETIME-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena n -- )
   {: ix:^ page:^ a:^ gid:n :}
   ix page a PDF-FONT:OPEN {: fonts:^ :}
   s" /F1" page PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE {: id:n :}
   [: fonts id gid FONT-LIFETIME-IN ;] [: fonts PDF-FONT:CLOSE ;] finally ;
EXPORT PDF-FONT:FONT-WRITE
: FONT-LIMIT-WRITE ( fd ^n -- )
   {: file:fd count:^ :}
   $FFFFFFFC count ! s" abc" file count FONT-WRITE
   count @ $FFFFFFFF T=
   [: s" d" file count FONT-WRITE ;] FONT:E-OPEN TTHROWSQ
   count @ $FFFFFFFF T= ;
: FONT-LIMIT-REFUSE ( fd ^n ^n -- )
   {: file:fd count:^ saved:^ :} file FD>N saved !
   $FFFFFFFF count ! s" x" file count FONT-WRITE ;
: FONT-LIMIT ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: saved:^ :}
   a [: count FONT-LIMIT-WRITE ;] SPOOL:MAP s" abc" T$=
   [: a [: count saved FONT-LIMIT-REFUSE ;] SPOOL:MAP drop ;] FONT:E-OPEN TTHROWSQ
   saved @ 0 1 OS-FILE:LSEEK 0< TTRUE ;
: FONT-LIFETIME ( ^ARENA:arena -- )
   {: a:^ :} GEOMETRY-FONT @ 65 FONT:GLYPH-ID 0= if PDF:E-SYNTAX throw then {: gid:n :}
   2 0 ?do i 0<> {: compressed:bool :}
      GEOMETRY-BYTES @ 32 s" /WinAnsiEncoding" s" BT /F1 10 Tf (A) Tj ET" s" " compressed a PDF-FIXTURE:SIMPLE-FONT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
      ix [: ix swap a gid FONT-LIFETIME-PAGE ;] PDF:PAGES-EACH 1 T=
   loop ;
: EXACT-CMAP-CASES ( -- )
   ARENA:NEW {: a:^ :} [: a EMBEDDED-SYMBOL-CASE ;] [: a ARENA:RELEASE ;] finally
   ARENA:NEW {: a:^ :} [: a EMBEDDED-MAC-CASE ;] [: a ARENA:RELEASE ;] finally
   ARENA:NEW {: a:^ :} [: a EMBEDDED-MAC-POST ;] [: a ARENA:RELEASE ;] finally
   ARENA:NEW {: a:^ :} [: a DIFFERENCE-CMAP ;] [: a ARENA:RELEASE ;] finally
   ARENA:NEW {: a:^ :} [: a DICT-BASE-CMAP ;] [: a ARENA:RELEASE ;] finally
   ARENA:NEW {: a:^ :} [: a FONT-LIFETIME a FONT-LIMIT ;] [: a ARENA:RELEASE ;] finally ;
: GEOMETRY-PROPERTIES ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: bytes:^ :}
   HB-TARGET-MACOS? if s" /System/Library/Fonts/Supplemental/Arial.ttf"
   else s" /usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" dup FS:FILE? 0= if
      drop s" /usr/share/fonts/TTF/DejaVuSans.ttf" then then
   bytes FS:READ-FILE+ TTRUE
   bytes VEC:BYTES GEOMETRY-BYTES !
   GEOMETRY-BYTES @ 0 FONT:OPEN GEOMETRY-FONT !
   [: 24 CONFIG PROP-CONFIG:COUNT ! CONFIG [: GEOMETRY-GENERATE? ;] PROP:CHECK TTRUE
      32 false SIMPLE-GEOMETRY TTRUE 32 true SIMPLE-GEOMETRY TTRUE 4 true SIMPLE-GEOMETRY TTRUE EXACT-CMAP-CASES ;]
   [: GEOMETRY-FONT @ FONT:CLOSE ;] finally ;
: GEOMETRY-TESTS ( -- ) ARENA:NEW {: a:^ :} [: a GEOMETRY-PROPERTIES ;] [: a ARENA:RELEASE ;] finally ;
\ Each glyph as its code, its text, and its place and width in thousandths of
\ an em, on a page that shows a font at size 10.
: GLYPH-LINE ( str n r r r ^VEC:vector<u8> -- )
   {: text:str code:n offset:r width:r advance:r out:^ :}
   code out NUMBER+ text out VEC:APPEND 32 out VEC:PUSH c!
   offset 100.0 f* 0.5 f+ f>s out NUMBER+
   width 100.0 f* 0.5 f+ f>s out NUMBER+ ;
: LINES-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix f:^ out:^ :}
   raw g f [: out GLYPH-LINE ;] PDF-FONT:GLYPHS-EACH ;
: GLYPHS-CHECK ( ^PDF:index ^PDF:page ^ARENA:arena ^PDF-FONT:fonts str str -- )
   {: ix:^ page:^ a:^ f:^ text:str lines:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   ix page [: f PDF-FONT:RESOLVE ;] [: f out LINES-SHOW ;] PDF-TEXT:TEXT-EACH
   out VEC:BYTES lines T$=
   out 0 VEC:RESIZE-N
   ix page [: f PDF-FONT:RESOLVE ;] [: f out SIMPLE-SHOW ;] PDF-TEXT:TEXT-EACH
   out VEC:BYTES text T$= ;
: GLYPHS-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena str str -- )
   {: ix:^ page:^ a:^ text:str lines:str :} ix page a PDF-FONT:OPEN {: f:^ :}
   [: ix page a f text lines GLYPHS-CHECK ;] [: f PDF-FONT:CLOSE ;] finally ;
: GLYPHS= ( ^VEC:vector<u8> str str ^ARENA:arena -- )
   {: source:^ text:str lines:str a:^ :} source VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a text lines GLYPHS-PAGE ;] PDF:PAGES-EACH 1 T= ;
: ABC$ ( -- str ) s" BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET" ;
: AB-MAP$ ( -- str ) s" 1 begincodespacerange <00><FF> endcodespacerange 2 beginbfchar <41><0041> <42><0042> endbfchar" ;
: AC-MAP$ ( -- str ) s" 1 begincodespacerange <00><FF> endcodespacerange 2 beginbfchar <41><0041> <43><0043> endbfchar" ;
: MAPPED-FONT ( str str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str map:str fields:str a:^ :}
   SB-RESET s" << /Type /Font /Subtype /Type1 /FirstChar 65 /LastChar 67 /Widths 9 0 R " SB-APPEND
   fields SB-APPEND s"  " SB-APPEND
   body map SB$ s" [500 600 700]" 0 0 a PDF-FIXTURE:FONT-DOCUMENT-IN ;
: ENCODED-FONT ( str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str encoding:str a:^ :}
   SB-RESET s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 65 /LastChar 67 /Widths [500 600 700] /Encoding " SB-APPEND
   encoding SB-APPEND s"  >>" SB-APPEND
   body SB$ a PDF-FIXTURE:STANDARD-DOCUMENT ;
\ A code ToUnicode lacks takes the character of the font's encoding.
: UNMAPPED-NAMED ( ^ARENA:arena -- )
   {: a:^ :}
   ABC$ AB-MAP$ s" /BaseFont /Helvetica /Encoding /WinAnsiEncoding" a MAPPED-FONT
      s" ABC" s" 65 A 0 500 66 B 500 600 67 C 1100 700 " a GLYPHS=
   ABC$ s" 1 begincodespacerange <0000><FFFF> endcodespacerange 1 beginbfchar <0041><0058> endbfchar"
      s" /BaseFont /Helvetica /Encoding /WinAnsiEncoding" a MAPPED-FONT
      s" ABC" s" 65 A 0 500 66 B 500 600 67 C 1100 700 " a GLYPHS=
   s" BT /F1 10 Tf <41278041> Tj ET" AB-MAP$ s" /BaseFont /Helvetica" a MAPPED-FONT
      s" A’A" s" 65 A 0 500 39 ’ 500 0 128  500 0 65 A 500 500 " a GLYPHS=
   s" BT /F1 10 Tf <418042> Tj ET" AB-MAP$ s" /BaseFont /Example /Encoding /MacRomanEncoding" a MAPPED-FONT
      s" AÄB" s" 65 A 0 500 128 Ä 500 0 66 B 500 600 " a GLYPHS=
   s" BT /F1 10 Tf <412743> Tj ET" AB-MAP$
      s" /BaseFont /Example /FontDescriptor << /Type /FontDescriptor /Flags 32 >> /Encoding << /Differences [67 /bullet] >>" a MAPPED-FONT
      s" A’•" s" 65 A 0 500 39 ’ 500 0 67 • 500 700 " a GLYPHS=
   s" x" 4 s" << /BaseEncoding /WinAnsiEncoding /Differences [66 /bullet] >>" ABC$
      s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfchar <41><0041> endbfchar" a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT
      s" A•C" s" 65 A 0 500 66 • 500 500 67 C 1000 500 " a GLYPHS= ;
\ Spoils the check that ends an object's compressed stream.
: SPOIL-STREAM ( str str -- )
   {: bytes:str head:str :}
   bytes head STR:FIND-SUB MATCH option none OF -1 throw ENDOF some OF IDX>N ENDOF ;MATCH {: at:n :}
   bytes at bytes STR:LEN at - STR:SLICE S\" \nendstream"
   STR:FIND-SUB MATCH option none OF -1 throw ENDOF some OF IDX>N ENDOF ;MATCH at + 1- {: last:n :}
   bytes STR:DATA last + dup c@ 255 xor >U8 swap c! ;
\ What a damaged stream held stays; a ToUnicode that is no stream is none.
: DAMAGED-MAPS ( ^ARENA:arena -- )
   {: a:^ :} s" a damaged ToUnicode stream" T-LABEL
   ABC$ s" 2 beginbfchar <41><0058> <42><0059> endbfchar" 1 0 a PDF-FIXTURE:FONT-DOCUMENT {: doc:^ :}
   doc VEC:BYTES S\" \n10 0 obj" SPOIL-STREAM
   doc s" XYC" s" 65 X 0 500 66 Y 500 600 67 C 1100 700 " a GLYPHS=
   s" BT /F1 10 Tf <41> Tj ET" s" /WinAnsiEncoding /ToUnicode /Identity-H" a ENCODED-FONT s" A" s" 65 A 0 500 " a GLYPHS=
   s" BT /F1 10 Tf <41> Tj ET" s" /WinAnsiEncoding /ToUnicode 8 0 R" a ENCODED-FONT s" A" s" 65 A 0 500 " a GLYPHS= ;
\ A held font that leaves out an entry its widths need takes them from its
\ program: in DejaVu Sans A, B and C are 1401, 1405 and 1430 units of 2048 wide.
: UNSTATED-WIDTHS ( ^ARENA:arena str -- )
   {: a:^ key:str :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: font:^ :}
   s" /usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" dup FS:FILE? 0= if drop s" /usr/share/fonts/TTF/DejaVuSans.ttf" then font FS:READ-FILE+ TTRUE
   font VEC:BYTES 32 s" /WinAnsiEncoding" ABC$ s" " a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT {: doc:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: gone:^ :} key gone VEC:APPEND gone 1 VEC:AT 88 swap c!
   doc VEC:BYTES key gone VEC:BYTES PDF-FIXTURE:RENAME
   doc s" ABC" s" 65 A 0 684 66 B 684 686 67 C 1370 698 " a GLYPHS= ;
: UNSTATED-CASES ( ^ARENA:arena -- )
   {: a:^ :} s" a held font without widths" T-LABEL
   a s" /Widths" UNSTATED-WIDTHS a s" /FirstChar" UNSTATED-WIDTHS a s" /LastChar" UNSTATED-WIDTHS ;
\ A code nothing names keeps its glyph, without text.
: UNMAPPED-BARE ( ^ARENA:arena -- )
   {: a:^ :}
   ABC$ AC-MAP$ s" /BaseFont /Helvetica /Encoding << /BaseEncoding /WinAnsiEncoding /Differences [66 /g17] >>" a MAPPED-FONT
      s" AC" s" 65 A 0 500 66  500 600 67 C 1100 700 " a GLYPHS=
   s" x" 4 s" " ABC$ AC-MAP$ a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT
      s" AC" s" 65 A 0 500 66  500 500 67 C 1000 500 " a GLYPHS=
   ABC$ s" << /BaseEncoding /WinAnsiEncoding /Differences [66 /g17] >>" a ENCODED-FONT
      s" AC" s" 65 A 0 500 66  500 600 67 C 1100 700 " a GLYPHS=
   s" BT /F1 10 Tf <418043> Tj ET" s" /StandardEncoding" a ENCODED-FONT
      s" AC" s" 65 A 0 500 128  500 0 67 C 500 700 " a GLYPHS=
   s" BT /F1 10 Tf <410143> Tj ET" s" /WinAnsiEncoding" a ENCODED-FONT
      s" AC" s" 65 A 0 500 1  500 0 67 C 500 700 " a GLYPHS= ;
: UNMAPPED-CID ( ^ARENA:arena -- )
   {: a:^ :}
   s" BT /F1 10 Tf <00010002000A> Tj ET"
      s" 1 begincodespacerange <0000><FFFF> endcodespacerange 2 beginbfchar <0001><0041> <000A><0043> endbfchar" 0 0 a PDF-FIXTURE:CID-DOCUMENT
      s" AC" s" 1 A 0 500 2  500 600 10 C 1100 700 " a GLYPHS=
   s" BT /F1 10 Tf <412081008101> Tj ET" s" x" S\" \x00\x00"
      s" 2 begincodespacerange <00><7F> <8100><81FF> endcodespacerange 2 begincidchar <41> 3 <20> 4 endcidchar 1 begincidrange <8100><8101> 1 endcidrange"
      s" 1 begincodespacerange <00><7F> endcodespacerange 2 beginbfchar <41><0042> <8101><0043> endbfchar"
      s"  /W [1 [500 600 700 800]]" a PDF-FIXTURE:CID-ENCODING-DOCUMENT
      s" B" s" 3 B 0 700 4  700 800 1  1500 500 2  2000 600 " a GLYPHS= ;
\ The custom encoding of this font program names 65, 66 and 67 alone.
: UNMAPPED-BUILTIN ( str str ^ARENA:arena -- )
   {: raw:str fields:str a:^ :}
   raw s" " s" BT /F1 10 Tf (ADB) Tj ET" s" " true s" /FontFile" fields a PDF-FIXTURE:POSTSCRIPT-DOCUMENT
      s" BA" s" 65 B 0 500 68  500 500 66 A 1000 500 " a GLYPHS=
   raw s" " s" BT /F1 10 Tf (ADB) Tj ET" s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfchar <41><005A> endbfchar"
      true s" /FontFile" fields a PDF-FIXTURE:POSTSCRIPT-DOCUMENT
      s" ZA" s" 65 Z 0 500 68  500 500 66 A 1000 500 " a GLYPHS= ;
: UNMAPPED-CASES ( -- )
   ARENA:NEW {: a:^ :} [: a UNMAPPED-NAMED [: a DAMAGED-MAPS ;] T-CASE [: a UNSTATED-CASES ;] T-CASE a UNMAPPED-BARE a UNMAPPED-CID ;] [: a ARENA:RELEASE ;] finally ;
: POSTSCRIPT-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena n str -- )
   {: ix:^ page:^ a:^ gid:n text:str :} ix page a PDF-FONT:OPEN {: fonts:^ :}
   [: ix page a 65 gid text fonts EXACT-CMAP-PAGE ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: POSTSCRIPT-CHECK ( str str str bool ^ARENA:arena n -- )
   {: raw:str file:str fields:str compressed:bool a:^ gid:n :}
   raw s" << /BaseEncoding /WinAnsiEncoding /Differences [65 /A] >>" s" BT /F1 10 Tf (A) Tj ET"
   s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfchar <41><005A> endbfchar"
   compressed file fields a PDF-FIXTURE:POSTSCRIPT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a gid s" Z" POSTSCRIPT-PAGE ;] PDF:PAGES-EACH 1 T= ;
: POSTSCRIPT-TEXT-IN ( ^PDF:index ^PDF:page ^ARENA:arena ^PDF-FONT:fonts -- )
   {: ix:^ page:^ a:^ fonts:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   s" /F1" page PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE {: id:n :}
   ix page [: fonts PDF-FONT:RESOLVE ;] [: fonts out SIMPLE-SHOW dup 5.0 NEAR? TTRUE ;] PDF-TEXT:TEXT-EACH
   out VEC:BYTES s" Z" T$=
   fonts id 65 PDF-FONT:GLYPH-BOUNDS 0= TTRUE 2drop 2drop drop ;
: POSTSCRIPT-TEXT-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ page:^ a:^ :} ix page a PDF-FONT:OPEN {: fonts:^ :}
   [: ix page a fonts POSTSCRIPT-TEXT-IN ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: POSTSCRIPT-TEXT ( str str str str ^ARENA:arena -- )
   {: raw:str encoding:str file:str fields:str a:^ :}
   raw encoding s" BT /F1 10 Tf (A) Tj ET"
   s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfchar <41><005A> endbfchar"
   false file fields a PDF-FIXTURE:POSTSCRIPT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a POSTSCRIPT-TEXT-PAGE ;] PDF:PAGES-EACH 1 T= ;
: BUILTIN-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena n str -- )
   {: ix:^ page:^ a:^ gid:n text:str :} ix page a gid text POSTSCRIPT-PAGE ;
: BUILTIN-CHECK ( str str str str str ^ARENA:arena n str -- )
   {: raw:str encoding:str cmap:str file:str fields:str a:^ gid:n text:str :}
   raw encoding s" BT /F1 10 Tf (A) Tj ET" cmap true file fields a PDF-FIXTURE:POSTSCRIPT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a gid text BUILTIN-PAGE ;] PDF:PAGES-EACH 1 T= ;
: CUSTOM-CHECK ( str ^ARENA:arena n -- )
   {: pfb:str a:^ gid-a:n :} pfb a PDF-FIXTURE:TYPE1-CUSTOM {: raw:str fields:str :}
   GEOMETRY-FONT @ s" B" FONT:GLYPH-NAMED TTRUE {: gid-b:n :}
   raw s" " s" " s" /FontFile" fields a gid-b s" B" BUILTIN-CHECK
   raw s" " s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfchar <41><005A> endbfchar" s" /FontFile" fields a gid-b s" Z" BUILTIN-CHECK
   raw s" << /Differences [65 /A] >>" s" " s" /FontFile" fields a gid-a s" A" BUILTIN-CHECK
   raw fields a UNMAPPED-BUILTIN ;
: POSTSCRIPT-IN ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: otf:^ :} al VEC:NEW-BYTES {: pfb:^ :}
   s" /usr/share/fonts/opentype/urw-base35/NimbusSans-Regular.otf" otf FS:READ-FILE+ TTRUE
   s" /usr/share/fonts/X11/Type1/NimbusSans-Regular.pfb" pfb FS:READ-FILE+ TTRUE
   otf VEC:BYTES 0 FONT:OPEN GEOMETRY-FONT !
   GEOMETRY-FONT @ s" A" FONT:GLYPH-NAMED TTRUE {: gid:n :}
   pfb VEC:BYTES a PDF-FIXTURE:TYPE1-PARTS {: type1:str fields:str :}
   [: type1 s" " s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfchar <41><005A> endbfchar" s" /FontFile" fields a gid s" Z" BUILTIN-CHECK
      type1 s" << /Differences [65 /A] >>" s" " s" /FontFile" fields a gid s" A" BUILTIN-CHECK
   otf VEC:BYTES s" /WinAnsiEncoding" s" /FontFile3" s"  /Subtype /OpenType" a POSTSCRIPT-TEXT
      otf VEC:BYTES PDF-FIXTURE:CFF-DATA s" " s" " s" /FontFile3" s"  /Subtype /Type1C" a gid s" A" BUILTIN-CHECK
      pfb VEC:BYTES a gid CUSTOM-CHECK
      type1 s" /FontFile" fields false a gid POSTSCRIPT-CHECK
      type1 s" /FontFile" fields true a gid POSTSCRIPT-CHECK
      otf VEC:BYTES PDF-FIXTURE:CFF-DATA s" /FontFile3" s"  /Subtype /Type1C" true a gid POSTSCRIPT-CHECK
      [: type1 s" /FontFile" s"  /Length1 1 /Length2 1 /Length3 0" false a gid POSTSCRIPT-CHECK ;] PDF:E-SYNTAX TTHROWSQ
      [: otf VEC:BYTES s" /FontFile3" s"  /Subtype /Type1C" false a gid POSTSCRIPT-CHECK ;] PDF:E-SYNTAX TTHROWSQ ;]
   [: GEOMETRY-FONT @ FONT:CLOSE ;] finally ;
: POSTSCRIPT-TESTS ( -- ) HB-TARGET-LINUX? if ARENA:NEW {: a:^ :} [: a POSTSCRIPT-IN ;] [: a ARENA:RELEASE ;] finally then ;

 : CORNER? ( PDF-GRAPHICS:matrix n n n n -- bool )
   {: m:PDF-GRAPHICS:matrix x:n y:n dx:n dy:n :}
   m x s>f y s>f PDF-GRAPHICS:POINT {: xx:r yy:r :} xx dx s>f NEAR? yy dy s>f NEAR? and ;
: PAGE-GEOMETRY-CHECK ( ^PDF:index ^PDF:page ^CURSOR:cursor n n n n n n -- )
   {: ix:^ p:^ c:^ x:n y:n w:n h:n q:n unit:n :}
   ix p c PDF-GRAPHICS:PAGE-MATRIX {: m:PDF-GRAPHICS:matrix width:r height:r :}
   w unit * {: a:n :} h 5 - unit * {: b:n :}
   q 2 mod 0<> if b a else a b then {: wi:n hi:n :}
   width wi s>f NEAR? 0= height hi s>f NEAR? 0= or if PDF:E-SYNTAX throw then
   q 4 mod 4 + 4 mod {: rotation:n :}
   rotation case
      0 of m x y h + 0 0 CORNER? m x w + y 5 + a b CORNER? endof
      1 of m x y 5 + 0 0 CORNER? m x w + y h + b a CORNER? endof
      2 of m x w + y 5 + 0 0 CORNER? m x y h + a b CORNER? endof
      3 of m x w + y h + 0 0 CORNER? m x y 5 + b a CORNER? endof
      false false rot
   endcase and 0= if PDF:E-SYNTAX throw then ;
: PAGE-GEOMETRY ( ^ARENA:arena -- bool )
   {: a:^ :}
   -1000 1000 PROP:BETWEEN {: x:n :} -1000 1000 PROP:BETWEEN {: y:n :}
   10 800 PROP:BETWEEN {: w:n :} 10 800 PROP:BETWEEN {: h:n :}
   -8 8 PROP:BETWEEN {: q:n :} 1 4 PROP:BETWEEN {: unit:n :}
   x y w h q unit 0 1 PROP:BETWEEN 0<> a PDF-FIXTURE:PAGE-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   ix [: ix swap c x y w h q unit PAGE-GEOMETRY-CHECK ;] PDF:PAGES-EACH 1 = ;
: PAGE-GEOMETRY? ( -- bool ) ARENA:NEW {: a:^ :} [: a PAGE-GEOMETRY ;] [: a ARENA:RELEASE ;] finally ;
 : SHARED-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> n -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix f:^ text:^ want:n :}
   g PDF--TEXT-TEXT--STATE:FONT @ want <> if PDF:E-SYNTAX throw then
   raw g f text PDF-FONT:SHOW+ dup want 0= if 5.0 else 7.5 then NEAR? 0= if PDF:E-SYNTAX throw then ;
\ Pages that share one Resources add nothing to the owner; a page's own Font
\ dictionary adds the map of its names.
: SHARED-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^^PDF-FONT:fonts ^n ^VEC:vector<u8> bool -- )
   {: ix:^ p:^ owner:^ cache:^ mark:^ text:^ varied:bool :}
   cache @ NULL-PTR = if ix p owner PDF-FONT:OPEN cache ! then
   cache @ {: f:^ :} text 0 VEC:RESIZE-N
   varied if p PDF-PAGE:ORDINAL @ 1- 1 and else 0 then {: want:n :}
   ix p [: f PDF-FONT:RESOLVE ;] [: f text want SHARED-SHOW ;] PDF-TEXT:TEXT-EACH
   text VEC:BYTES s" A" STR:= 0= if PDF:E-SYNTAX throw then
   varied if exit then
   p PDF-PAGE:ORDINAL @ 1 = if owner ARENA:MARK mark !
   else owner ARENA:MARK mark @ <> if PDF:E-SYNTAX throw then then ;
: SHARED-FONTS ( n bool ^ARENA:arena ^ARENA:arena -- bool )
   {: pages:n varied:bool a:^ owner:^ :}
   pages varied a PDF-FIXTURE:SHARED-FONT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   owner ARENA:ALLOCATOR [type] ^PDF-FONT:fonts ALLOC:NEW {: cache:^ :} NULL-PTR cache !
   owner ARENA:ALLOCATOR [type] n ALLOC:NEW {: mark:^ :} 0 mark !
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   [: ix [: ix swap owner cache mark text varied SHARED-PAGE ;] PDF:PAGES-EACH pages = ;]
   [: cache @ dup NULL-PTR <> if PDF-FONT:CLOSE else drop then ;] finally ;
: SHARED-FONT-CASE ( n bool -- bool )
   {: pages:n varied:bool :} ARENA:NEW {: a:^ :} ARENA:NEW {: owner:^ :}
   [: pages varied a owner SHARED-FONTS ;] [: owner ARENA:RELEASE a ARENA:RELEASE ;] finally ;
: SHARED-FONT? ( -- bool ) 2 20 PROP:BETWEEN true SHARED-FONT-CASE ;
: SPOOL-PIECE ( str ^n -- )
   {: part:str count:^ :}
   part STR:LEN 0 ?do
      part STR:DATA i + c@ s" 0123456789abcdef" STR:DATA count @ 16 mod + c@ <> if PDF:E-SYNTAX throw then
      1 count +!
   loop ;
: REPLAY ( ^SPOOL:stream ^n -- bool )
   {: s:^ count:^ :} 0 count !
   s [: count SPOOL-PIECE ;] SPOOL:EACH count @ s SPOOL:SIZE = ;
: FILL-SPOOL ( ^SPOOL:stream n -- )
   {: s:^ n:n :} n 0 ?do s" 0123456789abcdef" s SPOOL:APPEND loop ;
: SPOOL-REUSE ( ^ARENA:arena -- bool )
   {: a:^ :} a SPOOL:OPEN {: s:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :}
   s 32 FILL-SPOOL s count REPLAY {: small:bool :}
   a 16 ARENA:ALLOC SPAN:MAKE {: dst:SPAN:span<u8> :}
   s 15 dst SPOOL:READ-AT dst SPAN:$ s" f0123456789abcde" STR:= {: small-read:bool :} s SPOOL:RESET
   s 2048 FILL-SPOOL a ARENA:MARK {: warm:n :}
   s 32768 FILL-SPOOL a ARENA:MARK warm = {: bounded:bool :}
   s 16383 dst SPOOL:READ-AT dst SPAN:$ s" f0123456789abcde" STR:= {: big-read:bool :} s 1 FILL-SPOOL
   s count REPLAY s count REPLAY and {: exact:bool :}
   [: s [: drop PDF:E-SYNTAX throw ;] SPOOL:EACH ;] catch PDF:E-SYNTAX =
   s 1 FILL-SPOOL
   s count REPLAY and a ARENA:MARK warm = and {: recovery:bool :}
   s SPOOL:RESET s SPOOL:SIZE 0= s 3 FILL-SPOOL s count REPLAY and
   small and small-read and big-read and bounded and exact and recovery and ;
: SPOOL-REUSE? ( -- bool ) ARENA:NEW {: a:^ :} [: a SPOOL-REUSE ;] [: a ARENA:RELEASE ;] finally ;
\ For spans that hold no reference.
: INDEX ( ^ARENA:arena -- ^PDF:index )
   {: a:^ :} s" " s" " 0 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX ;
: DECODED ( str str str -- )
   {: raw:str filter:str parms:str :} ARENA:NEW {: a:^ :}
   [: a INDEX raw filter parms [: drop ;] PDF:DECODE-STREAM drop ;] [: a ARENA:RELEASE ;] finally ;
: FILTER-PULL-IN ( str str str str n ^ARENA:arena -- )
   {: raw:str filter:str parms:str expected:str chunk:n a:^ :}
   a INDEX raw filter parms a PDF:STREAM-OPEN {: reader:^ :}
   a chunk ARENA:ALLOC SPAN:MAKE {: dst:SPAN:span<u8> :}
   0 begin reader dst PDF:STREAM-READ dup 0<> while {: made:n :}
      dup made + expected STR:LEN <= TTRUE
      expected over made STR:SLICE dst made SPAN:TAKE SPAN:$ T$= made +
   repeat drop expected STR:LEN T= ;
: FILTER-PULL ( str str str str n -- n )
   {: raw:str filter:str parms:str expected:str chunk:n :} ARENA:NEW {: a:^ :}
   [: raw filter parms expected chunk a FILTER-PULL-IN a ARENA:PEAK ;] [: a ARENA:RELEASE ;] finally ;
: FILTER-ONE ( str str str -- )
   {: raw:str filter:str expected:str :}
   raw filter s" " expected 1 FILTER-PULL drop raw filter s" " expected 7 FILTER-PULL drop
   raw filter s" " expected 16384 FILTER-PULL drop ;
: BAD-FILTER ( str str -- )
   {: raw:str filter:str :} [: raw filter s" " DECODED ;] PDF:E-SYNTAX TTHROWSQ ;
: FILTER-DIRECT ( -- )
   s" 4 1 42 4>" s" /ASCIIHexDecode" S\" AB@" FILTER-ONE
   s" 9jqo^ z @:E^~>" s" /ASCII85Decode" S\" Man \x00\x00\x00\x00abc" FILTER-ONE
   S\" \x02ABC\xfeX\x00Z\x80" s" /RunLengthDecode" s" ABCXXXZ" FILTER-ONE
   s" " s" /ASCIIHexDecode" s" " FILTER-ONE s" 444" s" /ASCIIHexDecode" s" D@" FILTER-ONE
   s" 4X>" s" /ASCIIHexDecode" BAD-FILTER s" 44>junk" s" /ASCIIHexDecode" s" D" FILTER-ONE
   s" 9~>" s" /ASCII85Decode" BAD-FILTER s" 9jzqo~>" s" /ASCII85Decode" BAD-FILTER
   s" uuuuu~>" s" /ASCII85Decode" BAD-FILTER s" 9jqo^9" s" /ASCII85Decode" BAD-FILTER
   s" 9jqo^" s" /ASCII85Decode" s" Man " FILTER-ONE s" @:E^~" s" /ASCII85Decode" s" abc" FILTER-ONE
   S\" \x02A\x80" s" /RunLengthDecode" BAD-FILTER S\" \x80\x00" s" /RunLengthDecode" s" " FILTER-ONE
   S\" \x00Z" s" /RunLengthDecode" s" Z" FILTER-ONE ;
: RLE-ENCODE ( str ^VEC:vector<u8> -- )
   {: raw:str out:^ :} 0 begin dup raw STR:LEN < while {: at:n :}
      raw STR:LEN at - 128 min {: n:n :}
      n 1- >U8 out VEC:PUSH c! raw at n STR:SLICE out VEC:APPEND at n +
   repeat drop 128 >U8 out VEC:PUSH c! ;
: LZW-DIRECT-IN ( str str n n n ^ARENA:arena -- )
   {: raw:str expected:str early:n input-chunk:n output-chunk:n a:^ :}
   early a LZW:OPEN {: d:^ :} a output-chunk ARENA:ALLOC SPAN:MAKE {: dst:SPAN:span<u8> :}
   0 0 begin {: at:n made:n :}
      d raw at raw STR:LEN at - input-chunk min STR:SLICE dst LZW:STEP {: used:n count:n done:bool :}
      made count + expected STR:LEN <= TTRUE
      expected made count STR:SLICE dst count SPAN:TAKE SPAN:$ T$=
      done if at used + raw STR:LEN T= made count + expected STR:LEN T= exit then
      used count + 0<> TTRUE at used + made count +
   again ;
: LZW-DIRECT ( str str n n n -- n )
   {: raw:str expected:str early:n input:n output:n :} ARENA:NEW {: a:^ :}
   [: raw expected early input output a LZW-DIRECT-IN a ARENA:PEAK ;] [: a ARENA:RELEASE ;] finally ;
: LZW-PARMS ( n bool -- str )
   {: early:n armor:bool :}
   early 0= if armor if s" [null << /EarlyChange 0 >>]" else s" << /EarlyChange 0 >>" then
   else s" " then ;
: LZW-LITERALS ( n n n n n ^ARENA:arena -- )
   {: n:n early:n reset:n input:n output:n a:^ :} a ARENA:ALLOCATOR n [type] u8 VEC:NEW-N {: expected:^ :}
   1234567 n 0 ?do 1664525 * 1013904223 + $FFFFFFFF and dup 24 rshift >U8 expected i VEC:AT c! loop drop
   expected VEC:BYTES early reset 3839 min a LZW-FIXTURE:LITERALS {: raw:str :}
   raw expected VEC:BYTES early input output LZW-DIRECT drop
   raw s" /LZWDecode" early false LZW-PARMS expected VEC:BYTES output FILTER-PULL drop ;
: LZW-RANDOM-IN ( ^ARENA:arena -- bool )
   {: a:^ :} 0 5000 PROP:BETWEEN 0 1 PROP:BETWEEN 1 5000 PROP:BETWEEN 1 32 PROP:BETWEEN 1 97 PROP:BETWEEN a LZW-LITERALS true ;
: LZW-RANDOM? ( -- bool ) ARENA:NEW {: a:^ :} [: a LZW-RANDOM-IN ;] [: a ARENA:RELEASE ;] finally ;
: LZW-BAD ( str n -- )
   {: raw:str early:n :} [: raw s" /LZWDecode" early false LZW-PARMS DECODED ;] PDF:E-SYNTAX TTHROWSQ ;
: LZW-CHAIN-IN ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al 9000 [type] u8 VEC:NEW-N {: expected:^ :}
   1234567 9000 0 ?do 1664525 * 1013904223 + $FFFFFFFF and dup 24 rshift >U8 expected i VEC:AT c! loop drop
   al VEC:NEW-BYTES {: armor:^ :}
   2 0 ?do
      expected VEC:BYTES i 3839 a LZW-FIXTURE:LITERALS {: raw:str :}
      raw expected VEC:BYTES i 7 31 LZW-DIRECT {: peak:n :}
      raw armor HEX:ENCODE+ s" >" armor VEC:APPEND
      armor VEC:BYTES s" [/ASCIIHexDecode /LZWDecode]" i true LZW-PARMS expected VEC:BYTES 257 FILTER-PULL drop
      armor 0 VEC:RESIZE-N raw armor PDF-FIXTURE:B85-ENCODE
      armor VEC:BYTES s" [/ASCII85Decode /LZWDecode]" i true LZW-PARMS expected VEC:BYTES 257 FILTER-PULL drop
      armor 0 VEC:RESIZE-N raw armor RLE-ENCODE
      armor VEC:BYTES s" [/RunLengthDecode /LZWDecode]" i true LZW-PARMS expected VEC:BYTES 257 FILTER-PULL drop
      armor 0 VEC:RESIZE-N
      al 76245 [type] u8 VEC:NEW-N {: repeated:^ :} 65 >U8 repeated VEC:SPAN SPAN:FILL
      390 i a LZW-FIXTURE:REPEATED repeated VEC:BYTES i 7 31 LZW-DIRECT peak T=
      390 i a LZW-FIXTURE:REPEATED s" /LZWDecode" i false LZW-PARMS repeated VEC:BYTES 257 FILTER-PULL drop
      s" LZW decoder working arena bytes: " type peak . cr
      expected VEC:BYTES 0 3840 STR:SLICE i 5000 a LZW-FIXTURE:LITERALS i LZW-BAD
   loop ;
: LZW-CASES ( -- )
   ARENA:NEW {: a:^ :} [: a LZW-CHAIN-IN ;] [: a ARENA:RELEASE ;] finally
   CONFIG [: LZW-RANDOM? ;] PROP:CHECK TTRUE
   S\" \x80\x10\x48\x50\x28\x24\x04" s" /LZWDecode" s" ABABABA" FILTER-ONE
   S\" \x80\x10\x40" s" /LZWDecode" BAD-FILTER
   S\" \x20\xc0\x40" s" /LZWDecode" s" A" FILTER-ONE
   S\" \x80\x40\x80\x00" s" /LZWDecode" BAD-FILTER
   S\" \x80\x40\x40\x00" s" /LZWDecode" s" " FILTER-ONE
   S\" \x80\x40\x40" s" /LZWDecode" s" " FILTER-ONE
   S\" \x80\x40\x41" s" /LZWDecode" BAD-FILTER
   S\" \x80\x10\x65\x90\x10" s" /LZWDecode" BAD-FILTER
   S\" \x80\x0b\x60\x50\x22\x0c\x0c\x85\x01" s" /LZWDecode" s" -----A---B" FILTER-ONE ;
: FILTER-CHAIN-IN ( n ^ARENA:arena -- n )
   {: n:n a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al n [type] u8 VEC:NEW-N {: expected:^ :} al VEC:NEW-BYTES {: compressed:^ :} al VEC:NEW-BYTES {: encoded:^ :}
   1234567 n 0 ?do 1664525 * 1013904223 + $FFFFFFFF and dup 24 rshift >U8 expected i VEC:AT c! loop drop
   expected VEC:BYTES compressed ZLIB:DEFLATE-FRAMED
   compressed VEC:BYTES encoded HEX:ENCODE+ s" >" encoded VEC:APPEND
   encoded VEC:BYTES s" [/ASCIIHexDecode /FlateDecode]" s" [null << /Predictor 1 >>]" expected VEC:BYTES 4093 FILTER-PULL {: peak:n :}
   encoded 0 VEC:RESIZE-N compressed VEC:BYTES encoded PDF-FIXTURE:B85-ENCODE
   encoded VEC:BYTES s" [/ASCII85Decode /FlateDecode]" s" [null null]" expected VEC:BYTES 4093 FILTER-PULL peak T=
   encoded 0 VEC:RESIZE-N compressed VEC:BYTES encoded RLE-ENCODE
   encoded VEC:BYTES s" [/RunLengthDecode /FlateDecode]" s" " expected VEC:BYTES 4093 FILTER-PULL peak T=
   peak ;
: FILTER-CHAIN ( n -- n )
   {: n:n :} ARENA:NEW {: a:^ :} [: n a FILTER-CHAIN-IN ;] [: a ARENA:RELEASE ;] finally ;
: ESCAPED-NAMES ( -- )
   s" /A#2342" s" /A#42" PDF:NAME= TTRUE
   s" /A#42" s" /A#42" PDF:NAME= 0= TTRUE
   s" /A#42" s" /AB" PDF:NAME= TTRUE
   s" /A#4G" s" /A#4G" PDF:NAME= TTRUE s" /A#" s" /A#" PDF:NAME= TTRUE s" /C#4" s" /C#4" PDF:NAME= TTRUE ;
: FILTERS ( -- )
   LZW-CASES
   FILTER-DIRECT 32769 FILTER-CHAIN 262145 FILTER-CHAIN 2dup T=
   s" armored Flate working arena bytes: " type . . cr ;
\ A dictionary that the end of the file leaves open.
: OPEN-DICTIONARY ( ^ARENA:arena -- )
   {: a:^ :}
   [: S\" %PDF-1.5\n1 0 obj\n<< /Type /XRef /DecodeParms <<\nstartxref\n9\n%%EOF\n"
      a PDF:INDEX drop ;] PDF:E-SYNTAX TTHROWSQ ;
\ What follows the last %%EOF is passed over. A startxref there leads to no
\ table, and the last object of each number is then the file's.
: TAILS ( ^ARENA:arena -- )
   {: a:^ :} a PDF-FIXTURE:REVISED nip {: source:^ width:n :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   S\" x\x00%%EOF </html> startxre" source VEC:APPEND
   source VEC:BYTES a PDF:INDEX c width EFFECTIVE? TTRUE
   S\" \nstartxref\n9" source VEC:APPEND
   source VEC:BYTES a PDF:INDEX c PAGE-WIDTH width T= ;
: LINEARIZED ( ^ARENA:arena -- )
   {: a:^ :} a false PDF-FIXTURE:LINEARIZED {: linear:^ fresh:^ width:n :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   linear VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix c width EFFECTIVE? TTRUE
   ix [: REVISED-PAGE? 0= if PDF:E-SYNTAX throw then ;] PDF:PAGES-EACH 2 T=
   fresh VEC:BYTES a PDF:INDEX c width EFFECTIVE? TTRUE
   a true PDF-FIXTURE:LINEARIZED 2drop {: cyclic:^ :}
   cyclic VEC:BYTES a PDF:INDEX [: REVISED-PAGE? 0= if PDF:E-SYNTAX throw then ;] PDF:PAGES-EACH 2 T= ;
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
   BOUNDARIES? TTRUE
   FILTERS ESCAPED-NAMES
   ARENA:NEW {: a:^ :} [: a OPEN-DICTIONARY a TAILS a LINEARIZED a REPEATED ;] [: a ARENA:RELEASE ;] finally
   CONFIG [: CONTENTS? ;] PROP:CHECK TTRUE
   CONFIG [: LEX-GENERATE? ;] PROP:CHECK TTRUE
   EVERY-SPLIT? TTRUE LEX-LIFETIME? TTRUE CONTENT-LEX? TTRUE
   100000 false FRAGMENT-LIFETIME? TTRUE 100000 true FRAGMENT-LIFETIME? TTRUE CONTENT-FRAGMENTS? TTRUE SPOOL-REUSE? TTRUE
   CONFIG [: OPS-GENERATE? ;] PROP:CHECK TTRUE STREAM-LARGE? TTRUE
   CONFIG [: STRINGS-GENERATE? ;] PROP:CHECK TTRUE
   CONFIG [: LITERAL-GENERATE? ;] PROP:CHECK TTRUE
   LITERAL-FORMS? TTRUE OPS-ERRORS? TTRUE DECODE-FORMS? TTRUE DECODE-BOUND? TTRUE
   CONFIG [: TEXT-GENERATE? ;] PROP:CHECK TTRUE TEXT-STATE? TTRUE TEXT-ERRORS? TTRUE UNBALANCED TEXT-LIFETIME? TTRUE DASH-MEMORY
   CONFIG [: CHECKED? ;] PROP:CHECK TTRUE CHECKED-FORMS? TTRUE TAGGED-STREAM? TTRUE
   CMAP-FORMS? TTRUE CONFIG [: CMAP-GENERATE? ;] PROP:CHECK TTRUE
   CONFIG [: FONT-GENERATE? ;] PROP:CHECK TTRUE
   CMAP-ERRORS? TTRUE ANSI-SOURCE? TTRUE UNMAPPED-CASES
   CONFIG [: CID-GENERATE? ;] PROP:CHECK TTRUE CID-LARGE? TTRUE
   CONFIG [: FORM-GENERATE? ;] PROP:CHECK TTRUE FORM-CYCLE? TTRUE
   CONFIG [: PAINT-GENERATE? ;] PROP:CHECK TTRUE FORM-PAINT? TTRUE PAINT-LIFETIME? TTRUE
   CONFIG [: IMAGE-GENERATE? ;] PROP:CHECK TTRUE IMAGE-LIFETIME? TTRUE
   CONFIG [: METRIC-GENERATE? ;] PROP:CHECK TTRUE
   CONFIG [: SFNT? ;] PROP:CHECK TTRUE SFNT-CASES
   CONFIG [: PAGE-GEOMETRY? ;] PROP:CHECK TTRUE
   CONFIG [: SHARED-FONT? ;] PROP:CHECK TTRUE 1000 false SHARED-FONT-CASE TTRUE 1000 true SHARED-FONT-CASE TTRUE
   GEOMETRY-TESTS POSTSCRIPT-TESTS NAME-CHECK T-REPORT ;
RUN
;package
