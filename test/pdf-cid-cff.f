\ A small complete CID-keyed CFF built from independent Type 2 contours.
require src/lib/font.f
require test/pdf-fixture.f
require src/lib/pdf.f
require src/lib/pdf-font.f
require src/lib/pdf-text.f
require src/lib/pdf-render.f
require src/lib/raster.f
require src/lib/string.f
require src/lib/allocator.f
require src/lib/be.f
require src/lib/vector.f
require src/lib/arena.f
require src/lib/test/assert.f
package CID-CFF-TEST
private
: CFF-AS ( bool ^ARENA:arena -- str )
   {: swapped:bool a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   S\" \x01\x00\x04\x04\x00\x01\x01\x01\x04Toy" v VEC:APPEND
   \ Top DICT: ROS Adobe/Identity/0; charset, CharStrings, FDArray,
   \ FDSelect and CIDCount. Offset arguments use signed 32-bit operands.
   S\" \x00\x01\x01\x01\x29\xF8\x1B\xF8\x1C\x8B\x0C\x1E" v VEC:APPEND
   v VEC:COUNT 1+ {: charset:n :} S\" \x1D\x00\x00\x00\x00\x0F" v VEC:APPEND
   v VEC:COUNT 1+ {: glyphs:n :} S\" \x1D\x00\x00\x00\x00\x11" v VEC:APPEND
   v VEC:COUNT 1+ {: array:n :} S\" \x1D\x00\x00\x00\x00\x0C\x24" v VEC:APPEND
   v VEC:COUNT 1+ {: select:n :} S\" \x1D\x00\x00\x00\x00\x0C\x25" v VEC:APPEND
   S\" \x1D\x00\x00\x03\x86\x0C\x22" v VEC:APPEND
   S\" \x00\x02\x01\x01\x06\x0EAdobeIdentity\x00\x00" v VEC:APPEND
   v VEC:COUNT v charset VEC:AT BE:U32!
   swapped if S\" \x00\x03\x85\x00\x11" else S\" \x00\x00\x11\x03\x85" then v VEC:APPEND
   v VEC:COUNT v glyphs VEC:AT BE:U32!
   \ .notdef; CID17 rectangle 400x600; CID901 rectangle 200x300.
   S\" \x00\x03\x01\x01\x02\x13\x24\x0E" v VEC:APPEND
   S\" \x8B\x8B\x15\xF8\x24\x8B\x8B\xF8\xEC\xFC\x24\x8B\x8B\xFC\xEC\x05\x0E" v VEC:APPEND
   S\" \x8B\x8B\x15\xF7\x5C\x8B\x8B\xF7\xC0\xFB\x5C\x8B\x8B\xFB\xC0\x05\x0E" v VEC:APPEND
   v VEC:COUNT v array VEC:AT BE:U32!
   S\" \x00\x01\x01\x01\x08\x8B\x1D" v VEC:APPEND
   v VEC:COUNT {: private-at:n :} S\" \x00\x00\x00\x00\x12" v VEC:APPEND
   v VEC:COUNT v select VEC:AT BE:U32!
   S\" \x00\x00\x00\x00" v VEC:APPEND
   v VEC:COUNT v private-at VEC:AT BE:U32!
   v VEC:BYTES ;
: CFF ( ^ARENA:arena -- str ) false swap CFF-AS ;
: SUM ( str -- n )
   {: bytes:str :} 0 bytes STR:LEN 4 / 0 ?do bytes STR:DATA i 4 * + BE:U32@ + $FFFFFFFF and loop ;
: TABLE+ ( str str n ^VEC:vector<u8> -- n )
   {: data:str tag:str index:n v:^ :}
   index 16 * 12 + {: row:n :} tag STR:DATA v row VEC:AT 4 BYTE-COPY
   v VEC:COUNT {: offset:n :} offset v row 8 + VEC:AT BE:U32!
   data STR:LEN v row 12 + VEC:AT BE:U32! data v VEC:APPEND
   begin v VEC:COUNT 4 mod 0<> while 0 >U8 v VEC:PUSH c! repeat
   v VEC:BYTES offset v VEC:COUNT offset - STR:SLICE SUM v row 4 + VEC:AT BE:U32! offset ;
: ZEROES ( n ^ARENA:arena -- str )
   {: len:n a:^ :} a ARENA:ALLOCATOR len [type] u8 VEC:NEW-N VEC:BYTES ;
: OTF ( str ^ARENA:arena -- str )
   {: cff:str a:^ :} a ARENA:ALLOCATOR 124 [type] u8 VEC:NEW-N {: v:^ :}
   S\" OTTO\x00\x07\x00\x40\x00\x02\x00\x30" STR:DATA v 0 VEC:AT 12 BYTE-COPY
   cff s" CFF " 0 v TABLE+ drop
   54 a ZEROES {: head:str :} $00010000 head STR:DATA BE:U32!
   $5F0F3CF5 head STR:DATA 12 + BE:U32! 1000 head STR:DATA 18 + BE:U16!
   400 head STR:DATA 40 + BE:U16! 600 head STR:DATA 42 + BE:U16!
   8 head STR:DATA 46 + BE:U16! 2 head STR:DATA 48 + BE:U16!
   head s" head" 1 v TABLE+ {: head-at:n :}
   36 a ZEROES {: hhea:str :} $00010000 hhea STR:DATA BE:U32!
   800 hhea STR:DATA 4 + BE:U16! $FF38 hhea STR:DATA 6 + BE:U16!
   700 hhea STR:DATA 10 + BE:U16! 400 hhea STR:DATA 16 + BE:U16!
   1 hhea STR:DATA 18 + BE:U16! 3 hhea STR:DATA 34 + BE:U16!
   hhea s" hhea" 2 v TABLE+ drop
   S\" \x01\xF4\x00\x00\x01\xF4\x00\x00\x02\xBC\x00\x00" s" hmtx" 3 v TABLE+ drop
   S\" \x00\x00\x50\x00\x00\x03" s" maxp" 4 v TABLE+ drop
   S\" \x00\x00\x00\x00\x00\x06" s" name" 5 v TABLE+ drop
   32 a ZEROES {: post:str :} $00030000 post STR:DATA BE:U32! post s" post" 6 v TABLE+ drop
   $B1B0AFBA v VEC:BYTES SUM - $FFFFFFFF and v head-at 8 + VEC:AT BE:U32! v VEC:BYTES ;
: PAINTED ( ^PDF:index ^PDF:page ^PDF-FONT:fonts ^ARENA:arena -- )
   {: ix:^ p:^ fonts:^ a:^ :} ix p fonts 200 a PDF-RENDER:PAGE RASTER:PIXELS {: rgba:str w:n h:n stride:n :}
   w 200 T= h 200 T=
   200 0 do 200 0 do
      i 10 >= i 50 < and j 120 >= and j 180 < and
      i 60 >= i 80 < and j 150 >= and j 180 < and or
      if 0 else 255 then {: expected:n :}
      rgba STR:DATA j stride * + i 4 * + {: px:^ :}
      px c@ expected = px 1+ c@ expected = and px 2 + c@ expected = and px 3 + c@ 255 = and
      0= if PDF:E-SYNTAX throw then
   loop loop ;
: GLYPHS ( ^PDF:index ^PDF:page ^PDF-FONT:fonts ^ARENA:arena -- )
   {: ix:^ p:^ fonts:^ a:^ :}
   s" /F1" p PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE {: id:n :}
   fonts id 17 PDF-FONT:GLYPH-BOUNDS TTRUE 1000 T= 600 T= 400 T= 0 T= 0 T=
   fonts id 901 PDF-FONT:GLYPH-BOUNDS TTRUE 1000 T= 300 T= 200 T= 0 T= 0 T=
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   ix p [: fonts PDF-FONT:RESOLVE ;] [: drop fonts text PDF-FONT:SHOW+ ;] PDF-TEXT:TEXT-EACH
   text VEC:BYTES s" AB" STR:= TTRUE ix p fonts a PAINTED ;
: PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts a GLYPHS ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: CHECK ( str ^ARENA:arena -- )
   {: doc:str a:^ :} doc a PDF:INDEX {: ix:^ :}
   ix [: ix swap a PAGE ;] PDF:PAGES-EACH 1 T= ;
: SOURCE ( str str bool ^ARENA:arena -- str )
   {: font:str subtype:str compressed:bool a:^ :}
   s" BT /F1 100 Tf 1 0 0 1 10 20 Tm <00110385> Tj ET" font subtype compressed a PDF-FIXTURE:CID-CFF-DOCUMENT
   VEC:BYTES ;
: DOCUMENT ( str str bool ^ARENA:arena -- ) {: a:^ :} a SOURCE a CHECK ;
: INDIRECT-SUBTYPES ( ^ARENA:arena -- )
   {: a:^ :} a CFF s" /CIDFontType0C" false a SOURCE {: doc:str :}
   doc 9 s" /Subtype /CIDFontType0" s" /Subtype 99 0 R" s" /CIDFontType0" a PDF-FIXTURE:UPDATED a CHECK
   doc 14 s" /Subtype /CIDFontType0C" s" /Subtype 99 0 R" s" /CIDFontType0C" a PDF-FIXTURE:UPDATED a CHECK ;
: ENCODED-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts a PAINTED ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: ENCODED ( str str ^ARENA:arena -- )
   {: font:str subtype:str a:^ :}
   s" BT /F1 100 Tf 1 0 0 1 10 20 Tm <00110385> Tj ET" font subtype
   s" 1 begincodespacerange <0000><FFFF> endcodespacerange 2 begincidchar <0011> 1 <0385> 901 endcidchar 1 beginnotdefchar <0011> 17 endnotdefchar"
   false a PDF-FIXTURE:CID-CFF-ENCODED VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a ENCODED-PAGE ;] PDF:PAGES-EACH 1 T= ;
: SECOND-GLYPH ( ^PDF:index ^PDF:page ^PDF-FONT:fonts ^ARENA:arena n -- )
   {: ix:^ p:^ fonts:^ a:^ left:n :}
   ix p fonts 200 a PDF-RENDER:PAGE RASTER:PIXELS {: rgba:str w:n h:n stride:n :}
   w 200 T= h 200 T=
   200 0 do 200 0 do
      i left >= i left 20 + < and j 150 >= and j 180 < and if 0 else 255 then {: expected:n :}
      rgba STR:DATA j stride * + i 4 * + {: px:^ :}
      px c@ expected = px 1+ c@ expected = and px 2 + c@ expected = and px 3 + c@ 255 = and
      0= if PDF:E-SYNTAX throw then
   loop loop
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   ix p [: fonts PDF-FONT:RESOLVE ;] [: drop fonts text PDF-FONT:SHOW+ ;] PDF-TEXT:TEXT-EACH
   text VEC:BYTES s" AB" STR:= TTRUE ;
: SECOND-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena n -- )
   {: ix:^ p:^ a:^ left:n :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts a left SECOND-GLYPH ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: DEFAULT-CID ( ^ARENA:arena -- )
   {: a:^ :} s" BT /F1 100 Tf 1 0 0 1 10 20 Tm <00110385> Tj ET" a CFF s" /CIDFontType0C"
   s" 1 begincodespacerange <0000><FFFF> endcodespacerange 2 begincidchar <0011> 1 <0385> 901 endcidchar"
   false a PDF-FIXTURE:CID-CFF-ENCODED VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a 110 SECOND-PAGE ;] PDF:PAGES-EACH 1 T= ;
: INVISIBLE ( ^ARENA:arena -- )
   {: a:^ :} s" BT /F1 100 Tf 1 0 0 1 10 20 Tm 3 Tr <0011> Tj 0 Tr <0385> Tj ET" a CFF s" /CIDFontType0C"
   s" 1 begincodespacerange <0000><FFFF> endcodespacerange 2 begincidchar <0011> 1 <0385> 901 endcidchar 1 beginnotdefchar <0011> 17 endnotdefchar"
   false a PDF-FIXTURE:CID-CFF-ENCODED VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a 60 SECOND-PAGE ;] PDF:PAGES-EACH 1 T= ;
: SWAPPED-BOUNDS ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: s" /F1" p PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE
      fonts over 17 PDF-FONT:GLYPH-BOUNDS TTRUE 1000 T= 300 T= 200 T= 0 T= 0 T=
      fonts swap 901 PDF-FONT:GLYPH-BOUNDS TTRUE 1000 T= 600 T= 400 T= 0 T= 0 T= ;]
   [: fonts PDF-FONT:CLOSE ;] finally ;
: SWAPPED ( ^ARENA:arena -- )
   {: a:^ :} s" BT /F1 100 Tf <00110385> Tj ET" true a CFF-AS a OTF s" /OpenType" false a PDF-FIXTURE:CID-CFF-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :} ix [: ix swap a SWAPPED-BOUNDS ;] PDF:PAGES-EACH 1 T= ;
: CID-PAIR ( n n -- )
   {: cid:n gid:n :} gid case 0 of cid 0 T= endof 1 of cid 17 T= endof 2 of cid 901 T= endof PDF:E-SYNTAX throw endcase ;
: RUN ( -- )
   ARENA:NEW {: a:^ :} a CFF FONT:OPEN-POSTSCRIPT {: face:FONT:font :}
   face FONT:POSTSCRIPT-KIND 3 T=
   face 17 FONT:GLYPH-BOUNDS TTRUE 1000 T= 600 T= 400 T= 0 T= 0 T=
   face 901 FONT:GLYPH-BOUNDS TTRUE 1000 T= 300 T= 200 T= 0 T= 0 T=
   face 1 FONT:GLYPH-BOUNDS TFALSE 2drop 2drop drop
   face 17 FONT:CID-PRESENT? TTRUE face 1 FONT:CID-PRESENT? TFALSE face 901 FONT:CID-PRESENT? TTRUE
   a CFF a OTF FONT:OPEN-POSTSCRIPT {: wrapped:FONT:font :}
   wrapped FONT:POSTSCRIPT-KIND 4 T=
   wrapped [: CID-PAIR ;] FONT:CID-GIDS-EACH
   wrapped 1 FONT:GLYPH-BOUNDS TTRUE 1000 T= 600 T= 400 T= 0 T= 0 T=
   wrapped 2 FONT:GLYPH-BOUNDS TTRUE 1000 T= 300 T= 200 T= 0 T= 0 T=
   wrapped FONT:CLOSE
   face FONT:CLOSE a CFF s" /CIDFontType0C" false a DOCUMENT a CFF s" /CIDFontType0C" true a DOCUMENT
   a CFF a OTF s" /OpenType" false a DOCUMENT a CFF a OTF s" /OpenType" true a DOCUMENT
   a CFF s" /CIDFontType0C" a ENCODED a CFF a OTF s" /OpenType" a ENCODED
   a INDIRECT-SUBTYPES a SWAPPED a DEFAULT-CID a INVISIBLE a ARENA:RELEASE T-REPORT ;
RUN
;package
