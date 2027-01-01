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
: CFF ( ^ARENA:arena -- str )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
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
   S\" \x00\x00\x11\x03\x85" v VEC:APPEND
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
: GLYPHS ( ^PDF:index ^PDF:page ^PDF-FONT:fonts ^ARENA:arena -- )
   {: ix:^ p:^ fonts:^ a:^ :}
   s" /F1" p PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE {: id:n :}
   fonts id 17 PDF-FONT:GLYPH-BOUNDS TTRUE 1000 T= 600 T= 400 T= 0 T= 0 T=
   fonts id 901 PDF-FONT:GLYPH-BOUNDS TTRUE 1000 T= 300 T= 200 T= 0 T= 0 T=
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   ix p [: fonts PDF-FONT:RESOLVE ;] [: drop fonts text PDF-FONT:SHOW+ ;] PDF-TEXT:TEXT-EACH
   text VEC:BYTES s" AB" STR:= TTRUE
   ix p fonts 200 a PDF-RENDER:PAGE RASTER:PIXELS {: rgba:str w:n h:n stride:n :}
   w 200 T= h 200 T=
   200 0 do 200 0 do
      i 10 >= i 50 < and j 120 >= and j 180 < and
      i 60 >= i 80 < and j 150 >= and j 180 < and or
      if 0 else 255 then {: expected:n :}
      rgba STR:DATA j stride * + i 4 * + {: px:^ :}
      px c@ expected = px 1+ c@ expected = and px 2 + c@ expected = and px 3 + c@ 255 = and
      0= if PDF:E-SYNTAX throw then
   loop loop ;
: PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts a GLYPHS ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: DOCUMENT ( str bool ^ARENA:arena -- )
   {: font:str compressed:bool a:^ :}
   s" BT /F1 100 Tf 1 0 0 1 10 20 Tm <00110385> Tj ET" font compressed a PDF-FIXTURE:CID-CFF-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a PAGE ;] PDF:PAGES-EACH 1 T= ;
: RUN ( -- )
   ARENA:NEW {: a:^ :} a CFF FONT:OPEN-POSTSCRIPT {: face:FONT:font :}
   face FONT:POSTSCRIPT-KIND 3 T=
   face 17 FONT:GLYPH-BOUNDS TTRUE 1000 T= 600 T= 400 T= 0 T= 0 T=
   face 901 FONT:GLYPH-BOUNDS TTRUE 1000 T= 300 T= 200 T= 0 T= 0 T=
   face 1 FONT:GLYPH-BOUNDS TFALSE 2drop 2drop drop
   face FONT:CLOSE a CFF false a DOCUMENT a CFF true a DOCUMENT a ARENA:RELEASE T-REPORT ;
RUN
;package
