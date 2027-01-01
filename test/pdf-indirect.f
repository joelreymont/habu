\ A dictionary may hold any value as a reference (ISO 32000-2, 7.3.10): each
\ document here reads the same with one value moved to an object of its own,
\ and a value that leads to no direct object is an error.
require test/pdf-fixture.f
require test/jpeg-fixture.f
require src/lib/pdf.f
require src/lib/pdf-font.f
require src/lib/pdf-text.f
require src/lib/pdf-graphics.f
require src/lib/pdf-image.f
require src/lib/cursor.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fmath.f
require src/lib/test/assert.f

package PDF-INDIRECT-TEST
private
: N+ ( n ^VEC:vector<u8> -- )
   {: n:n out:^ :} n FMT:INT$ out VEC:APPEND s"  " out VEC:APPEND ;
: R+ ( r ^VEC:vector<u8> -- )
   {: r:r out:^ :} r 1000.0 f* FMATH:FROUND out N+ ;
: BOUNDS+ ( ^PDF-FONT:fonts n n ^VEC:vector<u8> -- )
   {: fonts:^ id:n code:n out:^ :}
   fonts id code PDF-FONT:GLYPH-BOUNDS {: x0:n y0:n x1:n y1:n units:n known:bool :}
   known if x0 out N+ y0 out N+ x1 out N+ y1 out N+ units out N+ then ;
: GLYPH+ ( str n r r r ^PDF-FONT:fonts n ^VEC:vector<u8> -- )
   {: text:str code:n at:r width:r advance:r fonts:^ id:n out:^ :}
   text out VEC:APPEND code out N+ at out R+ width out R+ advance out R+
   fonts id code out BOUNDS+ ;
: METRICS+ ( ^PDF-FONT:fonts n ^VEC:vector<u8> -- )
   {: fonts:^ id:n out:^ :}
   fonts id PDF-FONT:METRICS {: name:str ascent:r descent:r known:bool :}
   name out VEC:APPEND known if ascent out R+ descent out R+ then ;
: PLACE+ ( PDF-GRAPHICS:matrix ^VEC:vector<u8> -- )
   {: m:PDF-GRAPHICS:matrix out:^ :}
   m 0.0 0.0 PDF-GRAPHICS:POINT {: x:r y:r :} x out R+ y out R+
   m 1.0 1.0 PDF-GRAPHICS:POINT {: x1:r y1:r :} x1 out R+ y1 out R+ ;
: SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix fonts:^ out:^ :}
   g PDF--TEXT-TEXT--STATE:FONT @ {: id:n :} m out PLACE+ fonts id out METRICS+
   raw g fonts [: fonts id out GLYPH+ ;] PDF-FONT:GLYPHS-EACH ;
: TILE+ ( str n n n n ^VEC:vector<u8> -- )
   {: bytes:str x:n y:n w:n h:n out:^ :}
   x out N+ y out N+ w out N+ h out N+ bytes out VEC:APPEND ;
: IMAGE ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF:index ^PDF-GRAPHICS:colour ^VEC:vector<u8> -- )
   {: image:PDF-TEXT:image m:PDF-GRAPHICS:matrix ix:^ colour:^ out:^ :}
   m out PLACE+ ix image colour [: out TILE+ ;] PDF-IMAGE:TILES ;
: VISIT ( ^PDF:index ^PDF:page ^PDF-FONT:fonts ^PDF-GRAPHICS:colour ^VEC:vector<u8> -- )
   {: ix:^ p:^ fonts:^ colour:^ out:^ :}
   ix p [: fonts PDF-FONT:RESOLVE ;] [: fonts out SHOW ;] [: drop drop 2drop ;]
   [: ix colour out IMAGE ;] [: drop ;] PDF-TEXT:PAGE-VISIT-STREAMED ;
: PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^VEC:vector<u8> -- )
   {: ix:^ p:^ a:^ out:^ :} a ARENA:ALLOCATOR {: al:^ :}
   ix p al [type] CURSOR:cursor ALLOC:NEW PDF-GRAPHICS:PAGE-MATRIX
   {: m:PDF-GRAPHICS:matrix w:r h:r :} m out PLACE+ w out R+ h out R+
   ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts al [type] PDF-GRAPHICS:colour ALLOC:NEW out VISIT ;]
   [: fonts PDF-FONT:CLOSE ;] finally ;
\ The pages, widths, metrics, glyph bounds, text and pixels of a document.
: PAGES ( str ^ARENA:arena ^VEC:vector<u8> -- )
   {: doc:str a:^ out:^ :} doc a PDF:INDEX {: ix:^ :}
   ix [: ix swap a out PAGE ;] PDF:PAGES-EACH out N+ ;
: READING ( str ^VEC:vector<u8> -- )
   {: doc:str out:^ :} out 0 VEC:RESIZE-N ARENA:NEW {: a:^ :}
   [: doc a out PAGES ;] [: a ARENA:RELEASE ;] finally ;

STRUCTURE bench DERIVE addr
   FIELD direct ^VEC:vector<u8>
   FIELD moved ^VEC:vector<u8>
   FIELD doc str
   FIELD arena ^ARENA:arena
;STRUCTURE
: DOC! ( ^VEC:vector<u8> ^bench -- )
   {: doc:^ t:^ :} doc VEC:BYTES t BENCH-DOC ! t BENCH-DOC @ t BENCH-DIRECT @ READING ;
: LABEL ( n str -- )
   {: id:n fresh:str :}
   SB-RESET id FMT:SB-INT s"  0 obj " SB-APPEND fresh SB-APPEND SB$ T-LABEL ;
: REFUSES ( n str str str ^bench -- )
   {: id:n old:str fresh:str body:str t:^ :} id fresh LABEL
   [: t BENCH-DOC @ id old fresh body t BENCH-ARENA @ PDF-FIXTURE:UPDATED t BENCH-MOVED @ READING ;]
   PDF:E-REFERENCE TTHROWSQ ;
\ Object 4 is each document's page contents.
: MOVED ( n str str str ^bench -- )
   {: id:n old:str fresh:str body:str t:^ :} id fresh LABEL
   [: t BENCH-DOC @ id old fresh body t BENCH-ARENA @ PDF-FIXTURE:UPDATED t BENCH-MOVED @ READING ;] catch 0 T=
   id fresh LABEL t BENCH-MOVED @ VEC:BYTES t BENCH-DIRECT @ VEC:BYTES STR:= TTRUE
   id old fresh s" 4 0 R" t REFUSES
   id old fresh s" 99 0 R" t REFUSES
   id old fresh s" " t REFUSES ;
: KEY ( n str str ^bench -- )
   {: id:n key:str value:str t:^ :} t BENCH-ARENA @ {: a:^ :}
   SB-RESET key SB-APPEND s"  " SB-APPEND value SB-APPEND SB$ a ARENA:COPY {: old:str :}
   SB-RESET key SB-APPEND s"  99 0 R" SB-APPEND SB$ a ARENA:COPY {: fresh:str :}
   id old fresh value t MOVED ;
: PAGE-KEYS ( ^bench -- )
   {: t:^ :}
   s" BT /F1 10 Tf (ABC) Tj ET" s" " 0 0 t BENCH-ARENA @ PDF-FIXTURE:FONT-DOCUMENT t DOC!
   1 s" /Type" s" /Catalog" t KEY
   2 s" /Type" s" /Pages" t KEY 2 s" /Count" s" 1" t KEY 2 s" /Kids" s" [ 3 0 R ]" t KEY
   3 s" /Type" s" /Page" t KEY
   8 s" /Subtype" s" /Type1" t KEY 8 s" /BaseFont" s" /Helvetica" t KEY
   8 s" /FirstChar" s" 65" t KEY 8 s" /LastChar" s" 67" t KEY
   8 s" /Encoding" s" /WinAnsiEncoding" t KEY ;
: FORM-KEYS ( ^bench -- )
   {: t:^ :} 0 false t BENCH-ARENA @ PDF-FIXTURE:FORM-DOCUMENT t DOC!
   8 s" /MissingWidth" s" 500" t KEY 10 s" /Subtype" s" /Form" t KEY ;
: TRUETYPE-KEYS ( str ^bench -- )
   {: font:str t:^ :}
   font 32 s" << /BaseEncoding /WinAnsiEncoding >>" s" BT /F1 10 Tf (Aj) Tj ET" s" " t BENCH-ARENA @
   PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT t DOC!
   8 s" /Subtype" s" /TrueType" t KEY 8 s" /BaseEncoding" s" /WinAnsiEncoding" t KEY
   11 s" /Flags" s" 32" t KEY 11 s" /Ascent" s" 750" t KEY 11 s" /Descent" s" -250" t KEY ;
: TYPE1-KEYS ( ^bench -- )
   {: t:^ :} t BENCH-ARENA @ {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: otf:^ :}
   s" /usr/share/fonts/opentype/urw-base35/NimbusSans-Regular.otf" otf FS:READ-FILE+ TTRUE
   otf VEC:BYTES PDF-FIXTURE:CFF-DATA s" " s" BT /F1 10 Tf (AB) Tj ET" s" " false
   s" /FontFile3" s"  /Subtype /Type1C" a PDF-FIXTURE:POSTSCRIPT-DOCUMENT t DOC!
   14 s" /Subtype" s" /Type1C" t KEY ;
: CID-KEYS ( str ^bench -- )
   {: font:str t:^ :} t BENCH-ARENA @ {: a:^ :}
   s" BT /F1 10 Tf <00010024> Tj ET"
   s" 1 begincodespacerange <0000><FFFF> endcodespacerange 2 beginbfchar <0001><0041> <0024><0042> endbfchar"
   {: body:str unicode:str :}
   body unicode 0 0 a PDF-FIXTURE:CID-DOCUMENT t DOC!
   8 s" /Subtype" s" /Type0" t KEY 8 s" /Encoding" s" /Identity-H" t KEY
   9 s" /Subtype" s" /CIDFontType2" t KEY 9 s" /DW" s" 900" t KEY
   s" BT /F1 10 Tf <0001> Tj ET" font s" " 1 a PDF-FIXTURE:CID-GEOMETRY-CONTENT t DOC!
   9 s" /CIDToGIDMap" s" /Identity" t KEY ;
: CMAP-KEYS ( str ^bench -- )
   {: font:str t:^ :}
   s" BT /F1 10 Tf <01> Tj ET" font S\" \x00\x00\x00\x24"
   s" 1 begincodespacerange <00><7F> endcodespacerange 1 begincidchar <01> 1 endcidchar"
   s" 1 begincodespacerange <00><7F> endcodespacerange 1 beginbfchar <01><0041> endbfchar"
   s" " t BENCH-ARENA @ PDF-FIXTURE:CID-ENCODING-DOCUMENT t DOC!
   12 s" /Type /CMap" s" /Type /CMap /WMode 99 0 R" s" 0" t MOVED ;
: IMAGE-KEYS ( ^bench -- )
   {: t:^ :} t BENCH-ARENA @ {: a:^ :}
   s" /Im Do" 8 8 3 80 a JPEG-FIXTURE:GRAY VEC:BYTES
   s" /Width 8 /Height 8 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /DCTDecode /DecodeParms << /ColorTransform 0 >>"
   false a PDF-FIXTURE:IMAGE-PAINT-DOCUMENT t DOC!
   8 s" /Subtype" s" /Image" t KEY 8 s" /ColorTransform" s" 0" t KEY ;
: FONT$ ( ^ARENA:arena -- str )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" /usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" dup FS:FILE? 0= if
      drop s" /usr/share/fonts/TTF/DejaVuSans.ttf" then
   v FS:READ-FILE+ TTRUE v VEC:BYTES ;
: KEYS ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al [type] bench ALLOC:NEW {: t:^ :} a t BENCH-ARENA !
   al VEC:NEW-BYTES t BENCH-DIRECT ! al VEC:NEW-BYTES t BENCH-MOVED !
   a FONT$ {: font:str :}
   t PAGE-KEYS t FORM-KEYS font t TRUETYPE-KEYS t TYPE1-KEYS
   font t CID-KEYS font t CMAP-KEYS t IMAGE-KEYS ;
: RUN ( -- )
   ARENA:NEW {: a:^ :} [: a KEYS ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
