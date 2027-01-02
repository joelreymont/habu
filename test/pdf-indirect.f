\ A dictionary or an array may hold any value as a reference (ISO 32000-2,
\ 7.3.10): each document here reads the same with one value moved to an object
\ of its own, and a value that leads to no direct object is an error.
require test/pdf-fixture.f
require test/jpeg-fixture.f
require test/lzw-fixture.f
require src/lib/pdf.f
require src/lib/pdf-font.f
require src/lib/pdf-text.f
require src/lib/pdf-graphics.f
require src/lib/pdf-image.f
require src/lib/pdf-render.f
require src/lib/raster.f
require src/lib/cursor.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/hex.f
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
: PIXELS+ ( ^RASTER:surface ^VEC:vector<u8> -- )
   {: s:^ out:^ :} s RASTER:PIXELS {: bytes:str w:n h:n stride:n :} bytes out VEC:APPEND ;
: PICTURE ( ^PDF:index ^PDF:page ^ARENA:arena ^VEC:vector<u8> -- )
   {: ix:^ p:^ a:^ out:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts 200 a PDF-RENDER:PAGE out PIXELS+ ;]
   [: fonts PDF-FONT:CLOSE ;] finally ;
\ The pages, widths, metrics, glyph bounds, text and pixels of a document, or
\ its pages drawn, which alone reads graphics states and annotations.
: PAGES ( str bool ^ARENA:arena ^VEC:vector<u8> -- )
   {: doc:str drawn:bool a:^ out:^ :} doc a PDF:INDEX {: ix:^ :}
   ix [: ix swap a out drawn if PICTURE else PAGE then ;] PDF:PAGES-EACH out N+ ;
: READING ( str bool ^VEC:vector<u8> -- )
   {: doc:str drawn:bool out:^ :} out 0 VEC:RESIZE-N ARENA:NEW {: a:^ :}
   [: doc drawn a out PAGES ;] [: a ARENA:RELEASE ;] finally ;

STRUCTURE bench DERIVE addr
   FIELD direct ^VEC:vector<u8>
   FIELD moved ^VEC:vector<u8>
   FIELD null ^VEC:vector<u8>
   FIELD doc str
   FIELD drawn bool
   FIELD arena ^ARENA:arena
;STRUCTURE
: SUBJECT! ( ^VEC:vector<u8> bool ^bench -- )
   {: doc:^ drawn:bool t:^ :} doc VEC:BYTES t BENCH-DOC ! drawn t BENCH-DRAWN !
   t BENCH-DOC @ drawn t BENCH-DIRECT @ READING ;
: DOC! ( ^VEC:vector<u8> ^bench -- ) {: t:^ :} false t SUBJECT! ;
: PICTURE! ( ^VEC:vector<u8> ^bench -- ) {: t:^ :} true t SUBJECT! ;
\ The document with OLD of object ID made FRESH and object 99 holding BODY.
: UPDATED ( n str str str ^bench ^VEC:vector<u8> -- )
   {: id:n old:str fresh:str body:str t:^ out:^ :}
   t BENCH-DOC @ id old fresh body t BENCH-ARENA @ PDF-FIXTURE:UPDATED
   t BENCH-DRAWN @ out READING ;
: LABEL ( n str -- )
   {: id:n fresh:str :}
   SB-RESET id FMT:SB-INT s"  0 obj " SB-APPEND fresh SB-APPEND SB$ T-LABEL ;
\ An object stream that cannot be read leaves the file without a root.
: REFUSES ( n str str str ^bench -- )
   {: id:n old:str fresh:str body:str t:^ :} id fresh LABEL
   [: id old fresh body t t BENCH-MOVED @ UPDATED ;] catch {: code:n :}
   code PDF:E-REFERENCE = code PDF:E-SYNTAX = or TTRUE ;
: OUTCOME ( n str str str ^bench ^VEC:vector<u8> -- n )
   {: id:n old:str fresh:str body:str t:^ out:^ :}
   [: id old fresh body t out UPDATED ;] catch dup 0<> if out 0 VEC:RESIZE-N then ;
\ A reference to an object that is nowhere reads as one to null.
: NOWHERE ( n str str ^bench -- )
   {: id:n old:str fresh:str t:^ :} id fresh LABEL
   id old fresh s" null" t t BENCH-NULL @ OUTCOME id old fresh s" " t t BENCH-MOVED @ OUTCOME T=
   id fresh LABEL t BENCH-MOVED @ VEC:BYTES t BENCH-NULL @ VEC:BYTES STR:= TTRUE ;
: SAME ( n str str str ^bench -- )
   {: id:n old:str fresh:str body:str t:^ :} id fresh LABEL
   [: id old fresh body t t BENCH-MOVED @ UPDATED ;] catch 0 T=
   id fresh LABEL t BENCH-MOVED @ VEC:BYTES t BENCH-DIRECT @ VEC:BYTES STR:= TTRUE ;
\ Object 4 is each document's page contents.
: MOVED ( n str str str ^bench -- )
   {: id:n old:str fresh:str body:str t:^ :} id old fresh body t SAME
   id old fresh s" 4 0 R" t REFUSES
   id old fresh s" 99 0 R" t REFUSES
   id old fresh t NOWHERE ;
\ VALUE moves from where it follows BEFORE.
: AFTER ( n str str ^bench -- )
   {: id:n before:str value:str t:^ :} t BENCH-ARENA @ {: a:^ :}
   SB-RESET before SB-APPEND value SB-APPEND SB$ a ARENA:COPY {: old:str :}
   SB-RESET before SB-APPEND s"  99 0 R" SB-APPEND SB$ a ARENA:COPY {: fresh:str :}
   id old fresh value t MOVED ;
: KEY ( n str str ^bench -- )
   {: id:n key:str value:str t:^ :}
   SB-RESET key SB-APPEND s"  " SB-APPEND SB$ t BENCH-ARENA @ ARENA:COPY {: before:str :}
   id before value t AFTER ;
: CONTENTS-KEYS ( ^bench -- )
   {: t:^ :} t BENCH-ARENA @ {: a:^ :}
   s" BT /F1 10 Tf (ABC) Tj ET" s" " 1 0 a PDF-FIXTURE:FONT-DOCUMENT t DOC!
   4 s" /Filter" s" /FlateDecode" t KEY 4 s" /Predictor" s" 1" t KEY
   4 s" /DecodeParms" s" << /Predictor 1 >>" t KEY
   s" BT /F1 10 Tf (ABC) Tj ET" s" " 5 0 a PDF-FIXTURE:FONT-DOCUMENT t DOC!
   4 s" /Filter" s" [/FlateDecode]" t KEY 4 s" /Filter [" s" /FlateDecode" t AFTER
   4 s" /DecodeParms" s" [null]" t KEY 4 s" /DecodeParms [" s" null" t AFTER ;
: PAGE-KEYS ( ^bench -- )
   {: t:^ :}
   s" BT /F1 10 Tf (ABC) Tj ET" s" " 0 0 t BENCH-ARENA @ PDF-FIXTURE:FONT-DOCUMENT t DOC!
   2 s" /Type" s" /Pages" t KEY 2 s" /Kids" s" [ 3 0 R ]" t KEY
   3 s" /Type" s" /Page" t KEY 3 s" /MediaBox [0 0 " s" 200" t AFTER
   8 s" /Subtype" s" /Type1" t KEY 8 s" /BaseFont" s" /Helvetica" t KEY
   8 s" /FirstChar" s" 65" t KEY 8 s" /LastChar" s" 67" t KEY
   8 s" /Encoding" s" /WinAnsiEncoding" t KEY 9 s" [500 " s" 600" t AFTER
   9 s" [500 600" S\" [500 99%\n0 % R\n R" s" 600" t MOVED ;
\ A box, Rotate or Resources that leads to null is as if not written.
: NULLS ( ^bench -- )
   {: t:^ :} 0 t BENCH-ARENA @ PDF-FIXTURE:KNOCKOUT-RESOURCES t DOC!
   3 s" /Contents" s" /Resources 99 0 R /Contents" s" null" t MOVED
   3 s" /Contents" s" /CropBox 99 0 R /Contents" s" null" t MOVED
   3 s" /MediaBox [0 0 200 200]" s" " s" " t t BENCH-DIRECT @ UPDATED
   3 s" /MediaBox [0 0 200 200]" s" /MediaBox 99 0 R" s" null" t MOVED
   3 t BENCH-ARENA @ PDF-FIXTURE:KNOCKOUT-RESOURCES t DOC!
   3 s" /Contents" s" /Rotate 99 0 R /Contents" s" null" t MOVED
   1 t BENCH-ARENA @ PDF-FIXTURE:KNOCKOUT-RESOURCES t DOC!
   10 s" /BBox" s" /Resources 99 0 R /BBox" s" null" t MOVED ;
: FORM-KEYS ( ^bench -- )
   {: t:^ :} 0 false t BENCH-ARENA @ PDF-FIXTURE:FORM-DOCUMENT t DOC!
   8 s" /MissingWidth" s" 500" t KEY 10 s" /Subtype" s" /Form" t KEY
   10 s" /BBox [0 0 " s" 100" t AFTER 10 s" /Matrix [2 0 0 3 " s" 10" t AFTER ;
: TRUETYPE-KEYS ( str ^bench -- )
   {: font:str t:^ :}
   font 32 s" << /BaseEncoding /WinAnsiEncoding >>" s" BT /F1 10 Tf (Aj) Tj ET" s" " t BENCH-ARENA @
   PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT t DOC!
   8 s" /Subtype" s" /TrueType" t KEY 8 s" /BaseEncoding" s" /WinAnsiEncoding" t KEY
   11 s" /Flags" s" 32" t KEY 11 s" /Ascent" s" 750" t KEY 11 s" /Descent" s" -250" t KEY ;
: TYPE1-KEYS ( ^bench -- )
   {: t:^ :} t BENCH-ARENA @ {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: otf:^ :}
   s" /usr/share/fonts/opentype/urw-base35/NimbusSans-Regular.otf" otf FS:READ-FILE+ TTRUE
   otf VEC:BYTES PDF-FIXTURE:CFF-DATA 0 3839 a LZW-FIXTURE:LITERALS
   s" " s" BT /F1 10 Tf (AB) Tj ET" s" " false s" /FontFile3"
   s"  /Subtype /Type1C /Filter [/LZWDecode] /DecodeParms [<< /Predictor 1 /EarlyChange 0 >>]"
   a PDF-FIXTURE:POSTSCRIPT-DOCUMENT t DOC!
   14 s" /Subtype" s" /Type1C" t KEY
   14 s" /Filter" s" [/LZWDecode]" t KEY 14 s" /Filter [" s" /LZWDecode" t AFTER
   14 s" /DecodeParms" s" [<< /Predictor 1 /EarlyChange 0 >>]" t KEY
   14 s" /DecodeParms [" s" << /Predictor 1 /EarlyChange 0 >>" t AFTER
   14 s" /Predictor" s" 1" t KEY 14 s" /EarlyChange" s" 0" t KEY ;
: CID-KEYS ( str ^bench -- )
   {: font:str t:^ :} t BENCH-ARENA @ {: a:^ :}
   s" BT /F1 10 Tf <0001000B0024> Tj ET"
   s" 1 begincodespacerange <0000><FFFF> endcodespacerange 3 beginbfchar <0001><0041> <000B><0043> <0024><0042> endbfchar"
   {: body:str unicode:str :}
   body unicode 0 0 a PDF-FIXTURE:CID-DOCUMENT t DOC!
   8 s" /Subtype" s" /Type0" t KEY 8 s" /Encoding" s" /Identity-H" t KEY
   9 s" /Subtype" s" /CIDFontType2" t KEY 9 s" /DW" s" 900" t KEY
   9 s" /W [" s" 10" t AFTER 9 s" /W [10 " s" 12" t AFTER 9 s" /W [10 12 " s" 700" t AFTER
   9 s" 700 1 " s" [500 600]" t AFTER 9 s" 700 1 [" s" 500" t AFTER
   s" BT /F1 10 Tf <0001> Tj ET" font s" " 1 a PDF-FIXTURE:CID-GEOMETRY-CONTENT t DOC!
   9 s" /CIDToGIDMap" s" /Identity" t KEY ;
\ More than 254 literals, so the two values of EarlyChange read them apart.
: ARMORED ( str ^ARENA:arena -- str )
   {: bytes:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   bytes 0 3839 a LZW-FIXTURE:LITERALS out HEX:ENCODE+ s" >" out VEC:APPEND out VEC:BYTES ;
\ Object 8 is ARMORED, and PARMS are the parameters of its second filter.
: CHAIN-KEYS ( str ^bench -- )
   {: parms:str t:^ :}
   8 s" /Filter" s" [/ASCIIHexDecode /LZWDecode]" t KEY
   8 s" /Filter [" s" /ASCIIHexDecode" t AFTER
   8 s" /Filter [/ASCIIHexDecode " s" /LZWDecode" t AFTER
   SB-RESET s" [null " SB-APPEND parms SB-APPEND s" ]" SB-APPEND SB$ t BENCH-ARENA @ ARENA:COPY {: both:str :}
   8 s" /DecodeParms" both t KEY
   8 s" /DecodeParms [" s" null" t AFTER
   8 s" /DecodeParms [null " parms t AFTER
   8 s" /Predictor" s" 1" t KEY 8 s" /EarlyChange" s" 0" t KEY ;
: FORM-CHAIN ( ^bench -- )
   {: t:^ :} t BENCH-ARENA @ {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: body:^ :}
   20 0 ?do i 10 * body N+ s" 0 5 90 re f " body VEC:APPEND loop
   s" /Fm Do" s" " s" " s" "
   s" /Filter [/ASCIIHexDecode /LZWDecode] /DecodeParms [null << /Predictor 1 /EarlyChange 0 >>]"
   body VEC:BYTES a ARMORED a PDF-FIXTURE:PAINT-DOCUMENT t PICTURE!
   s" << /Predictor 1 /EarlyChange 0 >>" t CHAIN-KEYS ;
: TYPE3-KEYS ( ^bench -- )
   {: t:^ :}
   s" BT /F1 10 Tf (AB) Tj ET" s" 500 0 0 0 500 650 d1 0 0 500 650 re f" s" 650 0 0 0 500 650 d1 0 0 500 300 re f"
   s" [0.001 0 0 0.001 0 0]" s" [0 0 500 650]" t BENCH-ARENA @ PDF-FIXTURE:TYPE3-DOCUMENT t DOC!
   8 s" /FontMatrix [" s" 0.001" t AFTER 8 s" /FontBBox [0 0 " s" 500" t AFTER
   8 s" /Differences [" s" 65" t AFTER 8 s" /Differences [65 /A " s" /B" t AFTER ;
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
   8 s" /Subtype" s" /Image" t KEY 8 s" /ColorTransform" s" 0" t KEY
   8 s" /Filter" s" /DCTDecode" t KEY ;
: IMAGE! ( str str ^bench -- )
   {: raw:str dict:str t:^ :}
   s" /Im Do" raw dict false t BENCH-ARENA @ PDF-FIXTURE:IMAGE-PAINT-DOCUMENT t DOC! ;
: JPEG-KEYS ( ^bench -- )
   {: t:^ :} 8 8 3 80 t BENCH-ARENA @ JPEG-FIXTURE:GRAY VEC:BYTES {: jpeg:str :}
   jpeg s" /Width 8 /Height 8 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter [/DCTDecode] /DecodeParms [<< /ColorTransform 0 >>]" t IMAGE!
   8 s" /Filter" s" [/DCTDecode]" t KEY 8 s" /Filter [" s" /DCTDecode" t AFTER
   8 s" /DecodeParms" s" [<< /ColorTransform 0 >>]" t KEY
   8 s" /DecodeParms [" s" << /ColorTransform 0 >>" t AFTER
   jpeg s" /Width 8 /Height 8 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /DCTDecode /DecodeParms [null]" t IMAGE!
   8 s" /DecodeParms [" s" null" t AFTER ;
\ One white row of the default 1728 columns and the six codes that end it.
: FAX-KEYS ( ^bench -- )
   {: t:^ :} S\" \x4D\x9A\x80\x08\x00\x80\x08\x00\x80\x08\x00\x80"
   s" /Width 1728 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter [/CCITTFaxDecode] /DecodeParms [null]" t IMAGE!
   8 s" /Filter [" s" /CCITTFaxDecode" t AFTER 8 s" /DecodeParms [" s" null" t AFTER ;
: IMAGE-CHAIN ( ^bench -- )
   {: t:^ :} t BENCH-ARENA @ {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: samples:^ :}
   512 0 ?do i 7 * 255 and >U8 samples VEC:PUSH c! loop
   samples VEC:BYTES a ARMORED
   s" /Width 16 /Height 32 /ColorSpace /DeviceGray /BitsPerComponent 8 /Filter [/ASCIIHexDecode /LZWDecode] /DecodeParms [null << /Predictor 1 /EarlyChange 0 >>]" t IMAGE!
   s" << /Predictor 1 /EarlyChange 0 >>" t CHAIN-KEYS ;
: INDEXED-KEYS ( ^bench -- )
   {: t:^ :}
   s" /Im Do" S\" \x1B" s" /Width 4 /Height 1 /ColorSpace [/Indexed /DeviceGray 3 <004080FF>] /BitsPerComponent 2 /Decode [3 0] /Mask [0 1]"
   false t BENCH-ARENA @ PDF-FIXTURE:IMAGE-PAINT-DOCUMENT t DOC!
   8 s" /ColorSpace [" s" /Indexed" t AFTER
   8 s" /Decode [" s" 3" t AFTER 8 s" /Mask [0 " s" 1" t AFTER ;
: DECODE-KEYS ( ^bench -- )
   {: t:^ :} t BENCH-ARENA @ {: a:^ :}
   s" /Im Do" S\" \x1B" s" /Width 1 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 2 /Decode [1 0 0 0.6 0.2 0.8]"
   false a PDF-FIXTURE:IMAGE-PAINT-DOCUMENT t DOC!
   8 s" /Decode [1 0 0 " s" 0.6" t AFTER
   s" /Im Do" S\" \x50" s" /Width 4 /Height 1 /ImageMask true /BitsPerComponent 1 /Decode [1 0]"
   false a PDF-FIXTURE:IMAGE-PAINT-DOCUMENT t PICTURE!
   8 s" /Decode [" s" 1" t AFTER ;
: STATE-KEYS ( ^bench -- )
   {: t:^ :}
   s" /S gs 4 w 10 100 m 190 100 l S" s" " s" "
   s" /ExtGState << /S << /BM [/Normal /Compatible] /D [[30 20] 10] >> >>" s" " s" "
   t BENCH-ARENA @ PDF-FIXTURE:PAINT-DOCUMENT t PICTURE!
   3 s" /BM [" s" /Normal" t AFTER 3 s" /D [" s" [30 20]" t AFTER
   3 s" /D [[30 " s" 20" t AFTER 3 s" /D [[30 20] " s" 10" t AFTER ;
: ANNOTATION-KEYS ( ^bench -- )
   {: t:^ :}
   s" [6 0 R]" s" << /Type /Annot /Subtype /Link /Rect [0 0 200 200] /C [1 0 0] /Border [0 0 0] >>"
   t BENCH-ARENA @ PDF-FIXTURE:ANNOTATED t PICTURE!
   5 s" [" s" [99 0 R " s" null" t MOVED
   6 s" /Rect [0 0 " s" 200" t AFTER 6 s" /C [" s" 1" t AFTER 6 s" /Border [0 0 " s" 0" t AFTER ;
\ The last case's Length is the number the stream itself holds.
: OBJECT-STREAM-KEYS ( ^bench -- )
   {: t:^ :} t BENCH-ARENA @ {: a:^ :}
   a PDF-FIXTURE:OBJECT-STREAM-DOCUMENT {: doc:^ len:n :} doc t DOC!
   SB-RESET len FMT:SB-INT SB$ a ARENA:COPY {: length:str :}
   5 s" /Type" s" /ObjStm" t KEY 5 s" /N" s" 3" t KEY
   5 s" /First" s" 14" t KEY 5 s" /Length" length t KEY
   5 s" /Filter" s" [/FlateDecode]" t KEY 5 s" /Filter [" s" /FlateDecode" t AFTER
   5 s" /DecodeParms" s" [<< /Predictor 1 >>]" t KEY
   5 s" /DecodeParms [" s" << /Predictor 1 >>" t AFTER 5 s" /Predictor" s" 1" t KEY
   SB-RESET s" /Length " SB-APPEND length SB-APPEND SB$ a ARENA:COPY {: old:str :}
   5 old s" /Length 4 0 R" s" null" t SAME ;
: FONT$ ( ^ARENA:arena -- str )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" /usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" dup FS:FILE? 0= if
      drop s" /usr/share/fonts/TTF/DejaVuSans.ttf" then
   v FS:READ-FILE+ TTRUE v VEC:BYTES ;
: KEYS ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al [type] bench ALLOC:NEW {: t:^ :} a t BENCH-ARENA !
   al VEC:NEW-BYTES t BENCH-DIRECT ! al VEC:NEW-BYTES t BENCH-MOVED ! al VEC:NEW-BYTES t BENCH-NULL !
   a FONT$ {: font:str :}
   t CONTENTS-KEYS t FORM-CHAIN t OBJECT-STREAM-KEYS
   t PAGE-KEYS t NULLS t FORM-KEYS font t TRUETYPE-KEYS t TYPE1-KEYS
   font t CID-KEYS t TYPE3-KEYS font t CMAP-KEYS
   t IMAGE-KEYS t JPEG-KEYS t FAX-KEYS t IMAGE-CHAIN t INDEXED-KEYS t DECODE-KEYS t STATE-KEYS t ANNOTATION-KEYS ;
: RUN ( -- )
   ARENA:NEW {: a:^ :} [: a KEYS ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
