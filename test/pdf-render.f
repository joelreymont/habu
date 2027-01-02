require test/lzw-fixture.f
require src/lib/hex.f
require src/lib/zlib.f
\ Native PDF paint events and actual lossless rendered page bytes.
require test/pdf-fixture.f
require test/jpeg-fixture.f
require test/png-filter-fixture.f
require src/lib/pdf-render.f
require src/lib/pdf-image.f
require src/lib/pdf-image-stream.f
require src/lib/pdf-image-resample.f
require src/lib/pdf-text.f
require src/lib/pdf-graphics.f
require src/lib/span.f
require src/lib/pdf-font.f
require src/lib/pdf-sfnt.f
require src/lib/be.f
require src/lib/font.f
require src/lib/pdf.f
require src/lib/raster.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/fmt.f
require src/lib/fmath.f
require src/lib/fs.f
require src/lib/string.f
require src/lib/webp.f
require src/lib/ieee754.f
require src/lib/test/assert.f

package PDF-RENDER-TEST
private
HB-TARGET-WINDOWS? 0= [if]
EXPORT PDF-IMAGE-RESAMPLE:RESAMPLE-SPOOL
: SPOOL-IN? ( ^PDF:index n n n n ^ARENA:arena -- bool )
   {: ix:^ mw:n mh:n bw:n bh:n a:^ :}
   ix ix 9 0 PDF-REFERENCE:MAKE PDF:ENCODED-STREAM mw 1 8 a PDF-IMAGE-STREAM:OPEN
   mw mh bw bh 8 a PDF-IMAGE-RESAMPLE:OPEN RESAMPLE-SPOOL @ NULL-PTR <> ;
: TEST-SPOOL? ( ^PDF:index n n n n -- bool )
   {: ix:^ mw:n mh:n bw:n bh:n :} ARENA:NEW {: a:^ :}
   [: ix mw mh bw bh a SPOOL-IN? ;] [: a ARENA:RELEASE ;] finally ;
TYPED-VARIABLE CONFIG PROP:config
: PIX ( ^RASTER:surface n n -- n n n )
   {: s:^ x:n y:n :} s RASTER:PIXELS {: bytes:str w:n h:n stride:n :}
   bytes STR:DATA y stride * + x 4 * + {: p:^ :}
   p 3 + c@ 255 = TTRUE p 2 + c@ p 1+ c@ p c@ ;
: RGB= ( n n n n n n -- bool )
   {: r:n g:n b:n rr:n gg:n bb:n :} r rr = g gg = and b bb = and ;
: PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^^RASTER:surface -- )
   {: ix:^ p:^ a:^ out:^ :}
   ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts 200 a PDF-RENDER:PAGE out ! ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: RENDER ( ^PDF:index ^ARENA:arena -- ^RASTER:surface )
   {: ix:^ a:^ :} a ARENA:ALLOCATOR [type] ^RASTER:surface ALLOC:NEW {: out:^ :}
   ix [: ix swap a out PAGE ;] PDF:PAGES-EACH 1 = TTRUE out @ ;
: DOC ( str ^ARENA:arena -- ^PDF:index )
   {: body:str a:^ :} body s" " 1 0 0 a PDF-FIXTURE:CONTENT-DOCUMENT VEC:BYTES a PDF:INDEX ;
: N+ ( n -- ) FMT:SB-INT 32 SB-APPEND-C ;
: RECT-CASE ( ^ARENA:arena -- bool )
   {: a:^ :}
   1 100 PROP:BETWEEN {: x:n :} 1 100 PROP:BETWEEN {: y:n :}
   1 90 PROP:BETWEEN {: w:n :} 1 90 PROP:BETWEEN {: h:n :}
   0 1 PROP:BETWEEN {: r:n :} 0 1 PROP:BETWEEN {: g:n :} 0 1 PROP:BETWEEN {: b:n :}
   SB-RESET r N+ g N+ b N+ s" rg " SB-APPEND x N+ y N+ w N+ h N+ s" re f" SB-APPEND
   SB$ a DOC a RENDER {: s:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: decoded:^ :}
   s [: decoded WEBP:DECODE-RGB 200 = swap 200 = and TTRUE ;] RASTER:OPAQUE-WEBP
   s RASTER:PIXELS {: pixels:str ww:n hh:n stride:n :} ww 200 <> hh 200 <> or if false exit then
   200 0 ?do 200 0 ?do
      i x >= i x w + < and j 200 y h + - >= and j 200 y - < and
      if r 255 * g 255 * b 255 * else 255 255 255 then {: er:n eg:n eb:n :}
      pixels STR:DATA j stride * + i 4 * + {: p:^ :}
      decoded VEC:BYTES STR:DATA j 200 * i + 3 * + {: q:^ :}
      p 2 + c@ p 1+ c@ p c@ er eg eb RGB=
      q c@ q 1+ c@ q 2 + c@ er eg eb RGB= and p 3 + c@ 255 = and 0= if false unloop unloop exit then
   loop loop true ;
: RECT? ( -- bool ) ARENA:NEW {: a:^ :} [: a RECT-CASE ;] [: a ARENA:RELEASE ;] finally ;
: PAINT-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q 20 20 60 60 re W n 1 0 0 rg 0 0 200 200 re f Q 0 0 1 rg 0 0 10 10 re f" a DOC a RENDER {: clipped:^ :}
   clipped 30 130 PIX 255 0 0 RGB= TTRUE clipped 5 195 PIX 0 0 255 RGB= TTRUE clipped 1 1 PIX 255 255 255 RGB= TTRUE
   s" q 2 0 0 1 0 0 cm 1 w 0 G 10 20 m 10 30 l S Q" a DOC a RENDER {: stroke:^ :}
   stroke 19 175 PIX 0 0 0 RGB= TTRUE stroke 20 175 PIX 0 0 0 RGB= TTRUE
   stroke 18 175 PIX 255 255 255 RGB= TTRUE stroke 21 175 PIX 255 255 255 RGB= TTRUE ;
: EXT-DOC ( str str ^ARENA:arena -- ^PDF:index )
   {: body:str states:str a:^ :} body s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>" states a PDF-FIXTURE:STANDARD-RESOURCES VEC:BYTES a PDF:INDEX ;
: BAD-EXT ( str ^ARENA:arena -- )
   {: states:str a:^ :} [: s" /S gs 20 20 m 40 40 l S" states a EXT-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ ;
: EXT-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q /S gs 20 30 m 40 50 l 60 30 l S Q /S gs /S gs 70 30 m 90 30 l S /T gs 100 30 m 140 30 l S BT /F1 20 Tf 20 100 Td (ABC) Tj ET"
   s" /ExtGState << /S << /Type /ExtGState /LW 6 /LC 1 /LJ 2 /ML 9 /FL 1 /CA 1 /ca 1 /BM [/Normal /Compatible] /SMask /None /AIS false /TK true /OP false /op false /OPM 0 /SA false /RI /RelativeColorimetric /D [[] 3] /TR 8 0 R /TR2 /Default /SM 0.02 >> /T << /LC 0 /LW null >> >>"
   a EXT-DOC a RENDER {: ext:^ :}
   s" q 6 w 1 J 2 j 9 M 1 i 20 30 m 40 50 l 60 30 l S Q 6 w 1 J 2 j 9 M 1 i 70 30 m 90 30 l S 0 J 100 30 m 140 30 l S BT /F1 20 Tf 20 100 Td (ABC) Tj ET"
   s" " a EXT-DOC a RENDER {: direct:^ :}
   ext RASTER:PIXELS 2drop drop direct RASTER:PIXELS 2drop drop T$=
   s" /A#2342 gs 20 30 m 60 30 l S /A#42 gs 70 30 m 110 30 l S /A#2342 gs 120 30 m 160 30 l S"
   s" /ExtGState << /A#2342 << /LW 7 >> /A#42 << /LW 1 >> >>" a EXT-DOC a RENDER {: escaped:^ :}
   s" 7 w 20 30 m 60 30 l S 1 w 70 30 m 110 30 l S 7 w 120 30 m 160 30 l S" s" " a EXT-DOC a RENDER {: wanted:^ :}
   escaped RASTER:PIXELS 2drop drop wanted RASTER:PIXELS 2drop drop T$=
   [: s" /A#42 gs 20 30 m 60 30 l S /A#2342 gs 70 30 m 110 30 l S"
      s" /ExtGState << /A#2342 << /BM /Multiply >> /A#42 << /LW 1 >> >>" a EXT-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   s" /ExtGState << /S << /BM /Multiply >> >>" a BAD-EXT
   [: s" /S gs" s" /ExtGState << /S << /SMask 8 0 R >> >>" a EXT-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" /S gs 20 20 m 40 40 l S" s" /ExtGState << /S << /D [[0 0] 0] >> >>" a EXT-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   s" /ExtGState << /S << /TR << /FunctionType 2 /Domain [0 1] /N 1 >> >> >>" a BAD-EXT
   s" /ExtGState << /S << /TR /Default >> >>" a BAD-EXT
   [: s" BT /S gs /F1 20 Tf 20 100 Td (A) Tj ET" s" /ExtGState << /S << /TK true >> >>" a EXT-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ ;
: RGB-NEAR ( n n n n n n -- bool )
   {: r:n g:n b:n rr:n gg:n bb:n :} r rr - abs 1 <= g gg - abs 1 <= and b bb - abs 1 <= and ;
: MIN-SHADE ( ^RASTER:surface -- n )
   RASTER:PIXELS {: raw:str w:n h:n stride:n :}
   255 h 0 ?do w 0 ?do raw STR:DATA j stride * + i 4 * + c@ min loop loop ;
: DASH-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" [10 5] 0 d 2 w q [2 3] 0 d 10 50 m 100 50 l S Q 10 100 m 100 100 l S /S gs 10 150 m 100 150 l S"
   s" /ExtGState << /S << /D [[] 0] >> >>" a EXT-DOC a RENDER {: s:^ :}
   s 11 150 PIX 0 0 0 RGB= TTRUE s 13 150 PIX 255 255 255 RGB= TTRUE
   s 15 100 PIX 0 0 0 RGB= TTRUE s 22 100 PIX 255 255 255 RGB= TTRUE s 28 100 PIX 0 0 0 RGB= TTRUE
   s 22 50 PIX 0 0 0 RGB= TTRUE
   s" /S gs 2 w 10 100 m 100 100 l S" s" /ExtGState << /S << /D [[10 5] 0] >> >>"
   a EXT-DOC a RENDER {: ext:^ :}
   ext 15 100 PIX 0 0 0 RGB= TTRUE ext 22 100 PIX 255 255 255 RGB= TTRUE
   s" 2 0 0 2 0 0 cm [4 2] 0 d 0 w 10 50 m 90 50 l S" a DOC a RENDER {: hair:^ :}
   hair 22 100 PIX 255 255 255 RGB= 0= TTRUE hair 29 100 PIX 255 255 255 RGB= TTRUE
   [: s" 2 0 0 1 0 0 cm [4 2] 0 d 0 w 10 50 m 90 50 l S" a DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" [-1 2] 0 d 10 100 m 100 100 l S" a DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" [2] d 10 100 m 100 100 l S" a DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ ;
: PATHLESS ( str ^ARENA:arena -- )
   {: ops:str a:^ :}
   s" 10 100 m 100 100 l S" a DOC a RENDER RASTER:PIXELS 2drop drop {: line:str :}
   SB-RESET ops SB-APPEND s"  10 100 m 100 100 l S" SB-APPEND SB$ a DOC a RENDER RASTER:PIXELS 2drop drop line T$= ;
\ An operator that draws on from a current point changes nothing where there
\ is none: at the page's start, or once a path has ended.
: PATHLESS-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" h" a PATHLESS s" 20 40 l S" a PATHLESS s" 20 40 60 80 100 40 c S" a PATHLESS
   s" 20 40 60 80 v S" a PATHLESS s" 20 40 60 80 y S" a PATHLESS
   s" s" a PATHLESS s" b" a PATHLESS s" 10 100 m 100 100 l n h S" a PATHLESS ;
: DASH-EXPECTED ( n n ^VEC:vector<n> -- bool )
   {: x:n phase:n values:^ :}
   0 values VEC:COUNT 0 ?do values i VEC:AT @ + loop 2 * {: period:n :}
   values VEC:COUNT 1 and 0<> if period 2 * else period then {: cycle:n :}
   x 10 - 2 * 1+ phase 2 * + cycle mod cycle + cycle mod
   values VEC:COUNT 2 * 0 ?do
      {: left:n :} values i values VEC:COUNT mod VEC:AT @ 2 * {: length:n :}
      left length < if i 1 and 0= unloop exit then left length -
   loop drop false ;
: DASH-PROPERTY ( ^ARENA:arena -- bool )
   {: a:^ :} a ARENA:ALLOCATOR 0 [type] n VEC:NEW {: values:^ :}
   SB-RESET s" [" SB-APPEND 1 5 PROP:BETWEEN 0 ?do 1 8 PROP:BETWEEN dup values VEC:PUSH ! N+ loop
   s" ] " SB-APPEND -20 20 PROP:BETWEEN {: phase:n :} phase N+
   s" d 2 w 10 100 m 190 100 l S" SB-APPEND SB$ a DOC a RENDER {: s:^ :}
   190 10 ?do s i 100 PIX 0= swap 0= and swap 0= and {: actual:bool :} i phase values DASH-EXPECTED if actual 0= else actual then if false unloop exit then loop true ;
: DASH? ( -- bool ) ARENA:NEW {: a:^ :} [: a DASH-PROPERTY ;] [: a ARENA:RELEASE ;] finally ;
: OPACITY-IMAGE ( ^ARENA:arena -- )
   {: a:^ :}
   s" /S gs q 200 0 0 200 0 0 cm /Im Do Q"
   S\" \xff\x00\x00" s" /Width 1 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 8 /SMask 9 0 R" false
   S\" \x80" s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8" false
   s" /XObject << /Im 8 0 R >> /ExtGState << /S << /ca 0.5 >> >>"
   a PDF-FIXTURE:IMAGE-RESOURCE-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER {: page:^ :}
   page 100 100 PIX 255 191 191 RGB-NEAR TTRUE ;
: OPACITY-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q /S gs 1 0 0 rg 10 20 80 70 re f 0 0 1 rg 50 20 80 70 re f 0 G 6 w 150 20 m 150 90 l S Q 0 1 0 rg 170 20 20 70 re f"
   s" /ExtGState << /S << /ca 0.5 /CA 0.25 >> >>" a EXT-DOC a RENDER {: page:^ :}
   page 30 145 PIX 255 127 127 RGB-NEAR TTRUE
   page 65 145 PIX 127 63 191 RGB-NEAR TTRUE
   page 150 145 PIX 191 191 191 RGB-NEAR TTRUE
   page 180 145 PIX 0 255 0 RGB= TTRUE
   s" /S gs BT /F1 80 Tf 20 30 Td (I) Tj ET" s" /ExtGState << /S << /ca 0.5 /TK false >> >>" a EXT-DOC a RENDER MIN-SHADE 127 - abs 1 <= TTRUE
   s" /S gs BT /F1 80 Tf 20 30 Td (I) Tj 1 0 0 1 20 30 Tm (I) Tj ET" s" /ExtGState << /S << /ca 0.5 /TK false >> >>" a EXT-DOC a RENDER MIN-SHADE 63 - abs 1 <= TTRUE
   s" /S gs BT /F1 80 Tf 20 30 Td (I) Tj ET" s" /ExtGState << /S << /ca 0.5 >> >>" a EXT-DOC a RENDER MIN-SHADE 127 - abs 1 <= TTRUE
   s" /S gs BT /F1 80 Tf 20 30 Td (I) Tj 1 0 0 1 20 30 Tm (I) Tj ET" s" /ExtGState << /S << /ca 0.5 >> >>" a EXT-DOC a RENDER MIN-SHADE 127 - abs 1 <= TTRUE
   s" /S gs BT /F1 80 Tf 2 Tr 20 30 Td (I) Tj ET" s" /ExtGState << /S << /ca 0.5 /CA 0.5 >> >>" a EXT-DOC a RENDER MIN-SHADE 127 - abs 1 <= TTRUE
   [: s" BT /F1 80 Tf 20 30 Td (I) Tj /S gs (I) Tj ET" s" /ExtGState << /S << /ca 0.5 /TK false >> >>" a EXT-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" BT /F1 80 Tf 20 30 Td (I) Tj 0 0 10 10 re f ET" s" " a EXT-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" BT /F1 80 Tf 20 30 Td (I) Tj BT ET ET" s" " a EXT-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   s" /S gs 1 0 0 rg 0 0 1 RG 10 w 20 20 40 40 re B" s" /ExtGState << /S << /ca 0.5 /CA 0.5 >> >>" a EXT-DOC a RENDER {: combined:^ :}
   combined 22 155 PIX 127 127 255 RGB-NEAR TTRUE
   combined 40 160 PIX 255 127 127 RGB-NEAR TTRUE
   s" /S gs 1 0 0 rg 0 0 1 RG 10 w 20 20 40 40 re B" s" /ExtGState << /S << /ca 0.5 /CA 0 >> >>" a EXT-DOC a RENDER {: transparent:^ :}
   transparent 22 155 PIX 255 255 255 RGB= TTRUE
   transparent 40 160 PIX 255 127 127 RGB-NEAR TTRUE
   s" /S gs BT /F1 80 Tf 2 Tr 20 30 Td (I) Tj ET" s" /ExtGState << /S << /ca 0.5 /CA 0.5 /TK false >> >>" a EXT-DOC a RENDER MIN-SHADE 127 - abs 1 <= TTRUE
   a OPACITY-IMAGE ;
: DRAWN$ ( str str ^ARENA:arena -- str )
   {: body:str form:str a:^ :}
   body form a PDF-FIXTURE:DRAWN-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER RASTER:PIXELS 2drop drop ;
\ The pixels of each page are those of the page that closes what it opens.
: UNBALANCED-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q BT /F1 40 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET Q" s" " a DRAWN$ {: text:str :}
   s" q BT /F1 40 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET" s" " a DRAWN$ text T$=
   s" BT /F1 40 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET Q" s" " a DRAWN$ text T$=
   s" BT /F1 40 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET 0 0 m" s" " a DRAWN$ text T$=
   s" BT /F1 40 Tf 1 0 0 1 20 100 Tm (ABC) Tj" s" " a DRAWN$ text T$=
   \ Alpha text that no ET follows is painted.
   s" /S gs BT /F1 40 Tf 20 100 Td (ABC) Tj" s" " a DRAWN$
   s" /S gs BT /F1 40 Tf 20 100 Td (ABC) Tj ET" s" " a DRAWN$ T$=
   s" 50 0 0 50 0 0 cm BT /F1 1 Tf 1 0 0 1 .4 2 Tm (AB) Tj /I Do (C) Tj ET" s" " a DRAWN$
   s" 50 0 0 50 0 0 cm /I Do BT /F1 1 Tf 1 0 0 1 .4 2 Tm (AB) Tj (C) Tj ET" s" " a DRAWN$ T$=
   \ A q after the image belongs to the text object, whose alpha text it shows.
   s" /S gs BT /F1 40 Tf /I Do q 20 100 Td (A) Tj Q ET" s" " a DRAWN$
   s" /S gs /I Do BT /F1 40 Tf q 20 100 Td (A) Tj Q ET" s" " a DRAWN$ T$=
   \ Form A lies over the alpha text before it and under the text after.
   s" 1 0 0 rg q 20 80 60 30 re f Q BT 0 g /F1 20 Tf 1 0 0 1 20 90 Tm (F) Tj ET" {: form:str :}
   s" /S gs BT /F1 40 Tf 20 75 Td (AB) Tj /A Do 1 0 0 1 60 85 Tm (C) Tj ET" form a DRAWN$
   s" /S gs BT /F1 40 Tf 20 75 Td (AB) Tj ET /A Do BT 1 0 0 1 60 85 Tm (C) Tj ET" form a DRAWN$ T$=
   \ Its q and Q leave the page's matrix, colour and clip.
   s" q 0 0 1 rg 0 0 150 150 re W n 1 0 0 1 10 10 cm /A Do 40 40 200 200 re f Q 150 0 50 50 re f" {: page:str :}
   page s" 1 0 0 rg 2 0 0 2 0 0 cm 0 0 15 15 re W n 0 0 90 90 re f" a DRAWN$ {: plain:str :}
   page s" 1 0 0 rg 2 0 0 2 0 0 cm 0 0 15 15 re W n Q 0 0 90 90 re f Q" a DRAWN$ plain T$=
   page s" q 1 0 0 rg 2 0 0 2 0 0 cm 0 0 15 15 re W n 0 0 90 90 re f" a DRAWN$ plain T$= ;
: FONT$ ( -- str )
   s" /usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" dup FS:FILE? if exit then
   drop s" /usr/share/fonts/TTF/DejaVuSans.ttf" ;
: FONT-DOC ( str str ^ARENA:arena -- ^PDF:index )
   {: body:str font:str a:^ :}
   body font S\" \x00\x00\x00\x24" 2 a PDF-FIXTURE:CID-GEOMETRY-CONTENT VEC:BYTES a PDF:INDEX ;
: WHITE-COUNT ( ^RASTER:surface -- n )
   {: s:^ :} s RASTER:PIXELS {: data:str w:n h:n stride:n :}
   0 h 0 ?do w 0 ?do data STR:DATA j stride * + i 4 * + {: p:^ :}
      p c@ 255 = p 1+ c@ 255 = and p 2 + c@ 255 = and if 1+ then
   loop loop ;
: GLYPHS ( ^ARENA:arena -- )
   {: a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: bytes:^ :}
   FONT$ bytes FS:READ-FILE+ TTRUE bytes VEC:BYTES {: font:str :}
   s" BT /F1 100 Tf 20 20 Td <0001> Tj ET" font a FONT-DOC a RENDER {: painted:^ :}
   painted WHITE-COUNT 39000 < TTRUE
   painted 0 0 PIX 255 255 255 RGB= TTRUE
   \ The known DejaVu Sans A design-unit extents lie within these pixels.
   painted RASTER:PIXELS {: pix:str w:n h:n stride:n :}
   200 0 ?do 200 0 ?do
      pix STR:DATA j stride * + i 4 * + {: p:^ :}
      p c@ 255 <> p 1+ c@ 255 <> or p 2 + c@ 255 <> or if
         i 20 >= i 88 < and j 107 >= and j 180 < and TTRUE
      then
   loop loop
   s" BT /F1 100 Tf 20 20 Td <0001> Tj ET 1 g 19 19 70 75 re f" font a FONT-DOC a RENDER WHITE-COUNT 40000 T=
   s" BT /F1 100 Tf 3 Tr 20 20 Td <0001> Tj ET" font a FONT-DOC a RENDER WHITE-COUNT 40000 T=
   [: s" BT /F1 100 Tf 4 Tr 20 20 Td <0001> Tj ET" font a FONT-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ ;
: VISIBILITY-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^VEC:vector<n> -- )
   {: ix:^ p:^ a:^ expected:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   ix p fonts 200 a PDF-RENDER:OPEN-VISIBLE {: render:^ :}
   [: ix p [: fonts PDF-FONT:RESOLVE ;] [: render PDF-RENDER:SHOW ;]
      [: render PDF-RENDER:PAINT ;] [: render PDF-RENDER:IMAGE ;] [: render PDF-RENDER:OPERATOR ;] PDF-TEXT:PAGE-VISIT-PAINTED
      expected VEC:COUNT 0 ?do render i 1+ PDF-RENDER:VISIBLE? if 1 else 0 then expected i VEC:AT @ T= loop ;]
   [: fonts PDF-FONT:CLOSE ;] finally ;
: OPACITY-VISIBLE ( ^ARENA:arena -- )
   {: a:^ :}
   s" BT /F1 40 Tf 20 30 Td (A) Tj ET q /S gs 1 g 0 0 80 100 re f Q /Z gs BT /F1 40 Tf 110 30 Td (B) Tj ET"
   s" /ExtGState << /S << /ca 0.5 >> /Z << /ca 0 /TK false >> >>" a EXT-DOC {: ix:^ :}
   a ARENA:ALLOCATOR 2 [type] n VEC:NEW-N {: expected:^ :} 1 expected 0 VEC:AT !
   ix [: ix swap a expected VISIBILITY-PAGE ;] PDF:PAGES-EACH 1 = TTRUE ;
: INHERITED-KNOCKOUT ( ^ARENA:arena -- )
   {: a:^ :}
   3 0 ?do
      i a PDF-FIXTURE:KNOCKOUT-RESOURCES VEC:BYTES a PDF:INDEX a RENDER {: s:^ :}
      s RASTER:PIXELS {: raw:str w:n h:n stride:n :}
      255 200 0 ?do 100 55 ?do raw STR:DATA j stride * i 4 * + + c@ min loop loop
      127 - abs 1 <= TTRUE
   loop ;
: KNOCKOUT-OUTPUT ( ^PDF:index ^PDF:page ^PDF-FONT:fonts ^PDF-RENDER:page ^ARENA:arena -- )
   {: ix:^ p:^ fonts:^ render:^ a:^ :}
   ix p fonts render PDF-RENDER:RENDER RASTER:PIXELS 2drop drop {: visible:str :}
   ix p fonts 200 a PDF-RENDER:PAGE RASTER:PIXELS 2drop drop visible T$=
   render 1 PDF-RENDER:VISIBLE? TTRUE render 2 PDF-RENDER:VISIBLE? TTRUE ;
: KNOCKOUT-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   ix p fonts 200 a PDF-RENDER:OPEN-VISIBLE {: render:^ :}
   [: ix p fonts render a KNOCKOUT-OUTPUT ;]
   [: fonts PDF-FONT:CLOSE ;] finally ;
: KNOCKOUT-VISIBLE ( ^ARENA:arena -- )
   {: a:^ :}
   s" /S gs 1 0 0 rg 0 0 1 RG BT /F1 80 Tf 2 Tr 10 30 Td (A) Tj (B) Tj ET"
   s" /ExtGState << /S << /ca 0.5 /CA 0.25 >> >>" a EXT-DOC {: ix:^ :}
   ix [: ix swap a KNOCKOUT-PAGE ;] PDF:PAGES-EACH 1 = TTRUE ;
: COMBINED-VISIBLE ( ^ARENA:arena -- )
   {: a:^ :}
   s" /S gs BT /F1 80 Tf 2 Tr 20 30 Td (I) Tj ET q 1 g 1 G 0 0 100 150 re B Q /S gs BT /F1 80 Tf 2 Tr 110 30 Td (I) Tj ET"
   s" /ExtGState << /S << /ca 0.5 /CA 0.5 /TK false >> >>" a EXT-DOC {: ix:^ :}
   a ARENA:ALLOCATOR 2 [type] n VEC:NEW-N {: expected:^ :} 1 expected 0 VEC:AT ! 1 expected 1 VEC:AT !
   ix [: ix swap a expected VISIBILITY-PAGE ;] PDF:PAGES-EACH 1 = TTRUE ;
: VISIBILITY-CASE ( str str str str n n ^ARENA:arena -- )
   {: body:str font:str image:str dict:str one:n two:n a:^ :}
   body font S\" \x00\x00\x00\x24" 2 image dict a PDF-FIXTURE:CID-GEOMETRY-PAINT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR 2 [type] n VEC:NEW-N {: expected:^ :}
   one expected 0 VEC:AT ! two expected 1 VEC:AT !
   ix [: ix swap a expected VISIBILITY-PAGE ;] PDF:PAGES-EACH 1 = TTRUE ;
: PUNCTUATION ( str ^ARENA:arena -- )
   {: font:str a:^ :}
   \ Wide label and the period use independent real glyph outlines; a space
   \ has no painted ink and must not become an occlusion witness.
   s" BT /F1 36 Tf 10 50 Td 150 Tz <0001> Tj 70 0 Td <0003> Tj 25 0 Td <0002> Tj ET"
   font S\" \x00\x00\x00\x24\x00\x11\x00\x03" 2 s" " s" " a PDF-FIXTURE:CID-GEOMETRY-PAINT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR 3 [type] n VEC:NEW-N {: expected:^ :}
   1 expected 0 VEC:AT ! 0 expected 1 VEC:AT ! 1 expected 2 VEC:AT !
   ix [: ix swap a expected VISIBILITY-PAGE ;] PDF:PAGES-EACH 1 = TTRUE ;
: VISIBILITY-SOFT ( str n n ^ARENA:arena -- )
   {: font:str alpha:n first:n a:^ :}
   a ARENA:ALLOCATOR 1 [type] u8 VEC:NEW-N {: mask:^ :} alpha >U8 mask 0 VEC:AT c!
   s" BT /F1 40 Tf 10 50 Td <0001> Tj 90 0 Td <0001> Tj ET q 45 0 0 45 0 40 cm /Im Do Q"
   font S\" \x00\x00\x00\x24" 2 S\" \xff\xff\xff"
   s" /Width 1 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 8 /SMask 18 0 R"
   mask VEC:BYTES s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8"
   a PDF-FIXTURE:CID-GEOMETRY-MASKED VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR 2 [type] n VEC:NEW-N {: expected:^ :}
   first expected 0 VEC:AT ! 1 expected 1 VEC:AT !
   ix [: ix swap a expected VISIBILITY-PAGE ;] PDF:PAGES-EACH 1 = TTRUE ;
: VISIBILITY-CASES ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: bytes:^ :}
   FONT$ bytes FS:READ-FILE+ TTRUE bytes VEC:BYTES {: font:str :} font a PUNCTUATION
   font 0 1 a VISIBILITY-SOFT font 128 1 a VISIBILITY-SOFT font 255 0 a VISIBILITY-SOFT
   s" BT /F1 40 Tf 10 50 Td <0001> Tj 90 0 Td <0001> Tj ET 1 g 9 49 31 31 re f" font s" " s" " 0 1 a VISIBILITY-CASE
   s" BT /F1 40 Tf 10 50 Td <0001> Tj 90 0 Td <0001> Tj ET q 45 0 0 45 0 40 cm /Im Do Q" font S\" \xff" s" /Width 1 /Height 1 /ImageMask true /BitsPerComponent 1" 1 1 a VISIBILITY-CASE
   s" BT /F1 40 Tf 10 50 Td <0001> Tj 90 0 Td <0001> Tj ET 1 g q 45 0 0 45 0 40 cm /Im Do Q" font S\" \x00" s" /Width 1 /Height 1 /ImageMask true /BitsPerComponent 1" 0 1 a VISIBILITY-CASE
   s" BT /F1 40 Tf 10 50 Td <0001> Tj 90 0 Td <0001> Tj ET q 45 0 0 45 0 40 cm /Fm Do /Fm Do /Fm Do Q" font S\" \xff\xff\xff" s" /Width 1 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 8" 0 1 a VISIBILITY-CASE
   s" BT /F1 40 Tf 10 50 Td <0001> Tj 90 0 Td <0001> Tj ET q 45 0 0 45 0 40 cm /Im Do Q" font
   8 8 3 240 a JPEG-FIXTURE:GRAY VEC:BYTES s" /Width 8 /Height 8 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /DCTDecode" 0 1 a VISIBILITY-CASE ;
: IMAGE-DOC ( str str str bool ^ARENA:arena -- ^PDF:index )
   {: body:str raw:str dict:str flate:bool a:^ :}
   body raw dict flate a PDF-FIXTURE:IMAGE-PAINT-DOCUMENT VEC:BYTES a PDF:INDEX ;
: RGB-PATTERN ( n n -- n n n )
   {: x:n y:n :}
   x 7 * y 3 * + 255 and x y 11 * + 255 and x 13 * y + 255 and ;
: RGB-IMAGE ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: bytes:^ :}
   200 0 ?do 200 0 ?do i j RGB-PATTERN {: r:n g:n b:n :}
      r >U8 bytes VEC:PUSH c! g >U8 bytes VEC:PUSH c! b >U8 bytes VEC:PUSH c!
   loop loop
   s" q 200 0 0 200 0 0 cm /Im Do Q" bytes VEC:BYTES
   s" /Width 200 /Height 200 /ColorSpace /DeviceRGB /BitsPerComponent 8" true a IMAGE-DOC a RENDER {: s:^ :}
   s RASTER:PIXELS {: pix:str w:n h:n stride:n :} w 200 = h 200 = and TTRUE
   200 0 ?do 200 0 ?do i j RGB-PATTERN {: r:n g:n b:n :}
      pix STR:DATA j stride * + i 4 * + {: p:^ :}
      p 2 + c@ r = p 1+ c@ g = and p c@ b = and p 3 + c@ 255 = and TTRUE
   loop loop ;
: MASK-IMAGE ( bool ^ARENA:arena -- )
   {: inverted:bool a:^ :}
   s" 1 0 0 rg 0 0 200 200 re f 0 1 0 rg q 80 0 0 80 20 20 cm /Im Do Q"
   S\" \xaa\x55\xaa\x55\xaa\x55\xaa\x55"
   inverted if s" /Width 8 /Height 8 /ImageMask true /BitsPerComponent 1 /Decode [1 0]"
   else s" /Width 8 /Height 8 /ImageMask true /BitsPerComponent 1" then
   false a IMAGE-DOC a RENDER {: s:^ :}
   8 0 ?do 8 0 ?do
      s i 10 * 25 + j 10 * 105 + PIX
      i j + 2 mod 0= inverted if 0= then if 255 0 0 else 0 255 0 then RGB= TTRUE
   loop loop s 1 1 PIX 255 0 0 RGB= TTRUE ;
: WIDE-IMAGE ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: bytes:^ :}
   20000 0 ?do i 10000 < if 0 else 255 then >U8 bytes VEC:PUSH c! loop
   s" q 200 0 0 10 0 0 cm /Im Do Q" bytes VEC:BYTES
   s" /Width 20000 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8" false a IMAGE-DOC a RENDER {: s:^ :}
   200 0 ?do s i 195 PIX i 100 < if 0 else 255 then dup dup RGB= TTRUE loop ;
: JPEG-IMAGE ( ^ARENA:arena -- )
   {: a:^ :}
   200 200 3 80 a JPEG-FIXTURE:GRAY VEC:BYTES {: raw:str :}
   s" q 200 0 0 200 0 0 cm /Im Do Q" raw
   s" /Width 200 /Height 200 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /DCTDecode" false a IMAGE-DOC a RENDER {: s:^ :}
   200 0 ?do 200 0 ?do s i j PIX 80 80 80 RGB= TTRUE loop loop
   s" q 200 0 0 200 0 0 cm /Im Do Q" raw
   s" /Width 200 /Height 200 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter [/DCTDecode] /DecodeParms [<< /ColorTransform 0 >>]" false a IMAGE-DOC a RENDER {: rgb:^ :}
   rgb 20 30 PIX 80 128 128 RGB= TTRUE
   s" q 200 0 0 200 0 0 cm /Im Do Q" raw
   s" /Width 200 /Height 200 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /DCTDecode /Decode [1 0 0 0.5 0 1]"
   false a IMAGE-DOC a RENDER 100 100 PIX 175 40 80 RGB= TTRUE
   [: s" /Im Do" raw s" /Width 201 /Height 200 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /DCTDecode" false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" /Im Do" raw s" /Width 200 /Height 200 /ColorSpace /DeviceCMYK /BitsPerComponent 8 /Filter /DCTDecode" false a IMAGE-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ ;
: SOFT-IMAGE ( str str str bool ^ARENA:arena -- ^RASTER:surface )
   {: mask:str dict:str body:str flate:bool a:^ :}
   body S\" \xff\x00\x00\x00\xff\x00\x00\x00\xff\xff\xff\xff"
   s" /Width 2 /Height 2 /ColorSpace /DeviceRGB /BitsPerComponent 8 /SMask 9 0 R" true
   mask dict flate a PDF-FIXTURE:IMAGE-MASKED-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER ;
: SOFT-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   S\" \x00\x80\xff\x40" s" /Width 2 /Height 2 /ColorSpace /DeviceGray /BitsPerComponent 8"
   s" 0 g 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q" false a SOFT-IMAGE {: raw:^ :}
   raw 50 50 PIX 0 0 0 RGB= TTRUE raw 150 50 PIX 0 128 0 RGB= TTRUE
   raw 50 150 PIX 0 0 255 RGB= TTRUE raw 150 150 PIX 64 64 64 RGB= TTRUE
   S\" \xff\x7f\x00\xbf" s" /Width 2 /Height 2 /ColorSpace /DeviceGray /BitsPerComponent 8 /Decode [1 0]"
   s" 0 g 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q" true a SOFT-IMAGE {: flate:^ :}
   raw RASTER:PIXELS 2drop drop flate RASTER:PIXELS 2drop drop T$=
   [: S\" \x00\xff\x00" s" /Width 2 /Height 2 /ColorSpace /DeviceGray /BitsPerComponent 8"
      s" /Im Do" true a SOFT-IMAGE drop ;] PDF:E-SYNTAX TTHROWSQ
   [: S\" \x00\xff\x00\x00\x00" s" /Width 2 /Height 2 /ColorSpace /DeviceGray /BitsPerComponent 8"
      s" /Im Do" false a SOFT-IMAGE drop ;] PDF:E-SYNTAX TTHROWSQ
   S\" \x00\xff\x00\x00" s" /Width 4 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8"
      s" 0 g 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q" false a SOFT-IMAGE {: scaled:^ :}
   scaled 50 50 PIX 255 0 0 RGB= TTRUE scaled 150 50 PIX 0 0 0 RGB= TTRUE
   scaled 50 150 PIX 0 0 255 RGB= TTRUE scaled 150 150 PIX 0 0 0 RGB= TTRUE ;
: PREDICTED-RGB ( n ^ARENA:arena -- )
   {: predictor:n a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al 9 [type] u8 VEC:NEW-N {: previous:^ :}
   al VEC:NEW-BYTES {: current:^ :} al VEC:NEW-BYTES {: encoded:^ :}
   5 0 ?do current 0 VEC:RESIZE-N
      3 0 ?do i j RGB-PATTERN {: r:n g:n b:n :}
         r >U8 current VEC:PUSH c! g >U8 current VEC:PUSH c! b >U8 current VEC:PUSH c!
      loop
      predictor 2 = if 1 else predictor 15 = if i else predictor 10 - then then {: mode:n :}
      predictor 2 <> if mode >U8 encoded VEC:PUSH c! then
      current VEC:BYTES previous VEC:BYTES 3 mode encoded PNG-FILTER-FIXTURE:ROW+
      current VEC:BYTES STR:DATA previous VEC:BYTES STR:DATA 9 BYTE-COPY
   loop
   SB-RESET s" /Width 3 /Height 5 /ColorSpace /DeviceRGB /BitsPerComponent 8 /DecodeParms << /Columns 3 /Colors 3 /BitsPerComponent 8 /Predictor " SB-APPEND
   predictor N+ s"  >>" SB-APPEND
   s" q 200 0 0 200 0 0 cm /Im Do Q" encoded VEC:BYTES SB$ true a IMAGE-DOC a RENDER {: s:^ :}
   5 0 ?do 3 0 ?do s i 66 * 33 + j 40 * 20 + PIX i j RGB-PATTERN RGB= TTRUE loop loop ;
: PREDICTED-MASK ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al 4 [type] u8 VEC:NEW-N {: previous:^ :}
   al VEC:NEW-BYTES {: current:^ :} al VEC:NEW-BYTES {: encoded:^ :}
   al 20 [type] u8 VEC:NEW-N {: color:^ :} 255 >U8 color VEC:SPAN SPAN:FILL
   5 0 ?do current 0 VEC:RESIZE-N
      4 0 ?do i 64 * j 31 * + 255 and >U8 current VEC:PUSH c! loop
      i >U8 encoded VEC:PUSH c! current VEC:BYTES previous VEC:BYTES 1 i encoded PNG-FILTER-FIXTURE:ROW+
      current VEC:BYTES STR:DATA previous VEC:BYTES STR:DATA 4 BYTE-COPY
   loop
   s" 0 g 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q" color VEC:BYTES
   s" /Width 4 /Height 5 /ColorSpace /DeviceGray /BitsPerComponent 8 /SMask 9 0 R" true
   encoded VEC:BYTES s" /Width 4 /Height 5 /ColorSpace /DeviceGray /BitsPerComponent 8 /DecodeParms [<< /Columns 4 /Predictor 15 >>]" true
   a PDF-FIXTURE:IMAGE-MASKED-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER {: s:^ :}
   5 0 ?do 4 0 ?do s i 50 * 25 + j 40 * 20 + PIX i 64 * j 31 * + 255 and dup dup RGB= TTRUE loop loop ;
: PREDICTOR-BAD ( ^ARENA:arena -- )
   {: a:^ :}
   [: s" /Im Do" S\" \x05\x00" s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /DecodeParms << /Predictor 15 >>"
      true a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" /Im Do" S\" \x00\x00" s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /DecodeParms << /Predictor 15 /Columns 2 >>"
      true a IMAGE-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" /Im Do" S\" \x00" s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /DecodeParms << /Predictor 15 >>"
      true a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" /Im Do" S\" \x00\x00\x00\x00" s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /DecodeParms << /Predictor 15 >>"
      true a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ ;
: LZW-IMAGE ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al 300 [type] u8 VEC:NEW-N {: previous:^ :}
   al VEC:NEW-BYTES {: current:^ :} al VEC:NEW-BYTES {: encoded:^ :}
   5 0 ?do current 0 VEC:RESIZE-N
      100 0 ?do i j RGB-PATTERN {: r:n g:n b:n :}
         r >U8 current VEC:PUSH c! g >U8 current VEC:PUSH c! b >U8 current VEC:PUSH c!
      loop
      i >U8 encoded VEC:PUSH c!
      current VEC:BYTES previous VEC:BYTES 3 i encoded PNG-FILTER-FIXTURE:ROW+
      current VEC:BYTES STR:DATA previous VEC:BYTES STR:DATA 300 BYTE-COPY
   loop
   2 0 ?do
      encoded VEC:BYTES i 10000 a LZW-FIXTURE:LITERALS {: raw:str :}
      s" /Width 100 /Height 5 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /LZWDecode /DecodeParms << /Columns 100 /Colors 3 /BitsPerComponent 8 /Predictor 15 /EarlyChange " {: prefix:str :}
      SB-RESET prefix SB-APPEND i N+ s" >>" SB-APPEND
      s" q 200 0 0 200 0 0 cm /Im Do Q" raw SB$ false a IMAGE-DOC a RENDER {: image:^ :}
      5 0 ?do 100 0 ?do image i 2 * 1+ j 40 * 20 + PIX i j RGB-PATTERN RGB= TTRUE loop loop
      al VEC:NEW-BYTES {: armor:^ :} raw armor HEX:ENCODE+ s" >" armor VEC:APPEND
      SB-RESET s" /Width 100 /Height 5 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter [/ASCIIHexDecode /LZWDecode] /DecodeParms [null << /Columns 100 /Colors 3 /BitsPerComponent 8 /Predictor 15 /EarlyChange " SB-APPEND
      i N+ s" >>]" SB-APPEND
      s" q 200 0 0 200 0 0 cm /Im Do Q" armor VEC:BYTES SB$ false a IMAGE-DOC a RENDER {: wrapped:^ :}
      image RASTER:PIXELS 2drop drop wrapped RASTER:PIXELS 2drop drop T$=
   loop ;
: PREDICTOR-CASES ( ^ARENA:arena -- )
   {: a:^ :} 2 a PREDICTED-RGB 16 10 ?do i a PREDICTED-RGB loop a PREDICTED-MASK a PREDICTOR-BAD a LZW-IMAGE ;
: GRAY-PIX ( ^RASTER:surface n n n -- )
   {: s:^ x:n y:n value:n :} s x y PIX value dup dup RGB= TTRUE ;
: CMYK-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" 0 1 1 0 k 0 0 50 200 re f 1 0 1 0 k 50 0 50 200 re f 1 1 0 0 k 100 0 50 200 re f 0.2 0.3 0.4 0.1 k 150 0 50 200 re f"
   a DOC a RENDER {: s:^ :}
   s 25 100 PIX 255 0 0 RGB= TTRUE s 75 100 PIX 0 255 0 RGB= TTRUE
   s 125 100 PIX 0 0 255 RGB= TTRUE s 175 100 PIX 179 153 128 RGB-NEAR TTRUE
   s" 1 0 1 0 K 8 w 10 50 m 190 50 l S" a DOC a RENDER 80 150 PIX 0 255 0 RGB= TTRUE
   s" 1 1 0 0 k q 200 0 0 200 0 0 cm /Im Do Q" S\" \x00"
   s" /Width 1 /Height 1 /ImageMask true /BitsPerComponent 1" false a IMAGE-DOC a RENDER 100 100 PIX 0 0 255 RGB= TTRUE
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x1b"
   s" /Width 4 /Height 1 /ColorSpace [/Indexed /DeviceCMYK 3 <00ffff00ff00ff00ffff0000000000ff>] /BitsPerComponent 2"
   false a IMAGE-DOC a RENDER {: palette:^ :}
   palette 25 100 PIX 255 0 0 RGB= TTRUE palette 75 100 PIX 0 255 0 RGB= TTRUE
   palette 125 100 PIX 0 0 255 RGB= TTRUE palette 175 100 PIX 0 0 0 RGB= TTRUE
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x00\x80\x00\x00\x00\x00\x00\x80"
   s" /Width 1 /Height 1 /ColorSpace /DeviceCMYK /BitsPerComponent 16"
   true a IMAGE-DOC a RENDER 100 100 PIX 254 255 255 RGB= TTRUE
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x00\x00\xff\xff\x00\xff\xff\x00\x00"
   s" /Width 2 /Height 1 /ColorSpace /DeviceCMYK /BitsPerComponent 8 /DecodeParms << /Predictor 15 /Columns 2 /Colors 4 >>"
   true a IMAGE-DOC a RENDER {: predicted:^ :} predicted 50 100 PIX 255 0 0 RGB= TTRUE predicted 150 100 PIX 0 0 255 RGB= TTRUE
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x00\x00\x00\x00\xff\xff\xff\xff"
   s" /Width 2 /Height 1 /ColorSpace /DeviceCMYK /BitsPerComponent 8 /Decode [1 0 1 0 1 0 1 0]" false a IMAGE-DOC a RENDER {: reversed:^ :}
   reversed 50 100 PIX 0 0 0 RGB= TTRUE reversed 150 100 PIX 255 255 255 RGB= TTRUE ;
: DECODE-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x18"
   s" /Width 1 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 2 /Decode [1 0 0 0.6 0.2 0.8]"
   true a IMAGE-DOC a RENDER 100 100 PIX 255 51 153 RGB= TTRUE
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x00\x80"
   s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 16 /Decode [0.001 1]"
   true a IMAGE-DOC a RENDER 100 100 PIX 1 1 1 RGB= TTRUE
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x00\x80\xff\x40"
   s" /Width 1 /Height 1 /ColorSpace /DeviceCMYK /BitsPerComponent 8 /Decode [0.2 0.9 1 0 -0.2 0.8 0 0.4]"
   false a IMAGE-DOC a RENDER 100 100 PIX 178 102 25 RGB= TTRUE
   [: s" /Im Do" S\" \x00\x00\x00" s" /Width 1 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Decode [0 1 0 1]"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ ;
: PACKED-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \xa7\x5f" s" /Width 3 /Height 2 /ColorSpace /DeviceGray /BitsPerComponent 1" false a IMAGE-DOC a RENDER {: gray1:^ :}
   gray1 33 50 255 GRAY-PIX gray1 100 50 0 GRAY-PIX gray1 166 50 255 GRAY-PIX
   gray1 33 150 0 GRAY-PIX gray1 100 150 255 GRAY-PIX gray1 166 150 0 GRAY-PIX
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x00\x1b\x00\xe7" s" /Width 3 /Height 2 /ColorSpace /DeviceGray /BitsPerComponent 2 /DecodeParms << /Columns 3 /BitsPerComponent 2 /Predictor 15 >>" true a IMAGE-DOC a RENDER {: gray2:^ :}
   gray2 33 50 0 GRAY-PIX gray2 100 50 85 GRAY-PIX gray2 166 50 170 GRAY-PIX
   gray2 33 150 255 GRAY-PIX gray2 100 150 170 GRAY-PIX gray2 166 150 85 GRAY-PIX
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x08\xff\xf1\x0f" s" /Width 3 /Height 2 /ColorSpace /DeviceGray /BitsPerComponent 4 /Decode [1 0]" false a IMAGE-DOC a RENDER {: gray4:^ :}
   gray4 33 50 255 GRAY-PIX gray4 100 50 119 GRAY-PIX gray4 166 50 0 GRAY-PIX
   gray4 33 150 0 GRAY-PIX gray4 100 150 238 GRAY-PIX gray4 166 150 255 GRAY-PIX
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \xc0\xcf\x0c\x3f" s" /Width 2 /Height 2 /ColorSpace /DeviceRGB /BitsPerComponent 2" false a IMAGE-DOC a RENDER {: rgb2:^ :}
   rgb2 50 50 PIX 255 0 0 RGB= TTRUE rgb2 150 50 PIX 0 255 0 RGB= TTRUE
   rgb2 50 150 PIX 0 0 255 RGB= TTRUE rgb2 150 150 PIX 0 0 255 RGB= TTRUE
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x00\x00\x80\x80\xff\xff" s" /Width 3 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 16" true a IMAGE-DOC a RENDER {: gray16:^ :}
   gray16 33 100 0 GRAY-PIX gray16 100 100 128 GRAY-PIX gray16 166 100 255 GRAY-PIX
   [: s" /Im Do" S\" \x00" s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 16" false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" /Im Do" S\" \x00\x00" s" /Width 3 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 1" false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ ;
: INDEXED-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x1b" s" /Width 4 /Height 1 /BitsPerComponent 2 /ColorSpace [/Indexed /DeviceRGB 2 <FF0000 00FF00 0000FF>]" false a IMAGE-DOC a RENDER {: rgb:^ :}
   rgb 25 100 PIX 255 0 0 RGB= TTRUE rgb 75 100 PIX 0 255 0 RGB= TTRUE rgb 125 100 PIX 0 0 255 RGB= TTRUE rgb 175 100 PIX 0 0 255 RGB= TTRUE
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x1b" s" /Width 4 /Height 1 /BitsPerComponent 2 /Decode [3 0] /ColorSpace [/Indexed /DeviceGray 3 (\000\100\200\377)]" false a IMAGE-DOC a RENDER {: gray:^ :}
   gray 25 100 255 GRAY-PIX gray 75 100 128 GRAY-PIX gray 125 100 64 GRAY-PIX gray 175 100 0 GRAY-PIX
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x00\x01\x02\x03" s" /Width 4 /Height 1 /BitsPerComponent 8 /ColorSpace [/Indexed /DeviceGray 3 9 0 R]" true
   S\" \x00\x40\x80\xff" s" /Palette true" true a PDF-FIXTURE:IMAGE-MASKED-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER {: stream:^ :}
   stream 25 100 0 GRAY-PIX stream 75 100 64 GRAY-PIX stream 125 100 128 GRAY-PIX stream 175 100 255 GRAY-PIX
   [: s" /Im Do" S\" \x00" s" /Width 1 /Height 1 /BitsPerComponent 1 /ColorSpace [/Indexed /DeviceRGB 1 <FF0000>]"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" /Im Do" S\" \x00" s" /Width 1 /Height 1 /BitsPerComponent 1 /ColorSpace [/Indexed /DeviceGray 1 <010203>]"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ ;
: ARMORED-IMAGE ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: compressed:^ :} al VEC:NEW-BYTES {: encoded:^ :}
   S\" \x00\x00\x40\x80\xff" compressed ZLIB:DEFLATE-FRAMED
   compressed VEC:BYTES encoded HEX:ENCODE+ s" >" encoded VEC:APPEND
   s" q 200 0 0 200 0 0 cm /Im Do Q" encoded VEC:BYTES
   s" /Width 4 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /Filter [/ASCIIHexDecode /FlateDecode] /DecodeParms [null << /Predictor 15 /Columns 4 >>]"
   false a IMAGE-DOC a RENDER {: page:^ :}
   page 25 100 0 GRAY-PIX page 75 100 64 GRAY-PIX page 125 100 128 GRAY-PIX page 175 100 255 GRAY-PIX
   s" q 200 0 0 200 0 0 cm /Im Do Q" s" 00 40 80 ff>" s" /Width 4 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /Filter /ASCIIHexDecode"
   false a IMAGE-DOC a RENDER {: hex:^ :}
   hex 25 100 0 GRAY-PIX hex 75 100 64 GRAY-PIX hex 125 100 128 GRAY-PIX hex 175 100 255 GRAY-PIX
   [: s" /Im Do" s" 00004080ff>" s" /Width 4 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /Filter /ASCIIHexDecode /DecodeParms << /Predictor 15 /Columns 4 >>"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" /Im Do" s" z~>" s" /Width 3 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /Filter [/ASCII85Decode] /DecodeParms [<< /Predictor 15 /Columns 3 >>]"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" /Im Do" S\" \x03\x00\x00\x40\x80\x80" s" /Width 3 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /Filter /RunLengthDecode /DecodeParms << /Predictor 15 /Columns 3 >>"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ ;
: FAX-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x93\x51\x71\x00\x10\x01"
   s" /Width 8 /Height 4 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 8 >>"
   false a IMAGE-DOC a RENDER {: page:^ :}
   page 100 25 255 GRAY-PIX page 100 75 0 GRAY-PIX page 100 125 0 GRAY-PIX page 100 175 255 GRAY-PIX
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x93\x51\x71\x00\x10\x01"
   s" /Width 8 /Height 4 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter [/CCITTFaxDecode] /DecodeParms [<< /K -1 /Columns 8 /BlackIs1 true >>] /Decode [1 0]"
   false a IMAGE-DOC a RENDER {: inverted:^ :}
   inverted 100 25 255 GRAY-PIX inverted 100 75 0 GRAY-PIX inverted 100 125 0 GRAY-PIX inverted 100 175 255 GRAY-PIX
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x93\x51\x71\x00\x10\x01"
   s" /Width 8 /Height 4 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 8 /BlackIs1 true >>"
   false a IMAGE-DOC a RENDER {: black1:^ :}
   black1 100 25 0 GRAY-PIX black1 100 75 255 GRAY-PIX black1 100 125 255 GRAY-PIX black1 100 175 0 GRAY-PIX
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x93\x51\x71\x00\x10\x01"
   s" /Width 8 /Height 4 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 8 >> /Decode [0.25 0.75]"
   false a IMAGE-DOC a RENDER {: mapped:^ :}
   mapped 100 25 191 GRAY-PIX mapped 100 75 64 GRAY-PIX mapped 100 125 64 GRAY-PIX mapped 100 175 191 GRAY-PIX
   s" 1 0 0 rg q 200 0 0 200 0 0 cm /Im Do Q" S\" \x93\x51\x71\x00\x10\x01"
   s" /Width 8 /Height 4 /ImageMask true /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 8 >>"
   false a IMAGE-DOC a RENDER {: stencil:^ :}
   stencil 100 25 PIX 255 255 255 RGB= TTRUE stencil 100 75 PIX 255 0 0 RGB= TTRUE
   stencil 100 125 PIX 255 0 0 RGB= TTRUE stencil 100 175 PIX 255 255 255 RGB= TTRUE
   [: s" /Im Do" S\" \x80" s" /Width 8 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 9 >>"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x80" s" /Width 8 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 8 /EndOfBlock false >>"
   false a IMAGE-DOC a RENDER 100 100 255 GRAY-PIX
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \x80\x08\x00\x80" s" /Width 8 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 8 /EndOfBlock false >>"
   false a IMAGE-DOC a RENDER 100 100 255 GRAY-PIX
   [: s" /Im Do" S\" \xC0" s" /Width 8 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 8 /EndOfBlock false >>"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" /Im Do" S\" \xFF\x80" s" /Width 8 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 8 /Rows 0 /EndOfBlock false >>"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   s" q 200 0 0 200 0 0 cm /Im Do Q" S\" \xFF\x80" s" /Width 8 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 8 /Rows 1 /EndOfBlock false >>"
   false a IMAGE-DOC a RENDER 100 100 255 GRAY-PIX
   [: s" /Im Do" S\" \x80" s" /Width 8 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 8 >>"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ ;
: ESCAPED-IMAGES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q 50 0 0 50 20 20 cm /A#2342 Do Q q 50 0 0 50 120 20 cm /A#42 Do Q"
   S\" \xff\x00\x00" s" /Width 1 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 8" false
   S\" \x00\x00\xff" s" /Width 1 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 8" false
   s" /XObject << /A#2342 8 0 R /A#42 9 0 R >>" a PDF-FIXTURE:IMAGE-RESOURCE-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER {: page:^ :}
   page 45 155 PIX 255 0 0 RGB= TTRUE page 145 155 PIX 0 0 255 RGB= TTRUE ;
: KEY-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" 0 1 0 rg 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q"
   S\" \xC3\x40" s" /Width 2 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 2 /Mask [3 3 0 0 0 0]"
   true a IMAGE-DOC a RENDER {: rgb:^ :}
   rgb 50 100 PIX 0 255 0 RGB= TTRUE rgb 150 100 PIX 255 85 0 RGB= TTRUE
   s" 0 1 0 rg 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q"
   S\" \x1B" s" /Width 4 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 2 /Decode [1 0] /Mask [1 2]"
   false a IMAGE-DOC a RENDER {: gray:^ :}
   gray 25 100 PIX 255 255 255 RGB= TTRUE gray 75 100 PIX 0 255 0 RGB= TTRUE
   gray 125 100 PIX 0 255 0 RGB= TTRUE gray 175 100 PIX 0 0 0 RGB= TTRUE
   s" 0 1 0 rg 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q"
   S\" \x80\x00\x80\x01" s" /Width 2 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 16 /Mask [32768 32768]"
   true a IMAGE-DOC a RENDER {: wide:^ :}
   wide 50 100 PIX 0 255 0 RGB= TTRUE wide 150 100 PIX 128 128 128 RGB= TTRUE
   s" 0 1 0 rg 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q"
   S\" \x1B" s" /Width 4 /Height 1 /ColorSpace [/Indexed /DeviceGray 3 <004080FF>] /BitsPerComponent 2 /Decode [3 0] /Mask [0 1]"
   true a IMAGE-DOC a RENDER {: indexed:^ :}
   indexed 25 100 PIX 0 255 0 RGB= TTRUE indexed 75 100 PIX 0 255 0 RGB= TTRUE
   indexed 125 100 PIX 64 64 64 RGB= TTRUE indexed 175 100 PIX 0 0 0 RGB= TTRUE
   s" 0 1 0 rg 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q"
   S\" \xFF\x00\x00" s" /Width 1 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 8 /Mask [255 255 0 0 0 0] /SMask 9 0 R" false
   S\" \xFF" s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8" false
   a PDF-FIXTURE:IMAGE-MASKED-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER
   100 100 PIX 255 0 0 RGB= TTRUE
   s" 0 1 0 rg 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q"
   S\" \x93\x51\x71\x00\x10\x01"
   s" /Width 8 /Height 4 /ColorSpace /DeviceGray /BitsPerComponent 1 /Filter /CCITTFaxDecode /DecodeParms << /K -1 /Columns 8 >> /Mask [1 1]"
   false a IMAGE-DOC a RENDER {: fax:^ :}
   fax 100 25 PIX 0 255 0 RGB= TTRUE fax 100 75 PIX 0 0 0 RGB= TTRUE
   [: s" /Im Do" S\" \x00" s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 2 /Mask [0 4]"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" /Im Do" S\" \x00" s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 2 /Mask [2 1]"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" /Im Do" S\" \x00" s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 2 /Mask [0 1 2]"
      false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ ;
: IMAGE-CASES ( ^ARENA:arena -- )
   {: a:^ :} a RGB-IMAGE a ESCAPED-IMAGES a PACKED-CASES a CMYK-CASES a DECODE-CASES a INDEXED-CASES a KEY-CASES a ARMORED-IMAGE a FAX-CASES a JPEG-IMAGE a SOFT-CASES a PREDICTOR-CASES false a MASK-IMAGE true a MASK-IMAGE a WIDE-IMAGE
   17 19 true 3 a PDF-FIXTURE:IMAGE-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER {: repeated:^ :}
   repeated 11 181 PIX 0 0 0 RGB= TTRUE repeated 24 167 PIX 0 0 0 RGB= TTRUE
   [: s" /Im Do" s" " s" /Width 8 /Height 8 /ImageMask true" false a IMAGE-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ ;
EXPORT PDF-IMAGE:TILES-IN
: EXPECTED-SAMPLE ( n n n n -- n )
   {: x:n y:n channel:n bits:n :}
   x 13 * y 7 * + channel 5 * + {: mixed:n :}
   bits 16 = if mixed 255 and exit then
   1 bits lshift 1- {: max:n :} mixed max and 255 * max / ;
: ENCODE-SAMPLE ( n n n n -- n )
   {: x:n y:n channel:n bits:n :}
   x y channel bits EXPECTED-SAMPLE {: expected:n :}
   bits 16 = if expected 257 * else expected 1 bits lshift 1- * 255 / then ;
: CMYK-RAW ( n n n n -- n )
   {: x:n y:n ch:n bits:n :}
   bits 16 = if x 997 * y 313 * + ch 127 * + 17 + 65535 and
   else x y ch bits ENCODE-SAMPLE then ;
: CMYK-EXPECT ( n n n n -- n )
   {: x:n y:n ch:n bits:n :}
   1 bits lshift 1- {: maximum:n :}
   x y ch bits CMYK-RAW x y 3 bits CMYK-RAW + s>f maximum s>f f/
   1.0 FMATH:FMIN 1.0 swap f- 255.0 f* FMATH:FROUND ;
: PACKED-ROW ( n n n n ^VEC:vector<u8> -- )
   {: w:n y:n c:n bits:n bytes:^ :}
   0 0 w 0 ?do c 0 ?do
      {: acc:n used:n :} j y i bits c 4 = if CMYK-RAW else ENCODE-SAMPLE then {: sample:n :}
      bits 16 = if sample 8 rshift >U8 bytes VEC:PUSH c! sample 255 and >U8 bytes VEC:PUSH c! acc used
      else acc bits lshift sample or used bits + {: value:n count:n :}
         count 8 = if value >U8 bytes VEC:PUSH c! 0 0 else value count then
      then
   loop loop {: acc:n used:n :}
   used 0<> if acc 8 used - lshift >U8 bytes VEC:PUSH c! then ;
: CMYK-DECODED-NUMERATOR ( n n n n -- n )
   {: x:n y:n ch:n bits:n :}
   1 bits lshift 1- {: maximum:n :}
   x y ch bits CMYK-RAW {: raw:n :}
   ch case
      0 of maximum 2 * raw 7 * + endof
      1 of maximum raw - 10 * endof
      2 of raw 10 * maximum 2 * - 0 max endof
      3 of raw 4 * endof 0 swap
   endcase ;
\ Float interpolation can straddle a mathematical half-byte boundary;
\ only exact half cases may differ by one, all other samples must match.
: EXPECT-MAPPED ( n n n n -- n bool )
   {: x:n y:n ch:n bits:n :}
   1 bits lshift 1- 10 * {: denominator:n :}
   x y ch bits CMYK-DECODED-NUMERATOR x y 3 bits CMYK-DECODED-NUMERATOR + denominator min
   denominator swap - 255 * {: numerator:n :}
   numerator denominator 2 / + denominator / numerator denominator mod 2 * denominator = ;
: CMYK-CHECK ( n n n n n bool -- )
   {: actual:n x:n y:n ch:n bits:n mapped:bool :}
   mapped if x y ch bits EXPECT-MAPPED {: expected:n tie:bool :}
      tie if actual expected - abs 1 <= TTRUE else actual expected T= then
   else actual x y ch bits CMYK-EXPECT T= then ;
: SAMPLE-TILE ( str n n n n n n bool ^n -- )
   {: bytes:str x:n y:n w:n h:n c:n bits:n mapped:bool count:^ :}
   bytes STR:LEN w h * 4 * T=
   h 0 ?do w 0 ?do
      bytes STR:DATA j w * i + 4 * + {: p:^ :}
      c 1 = if
         x i + y j + 0 bits EXPECTED-SAMPLE {: expected:n :}
         p c@ expected T= p 1+ c@ expected T= p 2 + c@ expected T=
      else c 4 = if
         p c@ x i + y j + 2 bits mapped CMYK-CHECK
         p 1+ c@ x i + y j + 1 bits mapped CMYK-CHECK
         p 2 + c@ x i + y j + 0 bits mapped CMYK-CHECK
      else
         p c@ x i + y j + 2 bits EXPECTED-SAMPLE T=
         p 1+ c@ x i + y j + 1 bits EXPECTED-SAMPLE T=
         p 2 + c@ x i + y j + 0 bits EXPECTED-SAMPLE T=
      then then p 3 + c@ 255 T=
   loop loop w h * count +! ;
: SAMPLE-PICTURE ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style ^PDF:index n n bool ^n ^ARENA:arena -- )
   {: image:PDF-TEXT:image matrix:PDF-GRAPHICS:matrix style:^ ix:^ c:n bits:n mapped:bool count:^ owner:^ :}
   ix image style PDF--GRAPHICS-STYLE:FILL [: c bits mapped count SAMPLE-TILE ;] owner TILES-IN ;
: SAMPLE-CASE-IN ( n n n bool ^ARENA:arena ^ARENA:arena -- n )
   {: width:n c:n bits:n mapped:bool a:^ owner:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: bytes:^ :}
   3 0 ?do width i c bits bytes PACKED-ROW loop
   SB-RESET s" /Width " SB-APPEND width N+ s"  /Height 3 /ColorSpace " SB-APPEND
   c 1 = if s" /DeviceGray" else c 4 = if s" /DeviceCMYK" else s" /DeviceRGB" then then SB-APPEND
   s"  /BitsPerComponent " SB-APPEND bits N+
   mapped if s"  /Decode [0.2 0.9 1 0 -0.2 0.8 0 0.4]" SB-APPEND then
   s" /Im Do" bytes VEC:BYTES SB$ true a IMAGE-DOC {: ix:^ :}
   al [type] n ALLOC:NEW {: count:^ :}
   ix [: ix swap [: 2drop -1 ;] [: 2drop drop 0.0 ;] [: drop drop 2drop ;]
      [: ix c bits mapped count owner SAMPLE-PICTURE ;] [: drop ;] PDF-TEXT:PAGE-VISIT-PAINTED ;] PDF:PAGES-EACH 1 T=
   count @ width 3 * T= owner ARENA:PEAK ;
: SAMPLE-CASE ( n n n bool -- n )
   {: w:n c:n bits:n mapped:bool :} ARENA:NEW {: a:^ :} ARENA:NEW {: owner:^ :}
   [: w c bits mapped a owner SAMPLE-CASE-IN ;] [: owner ARENA:RELEASE a ARENA:RELEASE ;] finally ;
: SAMPLE-PROPERTIES ( -- )
   3 0 ?do
      i 0= if 1 else i 1 = if 3 else 4 then then {: c:n :}
      5 0 ?do 1 i lshift {: bits:n :}
         16385 c bits false SAMPLE-CASE 32769 c bits false SAMPLE-CASE 2dup T=
         s" packed tiled decoder peak bytes: " type . . cr
      loop
   loop
   16385 4 16 true SAMPLE-CASE 32769 4 16 true SAMPLE-CASE 2dup T=
   s" mapped CMYK decoder peak bytes: " type . . cr ;
: TILE-CHECK ( str n n n n ^n n -- )
   {: bytes:str x:n y:n w:n h:n count:^ alpha:n :}
   x 0= y count @ 2000 / = and w 2000 = and h 0 > and
   bytes STR:LEN w h * 4 * = and bytes STR:LEN 65536 <= and 0= if PDF:E-SYNTAX throw then
   bytes STR:DATA c@ 0 <> bytes STR:DATA 3 + c@ alpha <> or if PDF:E-SYNTAX throw then
   w h * count +! ;
: TILE-EVENT ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style ^PDF:index ^n n ^ARENA:arena -- )
   {: image:PDF-TEXT:image m:PDF-GRAPHICS:matrix style:^ ix:^ count:^ alpha:n owner:^ :}
   ix image style PDF--GRAPHICS-STYLE:FILL [: count alpha TILE-CHECK ;] owner TILES-IN ;
: IMAGE-MARK-IN ( n ^ARENA:arena ^ARENA:arena -- n )
   {: height:n a:^ owner:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: bytes:^ :}
   bytes 2000 height * VEC:RESIZE-N 0 >U8 bytes VEC:SPAN SPAN:FILL
   SB-RESET s" /Width 2000 /Height " SB-APPEND height N+ s" /ColorSpace /DeviceGray /BitsPerComponent 8" SB-APPEND
   s" /Im Do" bytes VEC:BYTES SB$ true a IMAGE-DOC {: ix:^ :}
   al [type] n ALLOC:NEW {: count:^ :} 0 count !
   ix [: ix swap [: 2drop -1 ;] [: 2drop drop 0.0 ;] [: drop drop 2drop ;]
      [: ix count 255 owner TILE-EVENT ;]
      [: drop ;] PDF-TEXT:PAGE-VISIT-PAINTED ;] PDF:PAGES-EACH 1 = TTRUE
   count @ 2000 height * T= owner ARENA:PEAK ;
: IMAGE-MARK ( n -- n )
   {: h:n :} ARENA:NEW {: a:^ :} ARENA:NEW {: owner:^ :}
   [: h a owner IMAGE-MARK-IN ;] [: owner ARENA:RELEASE a ARENA:RELEASE ;] finally ;
: MASK-MARK-IN ( n bool ^ARENA:arena ^ARENA:arena -- n )
   {: height:n predicted:bool a:^ owner:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: pixels:^ :} al VEC:NEW-BYTES {: samples:^ :}
   pixels 2000 height * VEC:RESIZE-N 0 >U8 pixels VEC:SPAN SPAN:FILL
   samples predicted if 2001 else 2000 then height * VEC:RESIZE-N 128 >U8 samples VEC:SPAN SPAN:FILL
   predicted if height 0 ?do 0 >U8 samples i 2001 * VEC:AT c! loop then
   SB-RESET s" /Width 2000 /Height " SB-APPEND height N+ s" /ColorSpace /DeviceGray /BitsPerComponent 8" SB-APPEND
   predicted if s"  /DecodeParms << /Columns 2000 /Predictor 15 >>" SB-APPEND then
   SB$ a ARENA:COPY {: maskdict:str :} SB-RESET s" /Width 2000 /Height " SB-APPEND height N+
   s" /ColorSpace /DeviceGray /BitsPerComponent 8 /SMask 9 0 R" SB-APPEND
   s" /Im Do" pixels VEC:BYTES SB$ true samples VEC:BYTES maskdict true a PDF-FIXTURE:IMAGE-MASKED-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   al [type] n ALLOC:NEW {: count:^ :}
   ix [: ix swap [: 2drop -1 ;] [: 2drop drop 0.0 ;] [: drop drop 2drop ;]
      [: ix count 128 owner TILE-EVENT ;] [: drop ;] PDF-TEXT:PAGE-VISIT-PAINTED ;] PDF:PAGES-EACH 1 = TTRUE
   count @ 2000 height * T= owner ARENA:PEAK ;
: MASK-MARK ( n bool -- n )
   {: h:n predicted:bool :} ARENA:NEW {: a:^ :} ARENA:NEW {: owner:^ :}
   [: h predicted a owner MASK-MARK-IN ;] [: owner ARENA:RELEASE a ARENA:RELEASE ;] finally ;
: MASK-MEMORY ( -- )
   200 false MASK-MARK 2000 false MASK-MARK 2dup T= s" mask reader peak bytes: " type . . cr
   200 true MASK-MARK 2000 true MASK-MARK 2dup T= s" predicted mask reader peak bytes: " type . . cr ;
: IMAGE-MEMORY ( -- ) 200 IMAGE-MARK 2000 IMAGE-MARK T= ;
: STANDARD-GLYPH ( str n r r r n ^VEC:vector<u8> ^VEC:vector<r> -- )
   {: raw:str code:n off:r width:r step:r glyph:n out:^ advances:^ :}
   glyph advances VEC:COUNT 1+ T= raw out VEC:APPEND width advances VEC:PUSH ! ;
: STANDARD-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> ^VEC:vector<r> ^PDF-RENDER:page -- r )
   {: raw:str g:^ matrix:PDF-GRAPHICS:matrix fonts:^ out:^ advances:^ render:^ :}
   raw g matrix render [: out advances STANDARD-GLYPH ;] PDF-RENDER:SHOW-EACH ;
: STANDARD-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena str r -- )
   {: ix:^ p:^ a:^ expected:str width:r :}
   ix p a PDF-FONT:OPEN {: fonts:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   a ARENA:ALLOCATOR 0 [type] r VEC:NEW {: advances:^ :}
   ix p fonts 200 a PDF-RENDER:OPEN-VISIBLE {: render:^ :}
   [: ix p [: fonts PDF-FONT:RESOLVE ;] [: fonts out advances render STANDARD-SHOW ;]
      [: render PDF-RENDER:PAINT ;] [: render PDF-RENDER:IMAGE ;] [: render PDF-RENDER:OPERATOR ;] PDF-TEXT:PAGE-VISIT-PAINTED
      out VEC:BYTES expected T$=
      advances VEC:COUNT 3 T= advances 0 VEC:AT @ width f- fabs 0.00001 f< TTRUE
      render 1 PDF-RENDER:VISIBLE? TTRUE render 2 PDF-RENDER:VISIBLE? TTRUE
      render 3 PDF-RENDER:VISIBLE? TTRUE ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: STANDARD-CASE ( str str str r ^ARENA:arena -- )
   {: body:str dict:str expected:str width:r a:^ :}
   body dict a PDF-FIXTURE:STANDARD-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a expected width STANDARD-PAGE ;] PDF:PAGES-EACH 1 = TTRUE ;
: STANDARD-FAMILY ( str r ^ARENA:arena -- )
   {: name:str width:r a:^ :}
   SB-RESET s" << /Type /Font /Subtype /Type1 /BaseFont " SB-APPEND name SB-APPEND s"  >>" SB-APPEND
   s" BT /F1 20 Tf 20 20 Td (A) Tj 35 0 Td (') Tj 30 0 Td (.) Tj ET" SB$ S\" A\xe2\x80\x99." width a STANDARD-CASE ;
EXPORT PDF-FONT:FONT-AT
EXPORT PDF-FONT:GEOMETRY
EXPORT FONT:FONT>N
: SHARED-STANDARD-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena ^^PDF-FONT:fonts ^n -- )
   {: ix:^ p:^ a:^ slot:^ witness:^ :}
   slot @ NULL-PTR = if ix p a PDF-FONT:OPEN slot ! then
   slot @ {: fonts:^ :}
   s" /F1" p PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE {: id:n :}
   fonts id PDF-FONT:UNITS TTRUE 1000 T=
   fonts id FONT-AT fonts GEOMETRY MATCH option
      none OF PDF:E-STREAM-FORM throw ENDOF some OF FONT>N ENDOF ;MATCH {: identity:n :}
   witness @ 0= if identity witness ! else identity witness @ T= then ;
: SHARED-STANDARD ( ^ARENA:arena -- )
   {: a:^ :} 10 true a PDF-FIXTURE:SHARED-FONT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] ^PDF-FONT:fonts ALLOC:NEW {: slot:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: witness:^ :}
   [: ix [: ix swap a slot witness SHARED-STANDARD-PAGE ;] PDF:PAGES-EACH 10 T= ;]
   [: slot @ dup NULL-PTR <> if PDF-FONT:CLOSE else drop then ;] finally ;
: DIFF-SHARED-IN ( ^PDF:index ^PDF:page ^ARENA:arena ^PDF-FONT:fonts str r r r -- )
   {: ix:^ p:^ a:^ fonts:^ expected:str first-width:r second-width:r third-width:r :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   a ARENA:ALLOCATOR 0 [type] r VEC:NEW {: advances:^ :}
   ix p fonts 200 a PDF-RENDER:OPEN-VISIBLE {: render:^ :}
   ix p [: fonts PDF-FONT:RESOLVE ;] [: fonts out advances render STANDARD-SHOW ;]
   [: render PDF-RENDER:PAINT ;] [: render PDF-RENDER:IMAGE ;] [: render PDF-RENDER:OPERATOR ;] PDF-TEXT:PAGE-VISIT-PAINTED
   out VEC:BYTES expected T$= advances VEC:COUNT 3 T=
   advances 0 VEC:AT @ first-width f- fabs 0.00001 f< TTRUE
   advances 1 VEC:AT @ second-width f- fabs 0.00001 f< TTRUE
   advances 2 VEC:AT @ third-width f- fabs 0.00001 f< TTRUE
   s" /F1" p PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE {: first:n :}
   s" /F2" p PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE {: second:n :}
   fonts first FONT-AT fonts GEOMETRY MATCH option
      none OF PDF:E-STREAM-FORM throw ENDOF some OF FONT>N ENDOF ;MATCH
   fonts second FONT-AT fonts GEOMETRY MATCH option
      none OF PDF:E-STREAM-FORM throw ENDOF some OF FONT>N ENDOF ;MATCH T= ;
: DIFF-SHARED-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena str r r r -- )
   {: ix:^ p:^ a:^ expected:str first:r second:r third:r :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p a fonts expected first second third DIFF-SHARED-IN ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: DIFF-SHARED ( ^ARENA:arena -- )
   {: a:^ :}
   s" BT /F1 20 Tf 20 20 Td (A) Tj /F2 20 Tf 35 0 Td (A) Tj /F1 20 Tf 30 0 Td (C) Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding << /Differences [65 /bullet 67 /Aacute] >> >>"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
   a PDF-FIXTURE:DIFFERENT-FONTS VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a S" •AÁ" 7.0 13.34 13.34 DIFF-SHARED-PAGE ;] PDF:PAGES-EACH 1 T= ;
: MAC-SHARED ( ^ARENA:arena -- )
   {: a:^ :}
   s" BT /F1 20 Tf 20 20 Td <80> Tj /F2 20 Tf 35 0 Td <80> Tj /F1 20 Tf 30 0 Td <8E> Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /MacRomanEncoding >>"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>"
   a PDF-FIXTURE:DIFFERENT-FONTS VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a S" Ä€é" 13.34 11.12 11.12 DIFF-SHARED-PAGE ;] PDF:PAGES-EACH 1 T= ;
: ESCAPED-FONTS ( ^ARENA:arena -- )
   {: a:^ :}
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding << /Differences [65 /bullet] >> >>" {: first:str :}
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>" {: second:str :}
   s" BT /A#2342 20 Tf 20 100 Td (A) Tj /A#42 20 Tf 35 0 Td (A) Tj /A#2342 20 Tf 35 0 Td (A) Tj ET" first second s" /A#2342" s" /A#42"
   a PDF-FIXTURE:NAMED-FONTS VEC:BYTES a PDF:INDEX a RENDER {: escaped:^ :}
   s" BT /F1 20 Tf 20 100 Td (A) Tj /F2 20 Tf 35 0 Td (A) Tj /F1 20 Tf 35 0 Td (A) Tj ET" first second
   a PDF-FIXTURE:DIFFERENT-FONTS VEC:BYTES a PDF:INDEX a RENDER {: direct:^ :}
   escaped RASTER:PIXELS 2drop drop direct RASTER:PIXELS 2drop drop T$= ;
: EMBEDDED-RENDER ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: font:^ :}
   s" /usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" dup FS:FILE? 0= if drop s" /usr/share/fonts/TTF/DejaVuSans.ttf" then
   font FS:READ-FILE+ TTRUE
   font VEC:BYTES 32 s" /MacRomanEncoding" s" BT /F1 40 Tf 20 40 Td <DB> Tj 50 0 Td <8E> Tj 50 0 Td <80> Tj ET" s" " a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a s" ¤éÄ" 20.0 STANDARD-PAGE ;] PDF:PAGES-EACH 1 T=
   font VEC:BYTES 32 s" << /BaseEncoding /MacRomanEncoding >>" s" BT /F1 40 Tf 20 40 Td <AD> Tj 50 0 Td <8E> Tj 50 0 Td <80> Tj ET" s" " true a PDF-FIXTURE:SIMPLE-FONT-DOCUMENT VEC:BYTES a PDF:INDEX {: dict:^ :}
   dict [: dict swap a s" ›éÄ" 20.0 STANDARD-PAGE ;] PDF:PAGES-EACH 1 T=
   font VEC:BYTES 32 s" << /BaseEncoding /MacRomanEncoding >>" s" BT /F1 40 Tf 20 40 Td <AD> Tj 50 0 Td <8E> Tj 50 0 Td <80> Tj ET" s" " a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT VEC:BYTES a PDF:INDEX {: raw:^ :}
   dict a RENDER RASTER:PIXELS 2drop drop raw a RENDER RASTER:PIXELS 2drop drop T$=
   font VEC:BYTES 4 s" /WinAnsiEncoding" s" BT /F1 40 Tf 20 40 Td (A) Tj 50 0 Td (B) Tj 50 0 Td (C) Tj ET" s" 1 begincodespacerange <00><FF> endcodespacerange 3 beginbfchar <41><0058> <42><0059> <43><005A> endbfchar" a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT VEC:BYTES a PDF:INDEX {: sym:^ :}
   sym [: sym swap a s" XYZ" 20.0 STANDARD-PAGE ;] PDF:PAGES-EACH 1 T= ;
: POSTSCRIPT-RENDER ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: otf:^ :} al VEC:NEW-BYTES {: pfb:^ :}
   s" /usr/share/fonts/opentype/urw-base35/NimbusSans-Regular.otf" otf FS:READ-FILE+ TTRUE
   s" /usr/share/fonts/X11/Type1/NimbusSans-Regular.pfb" pfb FS:READ-FILE+ TTRUE
   pfb VEC:BYTES a PDF-FIXTURE:TYPE1-PARTS {: type1:str fields:str :}
   s" BT /F1 40 Tf 20 40 Td (A) Tj 50 0 Td (B) Tj 50 0 Td (C) Tj ET" {: body:str :}
   s" << /BaseEncoding /WinAnsiEncoding /Differences [65 /A /B /C] >>" {: encoding:str :}
   type1 encoding body s" " true s" /FontFile" fields a PDF-FIXTURE:POSTSCRIPT-DOCUMENT VEC:BYTES a PDF:INDEX {: first:^ :}
   first [: first swap a s" ABC" 20.0 STANDARD-PAGE ;] PDF:PAGES-EACH 1 T=
   otf VEC:BYTES PDF-FIXTURE:CFF-DATA encoding body s" " false s" /FontFile3" s"  /Subtype /Type1C" a PDF-FIXTURE:POSTSCRIPT-DOCUMENT VEC:BYTES a PDF:INDEX {: second:^ :}
   second [: second swap a s" ABC" 20.0 STANDARD-PAGE ;] PDF:PAGES-EACH 1 T=
   body s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding << /BaseEncoding /WinAnsiEncoding /Differences [65 /A /B /C] >> /FirstChar 65 /LastChar 67 /Widths [500 500 500] >>"
   a PDF-FIXTURE:STANDARD-DOCUMENT VEC:BYTES a PDF:INDEX {: reference:^ :}
   first a RENDER RASTER:PIXELS 2drop drop {: p:str :}
   second a RENDER RASTER:PIXELS 2drop drop {: c:str :}
   reference a RENDER RASTER:PIXELS 2drop drop {: r:str :}
   p r T$= c r T$=
   pfb VEC:BYTES a PDF-FIXTURE:TYPE1-CUSTOM {: custom:str lengths:str :}
   custom s" " body s" " true s" /FontFile" lengths a PDF-FIXTURE:POSTSCRIPT-DOCUMENT VEC:BYTES a PDF:INDEX {: built:^ :}
   built [: built swap a s" BAC" 20.0 STANDARD-PAGE ;] PDF:PAGES-EACH 1 T=
   s" BT /F1 40 Tf 20 40 Td (B) Tj 50 0 Td (A) Tj 50 0 Td (C) Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding /FirstChar 65 /LastChar 67 /Widths [500 500 500] >>"
   a PDF-FIXTURE:STANDARD-DOCUMENT VEC:BYTES a PDF:INDEX {: want:^ :}
   built a RENDER RASTER:PIXELS 2drop drop want a RENDER RASTER:PIXELS 2drop drop T$=
   otf VEC:BYTES PDF-FIXTURE:CFF-DATA s" " body s" " false s" /FontFile3" s"  /Subtype /Type1C" a PDF-FIXTURE:POSTSCRIPT-DOCUMENT VEC:BYTES a PDF:INDEX {: cf:^ :}
   cf [: cf swap a s" ABC" 20.0 STANDARD-PAGE ;] PDF:PAGES-EACH 1 T=
   cf a RENDER RASTER:PIXELS 2drop drop r T$=
   [: otf VEC:BYTES s" /WinAnsiEncoding" s" BT /F1 40 Tf 20 40 Td (A) Tj ET" s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfchar <41><005A> endbfchar" true s" /FontFile3" s"  /Subtype /OpenType" a PDF-FIXTURE:POSTSCRIPT-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ ;
\ A code ToUnicode lacks paints as one it names.
: UNMAPPED-RENDER ( ^ARENA:arena -- )
   {: a:^ :}
   s" BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET" {: body:str :}
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding /FirstChar 65 /LastChar 67 /Widths 9 0 R " {: font:str :}
   body s" 1 begincodespacerange <00><FF> endcodespacerange 2 beginbfchar <41><0041> <42><0042> endbfchar"
      font s" [500 600 700]" 0 0 a PDF-FIXTURE:FONT-DOCUMENT-IN VEC:BYTES a PDF:INDEX a RENDER {: part:^ :}
   body s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfrange <41><43><0041> endbfrange"
      font s" [500 600 700]" 0 0 a PDF-FIXTURE:FONT-DOCUMENT-IN VEC:BYTES a PDF:INDEX a RENDER {: whole:^ :}
   whole WHITE-COUNT 40000 < TTRUE
   part RASTER:PIXELS 2drop drop whole RASTER:PIXELS 2drop drop T$= ;
: PICTURE ( ^VEC:vector<u8> ^ARENA:arena -- str )
   {: doc:^ a:^ :} doc VEC:BYTES a PDF:INDEX a RENDER RASTER:PIXELS 2drop drop ;
: ABC-FONT ( str str ^ARENA:arena -- ^VEC:vector<u8> )
   {: body:str encoding:str a:^ :}
   SB-RESET s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 65 /LastChar 67 /Widths [700 1000 700] /Encoding " SB-APPEND
   encoding SB-APPEND s"  >>" SB-APPEND
   body SB$ a PDF-FIXTURE:STANDARD-DOCUMENT ;
: ABC$ ( -- str ) s" BT /F1 40 Tf 20 100 Td (ABC) Tj ET" ;
\ The standard fonts' .notdef is empty: A and C stand as if shown alone.
: ABSENT-STANDARD ( ^ARENA:arena -- )
   {: a:^ :}
   s" BT /F1 40 Tf 20 100 Td (A) Tj 68 0 Td (C) Tj ET" s" /WinAnsiEncoding" a ABC-FONT a PICTURE {: wide:str :}
   ABC$ s" << /Differences [66 /g17] >>" a ABC-FONT a PICTURE wide T$=
   ABC$ s" << /Differences [66 /nonsenseglyph] >>" a ABC-FONT a PICTURE wide T$=
   ABC$ s" << /Differences [66 /a1] >>" a ABC-FONT a PICTURE wide T$=
   ABC$ s" << /Differences [66 /A.swash] >>" a ABC-FONT a PICTURE wide T$=
   s" BT /F1 40 Tf 20 100 Td (A) Tj 28 0 Td (C) Tj ET" s" /WinAnsiEncoding" a ABC-FONT a PICTURE {: narrow:str :}
   s" BT /F1 40 Tf 20 100 Td <410143> Tj ET" s" /WinAnsiEncoding" a ABC-FONT a PICTURE narrow T$=
   s" BT /F1 40 Tf 20 100 Td <417F43> Tj ET" s" /MacRomanEncoding" a ABC-FONT a PICTURE narrow T$= ;
: ABSENT-POSTSCRIPT ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES {: otf:^ :} al VEC:NEW-BYTES {: pfb:^ :}
   s" /usr/share/fonts/opentype/urw-base35/NimbusSans-Regular.otf" otf FS:READ-FILE+ TTRUE
   s" /usr/share/fonts/X11/Type1/NimbusSans-Regular.pfb" pfb FS:READ-FILE+ TTRUE
   s" BT /F1 40 Tf 20 100 Td (A) Tj 40 0 Td (C) Tj ET" {: apart:str :}
   s" << /BaseEncoding /WinAnsiEncoding /Differences [66 /g17] >>" {: g17:str :}
   pfb VEC:BYTES a PDF-FIXTURE:TYPE1-PARTS {: type1:str fields:str :}
   type1 g17 ABC$ s" " false s" /FontFile" fields a PDF-FIXTURE:POSTSCRIPT-DOCUMENT a PICTURE
   type1 g17 apart s" " false s" /FontFile" fields a PDF-FIXTURE:POSTSCRIPT-DOCUMENT a PICTURE T$=
   otf VEC:BYTES PDF-FIXTURE:CFF-DATA {: cff:str :}
   cff g17 ABC$ s" " false s" /FontFile3" s"  /Subtype /Type1C" a PDF-FIXTURE:POSTSCRIPT-DOCUMENT a PICTURE
   cff g17 apart s" " false s" /FontFile3" s"  /Subtype /Type1C" a PDF-FIXTURE:POSTSCRIPT-DOCUMENT a PICTURE T$=
   \ The font program's own encoding names A, B and C alone.
   pfb VEC:BYTES a PDF-FIXTURE:TYPE1-CUSTOM {: custom:str lengths:str :}
   custom s" " s" BT /F1 40 Tf 20 100 Td (ADC) Tj ET" s" " false s" /FontFile" lengths a PDF-FIXTURE:POSTSCRIPT-DOCUMENT a PICTURE
   custom s" " apart s" " false s" /FontFile" lengths a PDF-FIXTURE:POSTSCRIPT-DOCUMENT a PICTURE T$= ;
\ Takes the font's (1, 0) cmap subtable, the one a symbolic font is read by,
\ out of its platform.
: HIDE-ROMAN ( str -- )
   PDF-SFNT:CMAP STR:DATA {: cmap:^ :}
   cmap 2 + BE:U16@ 0 ?do cmap 4 + i 8 * + {: row:^ :}
      row BE:U16@ 1 = if 9 >U8 row 1+ c! then loop ;
: ABSENT-TRUETYPE ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: bytes:^ :}
   FONT$ bytes FS:READ-FILE+ TTRUE bytes VEC:BYTES {: font:str :}
   s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfchar <41><0041> endbfchar" {: map:str :}
   \ DejaVu Sans A and C are its glyphs 36 and 38; its .notdef is a box.
   s" BT /F1 40 Tf 20 100 Td <002400000026> Tj ET" font s" " 1 a PDF-FIXTURE:CID-GEOMETRY-CONTENT a PICTURE {: boxed:str :}
   s" BT /F1 40 Tf 20 100 Td <0024> Tj 40 0 Td <0026> Tj ET" font s" " 1 a PDF-FIXTURE:CID-GEOMETRY-CONTENT a PICTURE {: bare:str :}
   boxed bare STR:= TFALSE
   font 32 s" << /BaseEncoding /WinAnsiEncoding /Differences [66 /g17] >>" ABC$ s" " a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT a PICTURE boxed T$=
   s" BT /F1 40 Tf 20 100 Td <410143> Tj ET" {: low:str :}
   font 4 s" " low map a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT a PICTURE boxed T$=
   font 32 s" /WinAnsiEncoding" low s" " a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT a PICTURE bare T$=
   \ CID 2 takes CID 0, whose glyph is past the font's last.
   s" BT /F1 40 Tf 20 100 Td <000100020001> Tj ET" font S\" \xff\xf0\x00\x24" 2 a PDF-FIXTURE:CID-GEOMETRY-CONTENT a PICTURE
   s" BT /F1 40 Tf 20 100 Td <0001> Tj 40 0 Td <0001> Tj ET" font S\" \xff\xf0\x00\x24" 2 a PDF-FIXTURE:CID-GEOMETRY-CONTENT a PICTURE T$=
   font HIDE-ROMAN
   [: font 4 s" " ABC$ map a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT a PICTURE drop ;] PDF:E-STREAM-FORM TTHROWSQ ;
: EVENT+ ( str n r r r ^VEC:vector<u8> -- )
   {: text:str code:n off:r width:r step:r out:^ :}
   SB-RESET text SB-APPEND code N+ off FMATH:FROUND N+ width FMATH:FROUND N+ step FMATH:FROUND N+ SB$ out VEC:APPEND ;
: BOTH-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^PDF-RENDER:page ^VEC:vector<u8> ^VEC:vector<u8> -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix fonts:^ render:^ drawn:^ read:^ :}
   raw g fonts [: read EVENT+ ;] PDF-FONT:GLYPHS-EACH drop
   raw g m render [: drop drawn EVENT+ ;] PDF-RENDER:SHOW-EACH ;
: ABSENT-EVENTS ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: drawn:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: read:^ :}
   ix p fonts 200 a PDF-RENDER:OPEN-VISIBLE {: render:^ :}
   [: ix p [: fonts PDF-FONT:RESOLVE ;] [: fonts render drawn read BOTH-SHOW ;]
      [: render PDF-RENDER:PAINT ;] [: render PDF-RENDER:IMAGE ;] [: render PDF-RENDER:OPERATOR ;] PDF-TEXT:PAGE-VISIT-PAINTED
      drawn VEC:BYTES s" A65 0 28 28 66 28 40 40 C67 68 28 28 " T$= read VEC:BYTES drawn VEC:BYTES T$=
      render 1 PDF-RENDER:VISIBLE? TTRUE render 2 PDF-RENDER:VISIBLE? TFALSE render 3 PDF-RENDER:VISIBLE? TTRUE
      fonts 0 66 PDF-FONT:GLYPH-BOUNDS TTRUE 1000 T= 0 T= 0 T= 0 T= 0 T= ;] [: fonts PDF-FONT:CLOSE ;] finally ;
\ A code its font has no glyph for shows the font's .notdef or nothing, and
\ leaves the glyphs beside it in their places.
: ABSENT-CASES ( ^ARENA:arena -- )
   {: a:^ :} a ABSENT-STANDARD a ABSENT-POSTSCRIPT a ABSENT-TRUETYPE
   ABC$ s" << /Differences [66 /g17] >>" a ABC-FONT VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a ABSENT-EVENTS ;] PDF:PAGES-EACH 1 T= ;
\ A font the file does not hold: `name` with its Flags, letters A to C.
: UNHELD$ ( str str str str -- str )
   {: name:str flags:str widths:str more:str :}
   SB-RESET s" << /Type /Font /Subtype /TrueType /BaseFont " SB-APPEND name SB-APPEND
   s"  /FirstChar 65 /LastChar 67 /Widths " SB-APPEND widths SB-APPEND
   s"  /FontDescriptor << /Type /FontDescriptor /Ascent 905 /Descent -212 /Flags " SB-APPEND flags SB-APPEND
   s"  >> " SB-APPEND more SB-APPEND s"  >>" SB-APPEND SB$ ;
: UNHELD ( str str str str str ^ARENA:arena -- str )
   {: body:str name:str flags:str widths:str more:str a:^ :}
   body name flags widths more UNHELD$ a PDF-FIXTURE:STANDARD-DOCUMENT a PICTURE ;
: NAMED-STANDARD ( str str ^ARENA:arena -- str )
   {: body:str name:str a:^ :}
   SB-RESET s" << /Type /Font /Subtype /Type1 /BaseFont " SB-APPEND name SB-APPEND s"  /Encoding /WinAnsiEncoding >>" SB-APPEND
   body SB$ a PDF-FIXTURE:STANDARD-DOCUMENT a PICTURE ;
: ANSI$ ( -- str ) s" /Encoding /WinAnsiEncoding" ;
\ The standard font's own widths draw the standard font's picture.
: STANDS-FOR ( str str str str ^ARENA:arena -- )
   {: name:str flags:str widths:str standard:str a:^ :}
   ABC$ name flags widths ANSI$ a UNHELD ABC$ standard a NAMED-STANDARD T$= ;
: UNHELD-COMPOSITE ( str ^ARENA:arena -- str )
   {: unicode:str a:^ :}
   s" BT /F1 40 Tf 20 100 Td <00410002> Tj ET" unicode
   s" << /Type /Font /Subtype /Type0 /BaseFont /ArialMT /Encoding /Identity-H /DescendantFonts [9 0 R] "
   s" << /Type /Font /Subtype /CIDFontType2 /BaseFont /ArialMT /DW 667 /FontDescriptor << /Flags 4 >> >>"
   0 0 a PDF-FIXTURE:FONT-DOCUMENT-IN a PICTURE ;
: STAND-IN-CASES ( ^ARENA:arena -- )
   {: a:^ :} s" a font not held" T-LABEL
   s" /ArialMT" s" 32" s" [667 667 722]" s" /Helvetica" a STANDS-FOR
   s" /ABCDEF+Arial,Bold#49talic" s" 32" s" [722 722 722]" s" /Helvetica-BoldOblique" a STANDS-FOR
   s" /Times#20New#20Roman" s" 32" s" [722 667 667]" s" /Times-Roman" a STANDS-FOR
   s" /CourierNewPS-BoldMT" s" 32" s" [600 600 600]" s" /Courier-Bold" a STANDS-FOR
   s" /Odd" s" 98" s" [611 611 667]" s" /Times-Italic" a STANDS-FOR
   s" /Odd" s" 33" s" [600 600 600]" s" /Courier" a STANDS-FOR
   \ A letter is drawn at the width the file states.
   s" BT /F1 40 Tf 20 100 Td (A) Tj ET" s" /ArialMT" s" 32" s" [1334 667 722]" ANSI$ a UNHELD
   s" BT 200 Tz /F1 40 Tf 20 100 Td (A) Tj ET" s" /Helvetica" a NAMED-STANDARD T$=
   \ No Encoding of a symbolic font names its codes; its ToUnicode does.
   [: ABC$ s" /Odd" s" 4" s" [667 667 722]" ANSI$ a UNHELD drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: ABC$ s" /Wingdings-Regular" s" 4" s" [667 667 722]" ANSI$ a UNHELD drop ;] PDF:E-STREAM-FORM TTHROWSQ
   \ A composite font has its letters from its ToUnicode, or is refused.
   s" 1 begincodespacerange <0000><FFFF> endcodespacerange 2 beginbfchar <0041><0041> <0002><0042> endbfchar" a UNHELD-COMPOSITE
   s" BT /F1 40 Tf 20 100 Td (AB) Tj ET" s" /Helvetica" a NAMED-STANDARD T$=
   [: s" 1 begincodespacerange <0000><FFFF> endcodespacerange 2 beginbfchar <0041><0041> <0002><4E2D> endbfchar" a UNHELD-COMPOSITE drop ;] PDF:E-STREAM-FORM TTHROWSQ ;
: TYPE3-A$ ( -- str ) s" 500 0 0 0 400 600 d1 0 0 400 600 re f" ;
: TYPE3-B$ ( -- str ) s" 650 0 100 0 500 650 d1 q 1 0 0 1 100 0 cm 0 0 m 400 0 l 200 650 l h f Q" ;
\ A document whose font has lost its ToUnicode: each text and its glyph.
: UNTOLD ( ^VEC:vector<u8> str r ^ARENA:arena -- )
   {: doc:^ expected:str width:r a:^ :}
   doc VEC:BYTES s" /ToUnicode" s" /NoUnicode" PDF-FIXTURE:RENAME
   doc VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a expected width STANDARD-PAGE ;] PDF:PAGES-EACH 1 T= ;
: UNTOLD-CASES ( ^ARENA:arena -- )
   {: a:^ :} s" a font without ToUnicode" T-LABEL
   s" BT /F1 40 Tf 20 20 Td (A) Tj 50 0 Td (B) Tj 50 0 Td (A) Tj ET" TYPE3-A$ TYPE3-B$ s" [0.001 0 0 0.001 0 0]" s" [0 0 500 650]"
   a PDF-FIXTURE:TYPE3-DOCUMENT s" ABA" 20.0 a UNTOLD
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: font:^ :} FONT$ font FS:READ-FILE+ TTRUE
   \ The Mac table finds a symbolic font's glyphs, its Unicode one their letters.
   font VEC:BYTES 4 s" /WinAnsiEncoding" s" BT /F1 40 Tf 20 40 Td (A) Tj 50 0 Td (.) Tj 50 0 Td <8E> Tj ET" s" " a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT
   s" A.é" 20.0 a UNTOLD
   s" BT /F1 40 Tf 20 40 Td <0001> Tj 50 0 Td <0002> Tj 50 0 Td <0001> Tj ET" font VEC:BYTES S\" \x00\x00\x00\x24\x00\x25" 2 a PDF-FIXTURE:CID-GEOMETRY-CONTENT
   s" ABA" 20.0 a UNTOLD
   \ Where no list knows a glyph's name, the font's Unicode table tells its letter.
   s" BT /F1 40 Tf 20 40 Td (A) Tj 50 0 Td (B) Tj 50 0 Td (A) Tj ET" {: body:str :}
   font VEC:BYTES 4 s" << /Differences [65 /g36] >>" body s" " a PDF-FIXTURE:SIMPLE-ENCODED-DOCUMENT s" ABA" 20.0 a UNTOLD ;
\ A font whose only glyph's name no list knows is drawn by its own encoding.
: ODD-NAMES ( ^ARENA:arena -- )
   {: a:^ :} s" a glyph name no list knows" T-LABEL
   a PDF-FIXTURE:ODD-TYPE1 {: font:str fields:str :}
   font s" " s" BT /F1 40 Tf 20 40 Td (A) Tj 50 0 Td (A) Tj 50 0 Td (A) Tj ET" s" " true s" /FontFile" fields a PDF-FIXTURE:POSTSCRIPT-DOCUMENT VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a s" " 20.0 STANDARD-PAGE ;] PDF:PAGES-EACH 1 T= ;
: STANDARD-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   a POSTSCRIPT-RENDER a EMBEDDED-RENDER a SHARED-STANDARD a DIFF-SHARED a MAC-SHARED a ESCAPED-FONTS a UNMAPPED-RENDER a ABSENT-CASES
   [: a STAND-IN-CASES ;] T-CASE [: a UNTOLD-CASES ;] T-CASE [: a ODD-NAMES ;] T-CASE
   s" BT /F1 20 Tf 20 20 Td <DB> Tj 35 0 Td <8E> Tj 30 0 Td <80> Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /MacRomanEncoding >>"
   S" ¤éÄ" 11.12 a STANDARD-CASE
   s" BT /F1 20 Tf 20 20 Td (A) Tj 35 0 Td (B) Tj 30 0 Td (C) Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding << /BaseEncoding /WinAnsiEncoding /Differences [65 /unknown 65 /bull#65t /f_i /Aacute] >> >>"
   S" •fiÁ" 7.0 a STANDARD-CASE
   s" BT /F1 20 Tf 20 20 Td <01> Tj 35 0 Td <02> Tj 30 0 Td <03> Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /ZapfDingbats /Encoding << /Differences [1 /a20 /a71 /a206] >> >>"
   S" ✔●❰" 16.92 a STANDARD-CASE
   s" /Helvetica" 13.34 a STANDARD-FAMILY s" /Helvetica-Bold" 14.44 a STANDARD-FAMILY
   s" /Helvetica-Oblique" 13.34 a STANDARD-FAMILY s" /Helvetica-BoldOblique" 14.44 a STANDARD-FAMILY
   s" /Times-Roman" 14.44 a STANDARD-FAMILY s" /Times-Bold" 14.44 a STANDARD-FAMILY
   s" /Times-Italic" 12.22 a STANDARD-FAMILY s" /Times-BoldItalic" 13.34 a STANDARD-FAMILY
   s" /Courier" 12.0 a STANDARD-FAMILY s" /Courier-Bold" 12.0 a STANDARD-FAMILY
   s" /Courier-Oblique" 12.0 a STANDARD-FAMILY s" /Courier-BoldOblique" 12.0 a STANDARD-FAMILY
   s" BT /F1 20 Tf 20 20 Td (A) Tj 35 0 Td (B) Tj 30 0 Td (C) Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Symbol >>" S" ΑΒΧ" 14.44 a STANDARD-CASE
   s" BT /F1 20 Tf 20 20 Td <21> Tj 35 0 Td <22> Tj 30 0 Td <80> Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /ZapfDingbats >>" S" ✁✂❨" 19.48 a STANDARD-CASE
   s" BT /F1 20 Tf 20 20 Td (A') Tj 30 0 Td (.) Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>" S\" A\xe2\x80\x99." 13.34 a STANDARD-CASE
   s" BT /F1 20 Tf 20 20 Td (A') Tj 30 0 Td (.) Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Courier /Encoding /WinAnsiEncoding >>" s" A'." 12.0 a STANDARD-CASE
   s" BT /F1 20 Tf 20 20 Td (A') Tj 30 0 Td (.) Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Times-Roman >>" S\" A\xe2\x80\x99." 14.44 a STANDARD-CASE
   s" BT /F1 20 Tf 20 20 Td (A') Tj 30 0 Td (.) Tj ET"
   s" << /Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 39 /LastChar 65 /Widths [500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500 500] >>"
   S\" A\xe2\x80\x99." 10.0 a STANDARD-CASE ;
: HALF$ ( -- str ) s" /ExtGState << /S << /ca 0.5 /CA 0.5 >> /T << /CA 0.5 >> >>" ;
: EXTRA ( str str str str str str ^ARENA:arena -- ^RASTER:surface )
   {: body:str cat:str page:str colors:str form:str child:str a:^ :}
   body cat page colors form child a PDF-FIXTURE:PAINT-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER ;
: ANNOTATED ( str str ^ARENA:arena -- ^RASTER:surface )
   {: annots:str annotation:str a:^ :} annots annotation a PDF-FIXTURE:ANNOTATED VEC:BYTES a PDF:INDEX a RENDER ;
: LINK ( str ^ARENA:arena -- ^RASTER:surface )
   {: body:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: dict:^ :}
   s" << /Type /Annot /Subtype /Link /Rect [0 0 200 200] " dict VEC:APPEND body dict VEC:APPEND s"  >>" dict VEC:APPEND
   s" [6 0 R]" dict VEC:BYTES a ANNOTATED ;
: ANNOTATION-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" []" s" null" a ANNOTATED {: empty:^ :}
   empty 1 199 PIX 0 0 0 RGB= TTRUE empty 100 100 PIX 255 255 255 RGB= TTRUE
   s" /Border [0 0 0] /A << /S /URI /URI (https://example.invalid/) >>" a LINK 100 100 PIX 255 255 255 RGB= TTRUE
   s" /BS << /W 0 >> /Border [0 0 1]" a LINK 100 100 PIX 255 255 255 RGB= TTRUE
   s" /C []" a LINK 100 100 PIX 255 255 255 RGB= TTRUE
   s" [6 0 R]" s" << /Type /Annot /Subtype /Square /Rect [130 30 30 130] /F 64 /Border [0 0 0] /Contents (Note only) >>" a ANNOTATED
   RASTER:PIXELS 2drop drop empty RASTER:PIXELS 2drop drop T$=
   [: s" [6 0 R]" s" << /Subtype /Square /Rect [30 30 130 130] /F 64 /Border [0 0 1] >>" a ANNOTATED drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" [6 0 R]" s" << /Subtype /Square /Rect [30 30 130 130] /F 64 /Border [0 0 0] /IC [1 0 0] >>" a ANNOTATED drop ;] PDF:E-STREAM-FORM TTHROWSQ
   s" [6 0 R]" s" << /Subtype /Square /Rect [30 30 130 130] /F 2 /Border [0 0 1] /IC [1 0 0] >>" a ANNOTATED
   RASTER:PIXELS 2drop drop empty RASTER:PIXELS 2drop drop T$=
   s" << /Type /Annot /Subtype /Ink /Rect [30 30 80 80] /InkList [[30 30 80 80]] /F 4 /AP << /N 7 0 R >> /Popup 8 0 R >>" {: ink:str :}
   s" [6 0 R 8 0 R]" ink s" << /Type /Annot /Subtype /Popup /Rect [90 90 190 190] /F 28 /Parent 6 0 R /Open false >>" a PDF-FIXTURE:ANNOTATED-PAIR VEC:BYTES a PDF:INDEX a RENDER {: popup:^ :}
   popup 50 150 PIX 255 0 0 RGB= TTRUE popup 120 80 PIX 255 255 255 RGB= TTRUE
   s" << /Type /Annot /Subtype /Text /Rect [30 30 80 80] /F 28 /C [1 0 0] /AP << /N 7 0 R >> /Popup 8 0 R >>" {: note:str :}
   s" [6 0 R 8 0 R]" note s" << /Type /Annot /Subtype /Popup /Rect [90 90 190 190] /F 28 /Parent 6 0 R /Open false >>" a PDF-FIXTURE:ANNOTATED-PAIR VEC:BYTES a PDF:INDEX a RENDER {: note-page:^ :}
   note-page 50 150 PIX 255 0 0 RGB= TTRUE note-page 120 80 PIX 255 255 255 RGB= TTRUE
   s" << /Type /Annot /Subtype /Popup /Rect [90 90 190 190] /F 28 /Parent 6 0 R /Open true >>" {: opened:str :}
   s" [6 0 R]" note opened a PDF-FIXTURE:ANNOTATED-PAIR VEC:BYTES a PDF:INDEX a RENDER {: unlisted:^ :}
   unlisted 50 150 PIX 255 0 0 RGB= TTRUE unlisted 120 80 PIX 255 255 255 RGB= TTRUE
   s" [6 0 R 8 0 R]" note opened a PDF-FIXTURE:ANNOTATED-PAIR VEC:BYTES a PDF:INDEX a RENDER {: listed:^ :}
   listed 50 150 PIX 255 0 0 RGB= TTRUE listed 120 80 PIX 255 255 255 RGB= TTRUE
   [: s" [6 0 R]" note s" << /Type /Annot /Subtype /Popup /Rect [90 90 190 190] /F 28 /Parent 8 0 R /Open true >>" a PDF-FIXTURE:ANNOTATED-PAIR VEC:BYTES a PDF:INDEX a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" [6 0 R]" note s" << /Type /Annot /Subtype /Popup /Rect [90 90 190 190] /F 28 /Parent 6 0 R /Open true /AP << /N 7 0 R >> >>" a PDF-FIXTURE:ANNOTATED-PAIR VEC:BYTES a PDF:INDEX a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" [6 0 R]" note s" << /Type /Annot /Subtype /Popup /Rect [90 90 190 190] /F 284 /Parent 6 0 R /Open true >>" a PDF-FIXTURE:ANNOTATED-PAIR VEC:BYTES a PDF:INDEX a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " s" " s" /Rotate 90 /Annots [<< /Type /Annot /Subtype /Text /Rect [30 30 80 80] /F 28 /AP << /N 8 0 R >> >>]" s" " s" " s" 1 0 0 rg 0 0 200 200 re f" a EXTRA drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " s" " s" /UserUnit 2 /Annots [<< /Type /Annot /Subtype /Text /Rect [30 30 80 80] /F 28 /AP << /N 8 0 R >> >>]" s" " s" " s" 1 0 0 rg 0 0 200 200 re f" a EXTRA drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" [6 0 R]" s" << /Type /Annot /Subtype /Text /Rect [30 30 80 80] /F 28 /AP << /N 7 0 R >> /Open true >>" a ANNOTATED drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" [6 0 R 8 0 R]" ink s" << /Type /Annot /Subtype /Popup /Rect [90 90 190 190] /F 28 /Parent 6 0 R /Open true >>" a PDF-FIXTURE:ANNOTATED-PAIR VEC:BYTES a PDF:INDEX a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" [6 0 R 8 0 R]" s" << /Type /Annot /Subtype /Ink /Rect [30 30 80 80] /InkList [[30 30 80 80]] /F 4 /AP << /N 7 0 R >> /Popup 8 0 R /Open true >>" s" << /Type /Annot /Subtype /Popup /Rect [90 90 190 190] /F 28 /Parent 6 0 R >>" a PDF-FIXTURE:ANNOTATED-PAIR VEC:BYTES a PDF:INDEX a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   s" [6 0 R]" s" << /Type /Annot /Subtype /Widget /Rect [0 0 200 200] /F 2 /AP << /N 7 0 R >> >>" a ANNOTATED
   100 100 PIX 255 255 255 RGB= TTRUE
   s" [6 0 R]" s" << /Type /Annot /Subtype /Text /Rect [0 0 200 200] /F 32 /AP << /N 7 0 R >> >>" a ANNOTATED
   100 100 PIX 255 255 255 RGB= TTRUE
   s" [6 0 R]" s" << /Type /Annot /Subtype /Widget /Rect [0 0 200 200] /F 290 /AP << /N 7 0 R >> >>" a ANNOTATED
   100 100 PIX 255 255 255 RGB= TTRUE
   [: s" [6 0 R]" s" << /Type /Annot /Subtype /Text /Rect [0 0 200 200] /F 288 /AP << /N 7 0 R >> >>" a ANNOTATED drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" /Border [0 0 1]" a LINK drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" /BS << /W 1 >> /Border [0 0 0]" a LINK drop ;] PDF:E-STREAM-FORM TTHROWSQ
   s" /Border [0 0 0] /AP << /N 7 0 R >>" a LINK 100 100 PIX 255 0 0 RGB= TTRUE
   s" [6 0 R]" s" << /Type /Annot /Subtype /FreeText /Rect [20 20 180 180] /AP << /N 7 0 R >> >>" a ANNOTATED
   100 100 PIX 255 0 0 RGB= TTRUE
   [: s" [6 0 R]" s" << /Type /Annot /Subtype /Text /Rect [0 0 200 200] /F 1 >>" a ANNOTATED drop ;] PDF:E-STREAM-FORM TTHROWSQ
   s" [6 0 R]" s" << /Type /Annot /Subtype /Widget /FT /Sig /T (s) /F 4 /Rect [0 0 0 0] /V << /Type /Sig >> >>" a ANNOTATED
   dup 1 199 PIX 0 0 0 RGB= TTRUE 100 100 PIX 255 255 255 RGB= TTRUE
   s" [6 0 R]" s" << /Type /Annot /Subtype /Widget /FT /Btn /V /Off /AS /Off /Rect [0 0 200 200] /AP << /N << /Yes 7 0 R >> >> /MK << >> >>" a ANNOTATED
   100 100 PIX 255 255 255 RGB= TTRUE
   s" [6 0 R]" s" << /Type /Annot /Subtype /Widget /FT /Btn /V /Yes /AS /Yes /Rect [0 0 200 200] /AP << /N << /Yes 7 0 R >> >> >>" a ANNOTATED
   100 100 PIX 255 0 0 RGB= TTRUE
   [: s" [6 0 R]" s" << /Type /Annot /Subtype /Widget /FT /Btn /V /Yes /AS /Off /Rect [0 0 200 200] /AP << /N << /Yes 7 0 R >> >> >>" a ANNOTATED drop ;] PDF:E-STREAM-FORM TTHROWSQ
   s" [6 0 R]" s" << /Type /Annot /Subtype /Widget /FT /Ch /Ff 131072 /Opt [(a) (b)] /Rect [40 40 180 60] >>" a ANNOTATED
   100 150 PIX 255 255 255 RGB= TTRUE
   [: s" [6 0 R]" s" << /Type /Annot /Subtype /Widget /Rect [0 0 200 200] >>" a ANNOTATED drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" [6 0 R]" s" << /Type /Annot /Subtype /Link /Border [0 0 0] >>" a ANNOTATED drop ;] PDF:E-SYNTAX TTHROWSQ ;
: DASH-FORM ( ^ARENA:arena -- )
   {: a:^ :}
   s" [10 5] 0 d 2 w /Fm Do 10 150 m 90 150 l S" s" " s" " s" " s" "
   s" 10 50 m 90 50 l S [2 3] 0 d 10 70 m 90 70 l S" a EXTRA {: s:^ :}
   s 15 150 PIX 0 0 0 RGB= TTRUE s 22 150 PIX 255 255 255 RGB= TTRUE
   s 11 130 PIX 0 0 0 RGB= TTRUE s 13 130 PIX 255 255 255 RGB= TTRUE
   s 15 50 PIX 0 0 0 RGB= TTRUE s 22 50 PIX 255 255 255 RGB= TTRUE ;
: STRICT-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   [: s" 0 0 20 20 re f" s" /OCProperties << /OCGs [10 0 R] /D << /OFF [10 0 R] >> >>" s" " s" " s" " s" " a EXTRA drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" 0 0 20 20 re f" s" " s" /OC 10 0 R" s" " s" " s" " a EXTRA drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" /Fm Do" s" " s" " s" " s" /OC 10 0 R" s" 0 0 20 20 re f" a EXTRA drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" /Im Do" s" " s" " s" " s" " s" " a EXTRA drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" /OC /P BDC 0 0 20 20 re f EMC" a DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" /#4F#43 BMC 0 0 20 20 re f EMC" a DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   s" /Span << /MCID 0 /Lang (en) >> BDC /P BMC 0 0 20 20 re f EMC EMC" a DOC a RENDER 1 199 PIX 0 0 0 RGB= TTRUE
   [: s" 0 0 20 20 re f" s" " s" " s" /ColorSpace << /DefaultGray [/CalGray << /WhitePoint [1 1 1] >>] >>" s" " s" " a EXTRA drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" /Fm Do" s" " s" " s" " s" /Resources << /ColorSpace << /DefaultRGB [/CalRGB << /WhitePoint [1 1 1] >>] >> >>" s" 0 0 20 20 re f" a EXTRA drop ;] PDF:E-STREAM-FORM TTHROWSQ
   s" 0 0 20 20 re f" s" " s" " s" /ColorSpace << /DefaultGray /DeviceGray /DefaultRGB /DeviceRGB >>" s" " s" " a EXTRA 1 199 PIX 0 0 0 RGB= TTRUE
   [: s" 0 1 1 0 k 0 0 20 20 re f" s" " s" " s" /ColorSpace << /DefaultCMYK [/ICCBased 10 0 R] >>" s" " s" " a EXTRA drop ;] PDF:E-STREAM-FORM TTHROWSQ
   s" 0 1 1 0 k 0 0 20 20 re f" s" " s" " s" /ColorSpace << /DefaultCMYK /DeviceCMYK >>" s" " s" " a EXTRA 1 199 PIX 255 0 0 RGB= TTRUE ;
\ A drawing's outcome: 0 when its pixels are those wanted, 1 when they are not,
\ or the error that refused it.
: DRAWN-AS ( str str str str str ^ARENA:arena -- n )
   {: wanted:str body:str page:str form:str child:str a:^ :}
   [: body s" " page HALF$ form child a EXTRA RASTER:PIXELS 2drop drop
      wanted STR:= if 0 else 1 then ;] catch {: code:n :} code 0<> if drop code then ;
\ The page whose group dictionary holds the text shows what it shows without.
: PAGE-GROUP ( str str n ^ARENA:arena -- )
   {: group:str body:str want:n a:^ :}
   body s" " s" " HALF$ s" " s" " a EXTRA RASTER:PIXELS 2drop drop {: plain:str :}
   SB-RESET s" /Group << /S /Transparency " SB-APPEND group SB-APPEND s"  >>" SB-APPEND SB$ a ARENA:COPY {: page:str :}
   plain body page s" " s" " a DRAWN-AS page T-LABEL want T= T-LABEL-CLEAR ;
: GREY-PAGE ( str str str ^ARENA:arena -- )
   {: wanted:str body:str group:str a:^ :}
   wanted s" " s" " HALF$ s" " s" " a EXTRA RASTER:PIXELS 2drop drop {: plain:str :}
   SB-RESET s" /Group << /S /Transparency " SB-APPEND group SB-APPEND s"  >>" SB-APPEND SB$ a ARENA:COPY {: page:str :}
   plain body page s" " s" " a DRAWN-AS page T-LABEL 0 T= T-LABEL-CLEAR ;
: NOTED-PAGE ( str str str ^ARENA:arena -- )
   {: wanted:str child:str group:str a:^ :}
   wanted s" " s" " HALF$ s" " s" " a EXTRA RASTER:PIXELS 2drop drop {: plain:str :}
   SB-RESET s" /Group << /S /Transparency " SB-APPEND group SB-APPEND s"  >>" SB-APPEND SB$ a ARENA:COPY {: page:str :}
   plain s" " page s" " child a DRAWN-AS child T-LABEL 0 T= T-LABEL-CLEAR ;
: PAGE-GROUPS ( ^ARENA:arena -- )
   {: a:^ :}
   s" 1 0 0 rg 20 20 80 80 re f /S gs 0 0 1 rg 60 60 80 80 re f" {: half:str :}
   s" /CS /DeviceRGB" half 0 a PAGE-GROUP
   s" /I false /K false" half 0 a PAGE-GROUP
   s" /I true /CS [/ICCBased << /N 3 >>]" half 0 a PAGE-GROUP
   s" /K true" half PDF:E-STREAM-FORM a PAGE-GROUP
   s" /K true" s" 1 0 0 rg 20 20 80 80 re f /T gs 0 0 1 rg 60 60 80 80 re f" 0 a PAGE-GROUP
   s" /CS [/CalRGB << /WhitePoint [1 1 1] >>]" half 0 a PAGE-GROUP
   \ A grey group greys the colours it holds: this red and this green to one.
   s" /CS /DeviceGray" s" .5 g 20 20 80 80 re f .5 .5 .5 rg 60 60 80 80 re f" 0 a PAGE-GROUP
   s" 1 0 0 rg 20 20 80 80 re f 0 .508475 0 RG 6 w 30 60 m 90 60 l S 0 1 1 0 k 60 90 50 50 re f" {: red:str :}
   s" .3 g 20 20 80 80 re f 60 90 50 50 re f" {: grey:str :}
   grey red s" /CS /DeviceGray" a GREY-PAGE
   grey red s" /I true /CS [/CalGray << /WhitePoint [1 1 1] >>]" a GREY-PAGE
   grey red s" /CS [/ICCBased << /N 1 >>]" a GREY-PAGE
   \ Blending in CMYK gives half an overfull black another shade, no more.
   s" /CS /DeviceCMYK" half 0 a PAGE-GROUP
   s" /CS [/ICCBased << /N 4 >>]" s" 1 1 1 1 k /S gs 20 20 80 80 re f" 0 a PAGE-GROUP
   \ An annotation's appearance is drawn in the page's space too.
   s" /CS /DeviceGray >> /Annots [<< /Type /Annot /Subtype /Square /Rect [0 0 200 200] /AP << /N 8 0 R >> >>] /X <<" {: noted:str :}
   s" .3 g 20 20 80 80 re f" s" 1 0 0 rg 20 20 80 80 re f" noted a NOTED-PAGE ;
\ Form /Fm drawn with the group shows the picture of the first page, which has none.
: FORM-GROUP ( str str str str n ^ARENA:arena -- )
   {: wanted:str body:str group:str child:str want:n a:^ :}
   wanted s" " s" " HALF$ s" " s" " a EXTRA RASTER:PIXELS 2drop drop {: plain:str :}
   SB-RESET s" /Group << /S /Transparency " SB-APPEND group SB-APPEND s"  >> /Resources << " SB-APPEND
   HALF$ SB-APPEND s"  >>" SB-APPEND SB$ a ARENA:COPY {: form:str :}
   plain body s" " form child a DRAWN-AS body T-LABEL want T= T-LABEL-CLEAR ;
: FORM-GROUPS ( ^ARENA:arena -- )
   {: a:^ :}
   s" 0 1 0 rg 10 10 80 80 re f 1 0 0 rg 20 20 80 80 re f /S gs 0 0 1 rg 60 60 80 80 re f" {: shown:str :}
   s" 1 0 0 rg 20 20 80 80 re f /S gs 0 0 1 rg 60 60 80 80 re f" {: child:str :}
   shown s" 0 1 0 rg 10 10 80 80 re f /Fm Do" s" " child 0 a FORM-GROUP
   shown s" q 0 1 0 rg 10 10 80 80 re f /Fm Do Q" s" /I true /CS /DeviceRGB" child 0 a FORM-GROUP
   \ The content starts opaque whatever the stroke's alpha outside, which comes back.
   s" 6 w 20 20 m 90 20 l S /S gs 20 90 m 90 90 l S"
   s" /T gs 6 w /Fm Do 20 90 m 90 90 l S" s" " s" 20 20 m 90 20 l S" 0 a FORM-GROUP
   \ In a knockout group only what is partly transparent would differ.
   s" " s" /Fm Do" s" /K true" child PDF:E-STREAM-FORM a FORM-GROUP
   s" " s" /Fm Do" s" /K true" s" 0 0 50 50 re f /T gs 0 0 50 50 re B" PDF:E-STREAM-FORM a FORM-GROUP
   s" 0 1 0 rg 10 10 80 80 re f 1 0 0 rg 20 20 80 80 re f 0 0 1 rg 30 30 90 30 re f /S gs 60 60 80 80 re f"
   s" 0 1 0 rg 10 10 80 80 re f /Fm Do 0 0 1 rg /S gs 60 60 80 80 re f" s" /K true" s" 1 0 0 rg 20 20 80 80 re f 0 0 1 rg /T gs 30 30 90 30 re f" 0 a FORM-GROUP
   s" 0 1 0 rg 10 10 80 80 re f .3 g 20 20 80 80 re f /S gs .11 g 60 60 80 80 re f"
   s" 0 1 0 rg 10 10 80 80 re f  /Fm Do" s" /I true /CS /DeviceGray" child 0 a FORM-GROUP
   \ A group that is not isolated has the page's space, whatever its own.
   shown s" 0 1 0 rg 10 10 80 80 re f  /Fm Do" s" /CS /DeviceGray" child 0 a FORM-GROUP ;
\ Groups drawn in part: painted whole, then drawn once with the alpha outside.
: GROUPED ( str str str ^ARENA:arena -- ^PDF:index )
   {: body:str outer:str inner:str a:^ :}
   body outer inner s" /I true" s" /H << /ca 0.5 /CA 0.5 >> /Z << /ca 0 >>" a PDF-FIXTURE:GROUPED-DOCUMENT VEC:BYTES a PDF:INDEX ;
: SHOWS ( ^RASTER:surface n n n n n str -- )
   {: s:^ x:n y:n red:n green:n blue:n label:str :} label T-LABEL s x y PIX red green blue RGB-NEAR TTRUE T-LABEL-CLEAR ;
: GROUP-PARTS ( ^ARENA:arena -- )
   {: a:^ :}
   s" a group drawn in part" T-LABEL [: s" /H gs /A Do" s" 0 0 9 9 re f" s" " a GROUPED a RENDER drop ;] catch {: code:n :}
   code 0 T= T-LABEL-CLEAR code 0<> if exit then
   s" 0 1 0 rg 0 0 100 100 re f q /H gs /A Do 0 g 150 150 40 40 re f Q 0 g 150 0 40 40 re f"
   s" 1 0 0 rg 0 0 150 50 re f 0 0 1 rg 50 0 50 150 re f" s" " a GROUPED a RENDER {: once:^ :}
   once 25 175 127 127 0 s" a group's red over green" SHOWS
   once 75 175 0 127 127 s" a group's blue hides its red" SHOWS
   once 75 75 127 127 255 s" a group's blue over paper" SHOWS
   once 25 25 255 255 255 s" a group's empty place" SHOWS
   once 170 30 127 127 127 s" the alpha after a group" SHOWS
   once 170 180 0 0 0 s" the alpha before its scope" SHOWS
   s" /H gs /A Do" s" 1 0 0 rg 0 0 100 100 re f /H gs /B Do 0 g 150 150 40 40 re f" s" 0 0 1 rg 50 50 100 100 re f" a GROUPED a RENDER {: inner:^ :}
   inner 75 125 191 127 191 s" a group in a group over its red" SHOWS
   inner 125 75 191 191 255 s" a group in a group over paper" SHOWS
   inner 170 30 191 191 191 s" an alpha in a group" SHOWS
   s" q 0 0 50 200 re W n /H gs BT /A Do ET Q" s" 0 0 1 rg 10 100 180 80 re f" s" " a GROUPED a RENDER {: cut:^ :}
   cut 25 50 127 127 255 s" a group in the page's clip" SHOWS
   cut 75 50 255 255 255 s" a group past the page's clip" SHOWS
   s" /Z gs /A Do" s" 0 g 0 0 200 200 re f" s" " a GROUPED a RENDER 100 100 255 255 255 s" a group of no alpha" SHOWS ;
\ What is known of a picture drawn before is known of the surface it was drawn on,
\ and its samples outlast the group that kept them.
: GROUP-PICTURES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q /H gs /A Do Q q 200 0 0 200 0 0 cm /Im Do Q" s" q 200 0 0 200 0 0 cm /Im Do Q" s" " a GROUPED a RENDER {: after:^ :}
   after 50 100 0 0 0 s" a picture after the same in a group" SHOWS
   after 150 100 128 128 128 s" the grey of a picture after the same in a group" SHOWS
   s" q 200 0 0 200 0 0 cm /Im Do Q q /H gs /A Do Q" s" q 200 0 0 200 0 0 cm /Im Do Q 1 g 0 0 200 100 re f" s" " a GROUPED a RENDER {: before:^ :}
   before 50 50 0 0 0 s" a picture in a group after the same" SHOWS
   before 50 150 127 127 127 s" a group's white over its picture" SHOWS
   s" q /H gs /A Do Q 1 g 0 0 200 200 re f q 100 0 0 100 0 0 cm /Im Do Q"
   s" q 200 0 0 200 0 0 cm /Im Do Q 0 0 1 1 re f q 200 0 0 200 0 0 cm /Im Do Q" s" " a GROUPED a RENDER {: kept:^ :}
   kept 25 150 0 0 0 s" a picture kept in a group and drawn after it" SHOWS
   kept 75 150 128 128 128 s" the grey of a picture kept in a group" SHOWS
   s" q 0 0 190 200 re W n /H gs /A Do Q" s" q 0 0 100 200 re W n 200 0 0 200 0 0 cm /Im Do Q q 200 0 0 200 0 0 cm /Im Do Q" s" " a GROUPED a RENDER {: cut:^ :}
   cut 50 100 127 127 127 s" a picture drawn in part, then whole, in a group" SHOWS
   cut 150 100 191 191 191 s" the part of a group's picture drawn last" SHOWS
   cut 195 100 255 255 255 s" a group's picture past the page's clip" SHOWS ;
\ Painted through tiles or by Cairo alone a channel may differ by one.
: SAME-PICTURE? ( str str -- bool )
   {: a:str b:str :} a STR:LEN b STR:LEN <> if false exit then
   a STR:LEN 0 ?do a STR:DATA i + c@ b STR:DATA i + c@ - abs 1 > if false unloop exit then loop true ;
\ The glyphs seen on a page, as digits in the order shown.
: SEEN-IN ( ^PDF:index ^PDF:page ^PDF-FONT:fonts ^PDF-RENDER:page str n ^ARENA:arena -- )
   {: ix:^ p:^ fonts:^ render:^ wanted:str side:n a:^ :}
   ix p fonts render PDF-RENDER:RENDER RASTER:PIXELS 2drop drop {: drawn:str :}
   wanted STR:LEN 0 ?do render i 1+ PDF-RENDER:VISIBLE? if 49 else 48 then wanted STR:DATA i + c@ T= loop
   ix p fonts side a PDF-RENDER:PAGE RASTER:PIXELS 2drop drop drawn SAME-PICTURE? TTRUE ;
: SEEN-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena n str -- )
   {: ix:^ p:^ a:^ side:n wanted:str :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts ix p fonts side a PDF-RENDER:OPEN-VISIBLE wanted side a SEEN-IN ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: SEEN-AT ( ^PDF:index str str n ^ARENA:arena -- )
   {: ix:^ wanted:str label:str side:n a:^ :} label T-LABEL [: ix [: ix swap a side wanted SEEN-PAGE ;] PDF:PAGES-EACH 1 T= ;] catch 0 T= T-LABEL-CLEAR ;
: SEEN ( ^PDF:index str str ^ARENA:arena -- ) {: a:^ :} 200 a SEEN-AT ;
: GROUP-SEEN ( ^ARENA:arena -- )
   {: a:^ :}
   \ A is under the group and shows through it, B is on it and C under its white.
   s" BT /F1 40 Tf 20 100 Td (A) Tj ET q /H gs /A Do Q"
   s" BT /F1 40 Tf 110 100 Td (C) Tj ET 1 g 0 80 200 80 re f 0 g BT /F1 40 Tf 60 100 Td (B) Tj ET" s" " a GROUPED
   s" 101" s" glyphs under, in and on a group" a SEEN
   s" /Z gs BT /F1 40 Tf 20 100 Td (A) Tj ET /A Do" s" BT /F1 40 Tf 60 100 Td (B) Tj ET" s" " a GROUPED
   s" 00" s" glyphs in a group of no alpha" a SEEN
   s" q /H gs /A Do Q 1 g 50 80 50 80 re f" s" BT /F1 40 Tf 20 100 Td (A) Tj ET /H gs /B Do"
   s" 0 0 1 rg BT /F1 40 Tf 60 100 Td (B) Tj 60 0 Td (C) Tj ET" a GROUPED
   s" 101" s" glyphs of a group in a group" a SEEN
   s" 0 g 0 80 100 80 re f q 0 0 100 200 re W n /H gs /A Do Q" s" BT /F1 40 Tf 20 100 Td (A) Tj 100 0 Td (B) Tj ET" s" " a GROUPED
   s" 00" s" black glyphs on black, and past the clip" a SEEN
   s" /H gs /A Do" s" /H gs BT /F1 40 Tf -20 Tc 20 100 Td (AB) Tj ET 1 g 0 80 30 90 re f" s" " a GROUPED
   s" 11" s" a text object of its own in a group" a SEEN
   \ Over more rows of tiles than are painted at once.
   s" /H gs /A Do" s" BT /F1 40 Tf 20 150 Td (A) Tj 0 -130 Td (B) Tj 100 0 Td (C) Tj ET 1 g 0 0 90 145 re f" s" " a GROUPED
   s" 101" s" glyphs under a tall white in a group" 600 a SEEN-AT ;
\ Soft masks: /M masks with group B, of luminosity or alpha as the keys say.
: MASKED ( str str str str ^ARENA:arena -- ^PDF:index )
   {: body:str outer:str mask:str keys:str a:^ :}
   SB-RESET s" /M << /SMask << " SB-APPEND keys SB-APPEND
   s"  /G 6 0 R >> >> /O << /SMask /None >> /H << /ca 0.5 /CA 0.5 >> /Z << /ca 0 >> /T << /TK false >> /P << /AIS true >>" SB-APPEND SB$ a ARENA:COPY {: states:str :}
   body outer mask s" /CS /DeviceGray" states a PDF-FIXTURE:GROUPED-DOCUMENT VEC:BYTES a PDF:INDEX ;
\ What the mask of a white left half, half grey to 150 and nothing beyond shows.
: HALVED ( str str ^ARENA:arena -- ^PDF:index )
   {: body:str outer:str a:^ :} body outer s" 1 g 0 0 100 200 re f .5 g 100 0 50 200 re f" s" /S /Luminosity" a MASKED ;
: MASK-PARTS ( ^ARENA:arena -- )
   {: a:^ :}
   s" an object under a mask" T-LABEL [: s" /M gs 0 0 9 9 re f" s" " a HALVED a RENDER drop ;] catch {: code:n :}
   code 0 T= T-LABEL-CLEAR code 0<> if exit then
   s" 0 1 0 rg 0 0 200 100 re f q /M gs 0 0 1 rg 0 50 200 100 re f 1 0 0 RG 10 w 0 20 m 200 20 l S Q 0 g 160 160 40 40 re f" s" " a HALVED a RENDER {: each:^ :}
   each 50 125 0 0 255 s" a fill where its mask is white" SHOWS
   each 125 125 0 127 128 s" a fill where its mask is grey" SHOWS
   each 175 125 0 255 0 s" a fill where its mask is black" SHOWS
   each 50 180 255 0 0 s" a stroke where its mask is white" SHOWS
   each 125 180 128 127 0 s" a stroke where its mask is grey" SHOWS
   each 180 20 0 0 0 s" the page after its mask" SHOWS
   \ Two objects are masked one by one, a group and its alpha at once.
   s" /M gs 1 0 0 rg 0 0 200 200 re f 0 0 1 rg 0 0 200 200 re f" s" " a HALVED a RENDER 125 100 127 63 191 s" an object over another under a mask" SHOWS
   s" /M gs /A Do" s" 1 0 0 rg 0 0 200 200 re f 0 0 1 rg 0 0 200 200 re f" a HALVED a RENDER 125 100 127 127 255 s" a group under a mask" SHOWS
   s" /M gs /H gs /A Do" s" 0 0 1 rg 0 0 200 200 re f" a HALVED a RENDER {: both:^ :}
   both 50 100 127 127 255 s" a group of half alpha where its mask is white" SHOWS
   both 125 100 191 191 255 s" a group of half alpha where its mask is grey" SHOWS
   s" q .5 0 0 .5 0 0 cm /M gs Q 0 0 200 200 re f q .5 0 0 .5 0 0 cm /M gs 2 0 0 2 0 0 cm 0 0 200 200 re f Q" s" " a HALVED a RENDER {: small:^ :}
   small 60 150 0 0 0 s" a mask not in force after Q" SHOWS
   s" q .5 0 0 .5 0 0 cm /M gs 2 0 0 2 0 0 cm 0 0 200 200 re f Q" s" " a HALVED a RENDER {: placed:^ :}
   placed 25 150 0 0 0 s" a mask in the matrix of its gs" SHOWS
   placed 60 150 127 127 127 s" a mask in the matrix of its gs, grey" SHOWS
   placed 90 150 255 255 255 s" a mask in the matrix of its gs, black" SHOWS
   s" /M gs 0 0 200 100 re f q /O gs 0 100 200 50 re f /M gs Q 0 150 200 50 re f" s" " a HALVED a RENDER {: turns:^ :}
   turns 175 150 255 255 255 s" a mask in force" SHOWS
   turns 175 75 0 0 0 s" a mask turned off" SHOWS
   turns 175 25 255 255 255 s" a mask back after Q" SHOWS
   s" q /M gs 20 20 160 160 re W f 0 0 1 rg 0 0 200 200 re f Q 0 0 9 9 re f" s" " a HALVED a RENDER {: cut:^ :}
   cut 10 100 255 255 255 s" a clip set by a masked fill" SHOWS
   cut 50 100 0 0 255 s" in a clip set by a masked fill" SHOWS
   cut 4 196 0 0 0 s" after a clip set by a masked fill" SHOWS
   s" /M gs 0 0 200 200 re f" s" " s" 0 g 50 50 100 100 re f" s" /S /Luminosity /BC [1]" a MASKED a RENDER {: lit:^ :}
   lit 20 100 0 0 0 s" a mask's backdrop" SHOWS
   lit 100 100 255 255 255 s" a mask's black on its backdrop" SHOWS
   s" /M gs 0 0 200 200 re f" s" " s" 0 g 0 0 100 200 re f /H gs 1 g 100 0 50 200 re f" s" /S /Alpha /BC [1] /TR /Identity" a MASKED a RENDER {: clear:^ :}
   clear 50 100 0 0 0 s" an alpha mask, opaque" SHOWS
   clear 125 100 127 127 127 s" an alpha mask, half" SHOWS
   clear 175 100 255 255 255 s" an alpha mask, clear" SHOWS
   s" /P gs /H gs /M gs 0 0 200 200 re f" s" " a HALVED a RENDER 50 100 127 127 127 s" one object whose alpha is shape" SHOWS ;
\ What is kept of a picture or left out of a dashed path meets a mask as all else does.
: MASK-REPEATS ( ^ARENA:arena -- )
   {: a:^ :} s" q 200 0 0 200 0 0 cm /Im Do Q" {: full:str :}
   s" q 200 0 0 200 0 0 cm /Im Do Q /M gs 1 0 0 rg 0 0 200 200 re f" s" " full s" /S /Luminosity" a MASKED a RENDER {: under:^ :}
   under 50 100 0 0 0 s" a mask of the picture shown before, black" SHOWS
   under 150 100 192 64 64 s" a mask of the picture shown before, grey" SHOWS
   s" /M gs /O gs q 200 0 0 200 0 0 cm /Im Do Q" s" " full s" /S /Luminosity" a MASKED a RENDER {: after:^ :}
   after 50 100 0 0 0 s" a picture after a mask of it" SHOWS
   after 150 100 128 128 128 s" the grey of a picture after a mask of it" SHOWS
   s" /M gs q 200 0 0 50 0 0 cm /Im Do Q q 200 0 0 50 0 60 cm /Im Do Q q 200 0 0 50 0 120 cm /Im Do Q" s" " a HALVED a RENDER {: kept:^ :}
   4 1 ?do
      kept 50 i 60 * 5 - PIX 0 0 0 RGB-NEAR kept 125 i 60 * 5 - PIX 191 191 191 RGB-NEAR and kept 175 i 60 * 5 - PIX 255 255 255 RGB-NEAR and
      s" a picture drawn again under a mask" T-LABEL TTRUE T-LABEL-CLEAR
   loop
   s" /M gs [10 6] 0 d 2 w 80 40 m 120 40 l 120 80 l 80 80 l 80 40 l 120 40 l 120 80 l 80 80 l 80 40 l 120 40 l 120 80 l 80 80 l 80 40 l S" s" " a HALVED a RENDER {: laps:^ :}
   laps 85 159 0 0 0 s" a dash gone over again where its mask is white" SHOWS
   laps 93 159 255 255 255 s" a gap of it" SHOWS
   laps 103 159 127 127 127 s" a dash gone over again where its mask is grey" SHOWS
   laps 109 159 255 255 255 s" a gap of it under grey" SHOWS ;
: MASK-CASE ( str str n str ^ARENA:arena -- )
   {: body:str keys:str want:n label:str a:^ :}
   [: body s" 0 0 50 50 re f" s" 1 g 0 0 100 200 re f" keys a MASKED a RENDER drop ;] catch label T-LABEL want T= T-LABEL-CLEAR ;
: MASK-CASES ( ^ARENA:arena -- )
   {: a:^ :} s" /S /Luminosity" {: lit:str :}
   s" /M gs /A Do" s" /S /Luminosity /TR << /FunctionType 2 /Domain [0 1] /N 1 /C0 [1] /C1 [0] >>" PDF:E-STREAM-FORM s" a mask turned by a function" a MASK-CASE
   s" /M gs /A Do" s" /S /Shape" PDF:E-SYNTAX s" a mask of no kind" a MASK-CASE
   s" /M gs /A Do" s" /S /Luminosity /BC [1 1 1]" PDF:E-SYNTAX s" a backdrop of another space" a MASK-CASE
   s" /M gs /P gs 0 0 9 9 re B" lit PDF:E-STREAM-FORM s" a fill and its stroke whose mask is shape" a MASK-CASE
   s" /P gs /H gs 0 0 9 9 re B" lit PDF:E-STREAM-FORM s" a fill and its stroke whose alpha is shape" a MASK-CASE
   s" /P gs 0 0 9 9 re B" lit 0 s" an opaque fill and its stroke" a MASK-CASE
   s" /M gs /T gs BT /F1 9 Tf (A) Tj ET" lit PDF:E-STREAM-FORM s" glyphs each masked alone" a MASK-CASE
   s" BT /F1 9 Tf (A) Tj /M gs (B) Tj ET" lit PDF:E-STREAM-FORM s" a text object masked from its middle" a MASK-CASE
   s" /M gs BT /F1 9 Tf (A) Tj /O gs (B) Tj ET" lit PDF:E-STREAM-FORM s" a text object masked to its middle" a MASK-CASE
   s" /M gs BT /F1 9 Tf q (A) Tj Q ET" lit PDF:E-STREAM-FORM s" a mask's scope past its Q" a MASK-CASE
   s" /M gs BT /F1 9 Tf (A) Tj q ET Q" lit PDF:E-STREAM-FORM s" a mask's scope within a q" a MASK-CASE
   s" BT /M gs /F1 9 Tf q Q (A) Tj q (B) Tj Q /A Do (C) Tj" lit 0 s" a mask's text left open" a MASK-CASE ;
\ A knockout group's elements that are groups or masked themselves.
: KNOCK-CASE ( str str n str ^ARENA:arena -- )
   {: outer:str inner:str want:n label:str a:^ :}
   [: s" /H gs /A Do" outer inner s" /K true" s" /H << /ca 0.5 >> /M << /SMask << /S /Alpha /G 6 0 R >> >>" a
      PDF-FIXTURE:GROUPED-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER drop ;] catch label T-LABEL want T= T-LABEL-CLEAR ;
: KNOCK-CASES ( ^ARENA:arena -- )
   {: a:^ :} s" 0 0 50 50 re f" {: box:str :}
   s" 0 0 99 99 re f /B Do" box 0 s" an opaque group in a knockout group" a KNOCK-CASE
   s" 0 0 99 99 re f /H gs /B Do" box PDF:E-STREAM-FORM s" a group in part in a knockout group" a KNOCK-CASE
   s" 0 0 99 99 re f /B Do" s" /H gs 0 0 50 50 re f" PDF:E-STREAM-FORM s" a group of parts in a knockout group" a KNOCK-CASE
   s" /M gs 0 0 99 99 re f" box PDF:E-STREAM-FORM s" a masked fill in a knockout group" a KNOCK-CASE
   s" /H gs BT /F1 9 Tf 1 Tr (A) Tj ET" box 0 s" a stroked text in a knockout group" a KNOCK-CASE
   s" /H gs BT /F1 9 Tf (A) Tj ET" box PDF:E-STREAM-FORM s" a text in part in a knockout group" a KNOCK-CASE ;
\ A picture on a knockout page, with a mask of shares or of whole points.
: KNOCK-PICTURE ( str str str n ^ARENA:arena -- )
   {: masked:str maskdict:str label:str want:n a:^ :}
   SB-RESET s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 " SB-APPEND masked SB-APPEND SB$ a ARENA:COPY {: dict:str :}
   [: s" 1 0 0 rg 0 0 99 99 re f q 50 0 0 50 0 0 cm /Im Do Q" S\" \x80" dict false S\" \x40" maskdict false
      s" /XObject << /Im 8 0 R >> >> /Group << /S /Transparency /K true >> /X <<" a PDF-FIXTURE:IMAGE-RESOURCE-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER drop ;]
   catch label T-LABEL want T= T-LABEL-CLEAR ;
: KNOCK-PICTURES ( ^ARENA:arena -- )
   {: a:^ :}
   s" /SMask 9 0 R" s" /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8" s" a picture in part in a knockout group" PDF:E-STREAM-FORM a KNOCK-PICTURE
   s" /Mask 9 0 R" s" /Width 1 /Height 1 /ImageMask true /BitsPerComponent 1" s" a cut picture in a knockout group" 0 a KNOCK-PICTURE ;
\ A is shown, B under black, C in half grey; a mask's own glyphs are not the page's.
: MASK-SEEN ( ^ARENA:arena -- )
   {: a:^ :}
   s" /M gs BT /F1 40 Tf 20 100 Td (A) Tj 135 0 Td (B) Tj -55 0 Td (C) Tj ET" s" " a HALVED
   s" 101" s" glyphs under a mask" a SEEN
   s" /M gs /A Do BT /F1 40 Tf 20 20 Td (A) Tj ET" s" BT /F1 40 Tf 155 100 Td (B) Tj -55 0 Td (C) Tj ET" a HALVED
   s" 011" s" glyphs of a group under a mask" a SEEN
   s" /M gs /A Do" s" BT /F1 40 Tf 20 150 Td (A) Tj 0 -130 Td (B) Tj 100 0 Td (C) Tj ET 1 g 0 0 90 145 re f" a HALVED
   s" 101" s" glyphs under a tall white in a masked group" 600 a SEEN-AT
   s" BT /F1 40 Tf 20 100 Td (A) Tj 135 0 Td (B) Tj ET q /M gs 1 g 0 80 200 80 re f Q" s" " a HALVED
   s" 01" s" glyphs under masked paint" a SEEN
   s" /M gs BT /F1 40 Tf 20 100 Td (A) Tj 100 0 Td (B) Tj ET" s" " s" 1 g BT /F1 200 Tf 0 50 Td (I) Tj ET" s" /S /Luminosity" a MASKED
   s" 10" s" glyphs under a mask of text" a SEEN ;
\ What a page's visitor is told, a letter each; a mask's path clips all away.
: TOLD ( ^PDF-GRAPHICS:path n ^VEC:vector<u8> -- )
   {: path:^ flags:n out:^ :}
   flags case 8 of 40 endof 16 of 41 endof 32 of 91 endof 64 of 93 endof 160 of 60 endof 256 of 125 endof 0 of 46 endof
      128 of path PDF-GRAPHICS:CLIP 1 T= path PDF-GRAPHICS:COUNT 5 T=
         path 0 PDF-GRAPHICS:ELEMENT PDF--GRAPHICS-ELEMENT:X1 @ path 2 PDF-GRAPHICS:ELEMENT PDF--GRAPHICS-ELEMENT:X1 @ f= TTRUE 123 endof
      112 swap endcase >U8 out VEC:PUSH c! ;
: TOLD-PAINT ( ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n ^PDF-RENDER:page ^VEC:vector<u8> -- )
   {: path:^ style:^ ctm:PDF-GRAPHICS:matrix flags:n render:^ out:^ :}
   path flags out TOLD path style ctm flags render PDF-RENDER:PAINT ;
: LENT ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-RENDER:page ^VEC:vector<u8> -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix render:^ out:^ :}
   raw g m render [: 2drop 2drop 2drop 103 >U8 out VEC:PUSH c! ;] PDF-RENDER:SHOW-EACH ;
: TOLD-PAGE ( ^PDF:index ^PDF:page str ^ARENA:arena -- )
   {: ix:^ p:^ wanted:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   ix p fonts 200 a PDF-RENDER:OPEN-VISIBLE {: render:^ :}
   [: ix p [: fonts PDF-FONT:RESOLVE ;] [: render out LENT ;]
      [: render out TOLD-PAINT ;]
      [: render PDF-RENDER:IMAGE ;] [: render PDF-RENDER:OPERATOR ;] PDF-TEXT:PAGE-VISIT-PAINTED ;]
   [: fonts PDF-FONT:CLOSE ;] finally out VEC:BYTES wanted T$= ;
: TOLD-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" /M gs 0 0 9 9 re f BT /F1 9 Tf (A) Tj ET" s" " s" 0 0 9 9 re f BT /F1 9 Tf (B) Tj ET" s" /S /Luminosity" a MASKED
   {: ix:^ :} ix [: ix swap s" (({(.p)})(<p])(<g]))" a TOLD-PAGE ;] PDF:PAGES-EACH 1 T= ;
\ A picture and its mask show the same with and without /Interpolate.
: SMOOTH-CASE ( str str str n ^ARENA:arena -- )
   {: label:str picture:str mask:str want:n a:^ :}
   s" 0 1 0 rg 20 20 90 90 re f q 120 0 0 120 30 30 cm /Im Do Q" {: body:str :}
   S\" \xff\x00\x00\x00\xff\x00\x00\x00\xff\xff\xff\xff" {: raw:str :}
   s" /Width 2 /Height 2 /ColorSpace /DeviceRGB /BitsPerComponent 8 /SMask 9 0 R " {: dict:str :}
   s" /Width 2 /Height 2 /ColorSpace /DeviceGray /BitsPerComponent 8 " {: soft:str :}
   SB-RESET dict SB-APPEND picture SB-APPEND SB$ a ARENA:COPY {: dict2:str :}
   SB-RESET soft SB-APPEND mask SB-APPEND SB$ a ARENA:COPY {: soft2:str :}
   body raw dict false S\" \xff\x80\x40\x00" soft false a PDF-FIXTURE:IMAGE-MASKED-DOCUMENT
   VEC:BYTES a PDF:INDEX a RENDER RASTER:PIXELS 2drop drop {: plain:str :}
   [: body raw dict2 false S\" \xff\x80\x40\x00" soft2 false a PDF-FIXTURE:IMAGE-MASKED-DOCUMENT
      VEC:BYTES a PDF:INDEX a RENDER RASTER:PIXELS 2drop drop plain STR:= if 0 else 1 then ;]
   catch {: code:n :} code 0<> if drop code then label T-LABEL want T= T-LABEL-CLEAR ;
: SMOOTH-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" smooth picture" s" /Interpolate true" s" " 0 a SMOOTH-CASE
   s" smooth mask" s" " s" /Interpolate true" 0 a SMOOTH-CASE
   s" smooth neither" s" /Interpolate /Yes" s" " PDF:E-SYNTAX a SMOOTH-CASE ;
\ (255 51 51) opaque and at 128 parts over blue, blended with the matte first:
\ what shows is what shows of the same picture not blended.
: MATTED? ( ^RASTER:surface -- bool )
   {: s:^ :} s 50 100 PIX 255 51 51 RGB-NEAR s 150 100 PIX 128 26 153 RGB-NEAR and ;
: MATTE-CASE ( str str str str n ^ARENA:arena -- )
   {: raw:str space:str matte:str mask:str want:n a:^ :}
   SB-RESET s" /Width 2 /Height 1 /BitsPerComponent 8 /SMask 9 0 R /ColorSpace " SB-APPEND space SB-APPEND SB$ a ARENA:COPY {: dict:str :}
   SB-RESET s" /ColorSpace /DeviceGray /BitsPerComponent 8 " SB-APPEND mask SB-APPEND s"  /Matte " SB-APPEND matte SB-APPEND SB$ a ARENA:COPY {: soft:str :}
   [: s" 0 0 1 rg 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q" raw dict false S\" \xff\x80" soft false
      a PDF-FIXTURE:IMAGE-MASKED-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER MATTED? if 0 else 1 then ;]
   catch {: code:n :} code 0<> if drop code then SB-RESET space SB-APPEND s"  matte " SB-APPEND matte SB-APPEND SB$ T-LABEL
   want T= T-LABEL-CLEAR ;
: MATTE-CASES ( ^ARENA:arena -- )
   {: a:^ :} s" /Width 2 /Height 1" {: own:str :}
   S\" \xff\x33\x33\x80\x1a\x1a" s" /DeviceRGB" s" [0 0 0]" own 0 a MATTE-CASE
   S\" \xff\x33\x33\xff\x99\x99" s" /DeviceRGB" s" [1 1 1]" own 0 a MATTE-CASE
   S\" \xff\x33\x33\x80\x59\x1a" s" /DeviceRGB" s" [0 .5 0]" own 0 a MATTE-CASE
   S\" \xff\x33\x33\x80\x1a\x1a" s" /DeviceRGB" s" [0 0 0]" s" /Width 1 /Height 2" PDF:E-SYNTAX a MATTE-CASE
   S\" \xff\x33\x33\x80\x1a\x1a" s" /DeviceRGB" s" [0 0]" own PDF:E-SYNTAX a MATTE-CASE
   S\" \x00\xcc\xcc\x00\x00\x80\x80\x00" s" /DeviceCMYK" s" [0 0 0 0]" own PDF:E-STREAM-FORM a MATTE-CASE
   S\" \x00\x01" s" [/Indexed /DeviceRGB 1 <FF3333801A1A>]" s" [0 0 0]" own PDF:E-STREAM-FORM a MATTE-CASE ;
\ The state's keys leave a page in the group's space as it is with none.
: UNSEEN-STATE ( str str str n ^ARENA:arena -- )
   {: keys:str group:str body:str want:n a:^ :}
   body s" " s" " s" /ExtGState << /G << >> >>" s" " s" " a EXTRA RASTER:PIXELS 2drop drop {: plain:str :}
   SB-RESET s" /ExtGState << /G << " SB-APPEND keys SB-APPEND s"  >> >>" SB-APPEND SB$ a ARENA:COPY {: states:str :}
   SB-RESET s" /Group << /S /Transparency /CS " SB-APPEND group SB-APPEND s"  >>" SB-APPEND SB$ a ARENA:COPY {: page:str :}
   [: body s" " page states s" " s" " a EXTRA RASTER:PIXELS 2drop drop plain STR:= if 0 else 1 then ;]
   catch {: code:n :} code 0<> if drop code then keys T-LABEL want T= T-LABEL-CLEAR ;
: UNSEEN-STATES ( ^ARENA:arena -- )
   {: a:^ :}
   s" /G gs 1 0 0 rg 20 20 80 80 re f .2 .3 0 0 k 60 60 80 80 re f 0 0 0 1 K 0 w 10.3 10.3 m 150 10.3 l S" {: drawn:str :}
   s" /SA true" s" /DeviceRGB" drawn 0 a UNSEEN-STATE
   s" /OP true /op true /OPM 1" s" /DeviceRGB" drawn 0 a UNSEEN-STATE
   s" /RI /Saturation /UseBlackPtComp /ON" s" /DeviceRGB" drawn 0 a UNSEEN-STATE
   s" /HT << /HalftoneType 1 /Frequency 60 /Angle 45 /SpotFunction /Round >> /HTO [0 0]" s" /DeviceRGB" drawn 0 a UNSEEN-STATE
   s" /BG << /FunctionType 2 /Domain [0 1] /N 1 >> /UCR << /FunctionType 2 /Domain [0 1] /N 1 >>" s" /DeviceRGB" drawn 0 a UNSEEN-STATE
   s" /BG << /FunctionType 2 /Domain [0 1] /N 1 >>" s" /DeviceCMYK" drawn 0 a UNSEEN-STATE
   \ A CMYK group keeps inks, so what an overprinted zero ink lets through shows.
   s" /OP true /OPM 1" s" /DeviceCMYK" drawn PDF:E-STREAM-FORM a UNSEEN-STATE
   s" /OP true /op false /OPM 1" s" /DeviceCMYK" drawn 0 a UNSEEN-STATE
   s" /OP true /OPM 0" s" /DeviceCMYK" drawn 0 a UNSEEN-STATE
   s" /op true /OPM 1" s" /DeviceCMYK" s" .2 .3 0 0 k 60 60 80 80 re f q /G gs 0 0 0 1 k 20 20 80 80 re f Q .2 .3 0 0 k 30 30 9 9 re f" 0 a UNSEEN-STATE
   s" /op true /OPM 1" s" /DeviceCMYK" s" 0 0 0 1 k q /G gs 20 20 80 80 re f Q .2 .3 0 0 k 30 30 9 9 re f" 0 a UNSEEN-STATE
   s" /OPM 2" s" /DeviceRGB" drawn PDF:E-SYNTAX a UNSEEN-STATE ;
: CROP-IN ( ^PDF:index ^PDF:page ^ARENA:arena n n n n ^PDF-FONT:fonts -- )
   {: ix:^ p:^ a:^ x:n y:n w:n h:n fonts:^ :}
   ix p fonts ix p fonts 2.0 3.0 0 0 400 600 a PDF-RENDER:OPEN-REGION PDF-RENDER:RENDER {: full:^ :}
      ix p fonts ix p fonts 2.0 3.0 x y w h a PDF-RENDER:OPEN-REGION PDF-RENDER:RENDER {: crop:^ :}
      full RASTER:PIXELS {: bytes:str fw:n fh:n fs:n :}
      crop RASTER:PIXELS {: piece:str cw:n ch:n cs:n :}
      cw w T= ch h T=
      h 0 ?do
         bytes y i + fs * x 4 * + w 4 * STR:SLICE
         piece i cs * w 4 * STR:SLICE T$=
      loop
      ix p fonts ix p fonts 1000.0 1000.0 100 100 64 64 a PDF-RENDER:OPEN-REGION PDF-RENDER:RENDER
      RASTER:PIXELS drop {: raw:str rw:n rh:n :} rw 64 T= rh 64 T= raw STR:LEN 16384 T= ;
: CROP-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena n n n n -- )
   {: ix:^ p:^ a:^ x:n y:n w:n h:n :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p a x y w h fonts CROP-IN ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: CROP-CASE ( ^ARENA:arena -- bool )
   {: a:^ :} s" q 12 15 100 160 re W n 0 0 1 rg 1 1 170 180 re f Q 1 0 0 rg 30 40 15 20 re f 0 G 3 w 12 15 m 190 15 l S" a DOC {: ix:^ :}
   0 300 PROP:BETWEEN {: x:n :} 0 450 PROP:BETWEEN {: y:n :}
   1 100 PROP:BETWEEN {: w:n :} 1 150 PROP:BETWEEN {: h:n :}
   ix [: ix swap a x y w h CROP-PAGE ;] PDF:PAGES-EACH 1 = ;
: CROP? ( -- bool ) ARENA:NEW {: a:^ :} [: a CROP-CASE ;] [: a ARENA:RELEASE ;] finally ;
: DIAGONAL-IN ( ^PDF:index ^PDF:page ^ARENA:arena ^PDF-FONT:fonts -- )
   {: ix:^ p:^ a:^ fonts:^ :}
   ix p fonts ix p fonts 2.0 3.0 0 0 400 600 a PDF-RENDER:OPEN-REGION PDF-RENDER:RENDER {: full:^ :}
   ix p fonts ix p fonts 2.0 3.0 137 151 113 211 a PDF-RENDER:OPEN-REGION PDF-RENDER:RENDER {: crop:^ :}
   full RASTER:PIXELS {: bytes:str fw:n fh:n fs:n :}
   crop RASTER:PIXELS {: piece:str cw:n ch:n cs:n :}
   0
   ch 0 ?do cw 4 * 0 ?do {: worst:n :}
      bytes STR:DATA j 151 + fs * + 137 4 * + i + c@
      piece STR:DATA j cs * + i + c@ - abs worst max
   loop loop
   s" clipped diagonal maximum channel difference: " type . cr ;
: EXTREME-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: [: ix p fonts 1.0 $7FE0000000000000 IEEE754:BITS>F64 0 0 64 64 a PDF-RENDER:OPEN-REGION drop ;]
      PDF:E-SYNTAX TTHROWSQ ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: DIAGONAL-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p a fonts DIAGONAL-IN ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: DIAGONAL-CASE ( ^ARENA:arena -- )
   {: a:^ :} s" 0 G 3 w 12 15 m 190 180 l S" a DOC {: ix:^ :}
   ix [: ix swap a DIAGONAL-PAGE ix [: ix swap a EXTREME-PAGE ;] PDF:PAGES-EACH 1 T= ;] PDF:PAGES-EACH 1 T= ;
: STENCIL-DOC ( n bool n n ^ARENA:arena -- ^PDF:index )
   {: width:n inverted:bool codec:n extra:n a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al width 2 * [type] u8 VEC:NEW-N {: base:^ :}
   77 >U8 base VEC:SPAN SPAN:FILL
   al VEC:NEW-BYTES {: mask:^ :}
   width 7 + 8 / {: row:n :}
   row 0 ?do $AA >U8 mask VEC:PUSH c! loop
   row extra + 0 ?do $55 >U8 mask VEC:PUSH c! loop
   SB-RESET s" /Width " SB-APPEND width N+
   s"  /Height 2 /ImageMask true" SB-APPEND
   codec 2 = if s"  /Filter /LZWDecode" SB-APPEND then
   inverted if s"  /Decode [1 0]" SB-APPEND then SB$ a ARENA:COPY {: maskdict:str :}
   mask VEC:BYTES codec 2 = if 1 10000 a LZW-FIXTURE:LITERALS then {: packed:str :}
   SB-RESET s" /Width " SB-APPEND width N+
   s"  /Height 2 /ColorSpace /DeviceGray /BitsPerComponent 8 /Mask 9 0 R" SB-APPEND
   s" 0 1 0 rg 0 0 200 200 re f q 200 0 0 200 0 0 cm /Im Do Q"
   base VEC:BYTES SB$ true packed maskdict codec 1 = a PDF-FIXTURE:IMAGE-MASKED-DOCUMENT VEC:BYTES a PDF:INDEX ;
: STENCIL-TILE ( str n n n n bool ^n -- )
   {: bytes:str x:n y:n w:n h:n inverted:bool count:^ :}
   bytes STR:LEN w h * 4 * T=
   h 0 ?do w 0 ?do
      x i + y j + + 1 and 0= inverted xor {: masked:bool :}
      bytes STR:DATA j w * i + 4 * + {: p:^ :}
      p c@ masked if 0 else 77 then =
      p 1+ c@ masked if 0 else 77 then = and
      p 2 + c@ masked if 0 else 77 then = and
      p 3 + c@ masked if 0 else 255 then = and 0= if PDF:E-SYNTAX throw then
   loop loop w h * count +! ;
: STENCIL-IMAGE ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style ^PDF:index bool ^n ^ARENA:arena -- )
   {: image:PDF-TEXT:image matrix:PDF-GRAPHICS:matrix style:^ ix:^ inverted:bool count:^ owner:^ :}
   ix image style PDF--GRAPHICS-STYLE:FILL [: inverted count STENCIL-TILE ;] owner TILES-IN ;
: STENCIL-WIDE ( ^ARENA:arena ^ARENA:arena -- )
   {: a:^ owner:^ :}
   16387 true 1 0 a STENCIL-DOC {: ix:^ :}
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :}
   ix [: ix swap [: 2drop -1 ;] [: 2drop drop 0.0 ;] [: drop drop 2drop ;]
      [: ix true count owner STENCIL-IMAGE ;] [: drop ;] PDF-TEXT:PAGE-VISIT-PAINTED ;] PDF:PAGES-EACH 1 T=
   count @ 16387 2 * T= s" explicit stencil decoder peak bytes: " type owner ARENA:PEAK . cr ;
: STENCIL-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   3 false 0 0 a STENCIL-DOC a RENDER {: page:^ :}
   page 33 50 PIX 0 255 0 RGB= TTRUE page 100 50 PIX 77 77 77 RGB= TTRUE page 166 50 PIX 0 255 0 RGB= TTRUE
   page 33 150 PIX 77 77 77 RGB= TTRUE page 100 150 PIX 0 255 0 RGB= TTRUE page 166 150 PIX 77 77 77 RGB= TTRUE
   3 false 2 0 a STENCIL-DOC a RENDER RASTER:PIXELS 2drop drop
   page RASTER:PIXELS 2drop drop T$=
   ARENA:NEW {: owner:^ :} [: a owner STENCIL-WIDE ;] [: owner ARENA:RELEASE ;] finally
   [: 3 false 0 -1 a STENCIL-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: 3 false 1 1 a STENCIL-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ ;
: SCALED-DOC ( n n n n bool bool n ^ARENA:arena -- ^PDF:index )
   {: mw:n mh:n bw:n bh:n stencil:bool inverted:bool extra:n a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al bw bh * [type] u8 VEC:NEW-N {: base:^ :}
   77 >U8 base VEC:SPAN SPAN:FILL
   al VEC:NEW-BYTES {: mask:^ :}
   stencil if mw 7 + 8 / else mw then mh *
   extra + 0 ?do i 31 * 17 + 255 and >U8 mask VEC:PUSH c! loop
   SB-RESET s" /Width " SB-APPEND mw N+ s" /Height " SB-APPEND mh N+
   stencil if s" /ImageMask true" else s" /ColorSpace /DeviceGray /BitsPerComponent 8" then SB-APPEND
   inverted if s" /Decode [1 0]" SB-APPEND then SB$ a ARENA:COPY {: maskdict:str :}
   SB-RESET s" /Width " SB-APPEND bw N+ s" /Height " SB-APPEND bh N+
   s" /ColorSpace /DeviceGray /BitsPerComponent 8" SB-APPEND
   stencil if s" /Mask 9 0 R" else s" /SMask 9 0 R" then SB-APPEND
   s" /Im Do" base VEC:BYTES SB$ true mask VEC:BYTES maskdict true a PDF-FIXTURE:IMAGE-MASKED-DOCUMENT VEC:BYTES a PDF:INDEX ;
: SCALED-TILE ( str n n n n n n n n bool bool ^n -- )
   {: bytes:str x:n y:n w:n h:n mw:n mh:n bw:n bh:n stencil:bool inverted:bool count:^ :}
   h 0 ?do w 0 ?do
      x i + 2 * 1+ mw * bw 2 * / {: sx:n :}
      y j + 2 * 1+ mh * bh 2 * / {: sy:n :}
      stencil if sy mw 7 + 8 / * sx 8 / + else sy mw * sx + then
      31 * 17 + 255 and
      stencil if 7 sx 8 mod - rshift 1 and 0= if 255 else 0 then then
      inverted if 255 swap - then {: cov:n :}
      77 cov * 127 + 255 / {: colour:n :}
      bytes STR:DATA j w * i + 4 * + {: p:^ :}
      p c@ colour = p 1+ c@ colour = and p 2 + c@ colour = and p 3 + c@ cov = and
      0= if PDF:E-SYNTAX throw then
   loop loop w h * count +! ;
: SCALED-IMAGE ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style ^PDF:index n n n n bool bool ^n ^ARENA:arena -- )
   {: image:PDF-TEXT:image matrix:PDF-GRAPHICS:matrix style:^ ix:^ mw:n mh:n bw:n bh:n stencil:bool inverted:bool count:^ owner:^ :}
   ix image style PDF--GRAPHICS-STYLE:FILL [: mw mh bw bh stencil inverted count SCALED-TILE ;] owner TILES-IN ;
: SCALED-IN ( n n n n bool bool ^ARENA:arena ^ARENA:arena -- )
   {: mw:n mh:n bw:n bh:n stencil:bool inverted:bool a:^ owner:^ :}
   mw mh bw bh stencil inverted 0 a SCALED-DOC {: ix:^ :}
   stencil 0= if ix mw mh bw bh TEST-SPOOL? mw 4096 > mh bh < and xor 0= TTRUE then
   a ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :}
   ix [: ix swap [: 2drop -1 ;] [: 2drop drop 0.0 ;] [: drop drop 2drop ;]
      [: ix mw mh bw bh stencil inverted count owner SCALED-IMAGE ;] [: drop ;] PDF-TEXT:PAGE-VISIT-PAINTED ;] PDF:PAGES-EACH 1 T=
   count @ bw bh * T= ;
: SCALED ( n n n n bool bool -- )
   {: mw:n mh:n bw:n bh:n stencil:bool inverted:bool :}
   ARENA:NEW {: a:^ :} ARENA:NEW {: owner:^ :}
   [: mw mh bw bh stencil inverted a owner SCALED-IN ;] [: owner ARENA:RELEASE a ARENA:RELEASE ;] finally ;
: SCALED-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   2 2 5 3 false false SCALED
   4096 2 7 3 false false SCALED
   5 3 2 2 true true SCALED
   16387 2 7 3 false false SCALED
   3 5 9 2 true false SCALED
   [: 2 2 5 3 false false -1 a SCALED-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: 5 3 2 2 true true 1 a SCALED-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ ;
: TYPE3-DOC ( str str ^ARENA:arena -- ^PDF:index )
   {: body:str first:str a:^ :}
   body first TYPE3-B$ s" [0.001 0 0 0.001 0 0]" s" [0 0 500 650]" a PDF-FIXTURE:TYPE3-DOCUMENT VEC:BYTES a PDF:INDEX ;
: TYPE3-G ( str n r r r ^VEC:vector<u8> -- )
   {: raw:str code:n off:r width:r step:r out:^ :}
   code 65 = if raw s" A" STR:= off 0.0 f= and width 50.0 f= and step 50.0 f= and TTRUE
   else code 66 T= raw s" B" STR:= off 50.0 f= and width 65.0 f= and step 65.0 f= and TTRUE then
   raw out VEC:APPEND ;
: TYPE3-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   s" /F1" p PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE {: id:n :}
   fonts id PDF-FONT:TYPE3? TTRUE
   fonts id 65 PDF-FONT:GLYPH-BOUNDS TTRUE 1000 T= 600 T= 400 T= 0 T= 0 T=
   fonts id 66 PDF-FONT:GLYPH-BOUNDS TTRUE 1000 T= 650 T= 500 T= 0 T= 100 T=
   [: ix p [: fonts PDF-FONT:RESOLVE ;] [: drop fonts [: out TYPE3-G ;] PDF-FONT:GLYPHS-EACH ;] PDF-TEXT:TEXT-EACH ;]
   [: fonts PDF-FONT:CLOSE ;] finally out VEC:BYTES s" AB" T$= ;
: TYPE3-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" 1 0 0 rg BT /F1 100 Tf 1 0 0 1 10 10 Tm (AB) Tj ET" TYPE3-A$ a TYPE3-DOC {: ix:^ :}
   ix [: ix swap a TYPE3-PAGE ;] PDF:PAGES-EACH 1 T=
   ix a RENDER RASTER:PIXELS 2drop drop {: raster:str :}
   s" 1 0 0 rg 10 10 40 60 re f 70 10 m 110 10 l 90 75 l h f" a DOC a RENDER RASTER:PIXELS 2drop drop raster T$=
   s" 1 0 0 rg BT /F1 100 Tf 3 Tr 1 0 0 1 10 10 Tm (AB) Tj ET" TYPE3-A$ a TYPE3-DOC a RENDER RASTER:PIXELS 2drop drop raster T$=
   [: s" BT /F1 100 Tf (A) Tj ET" s" 500 0 d0 0 0 400 600 re f" a TYPE3-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" BT /F1 100 Tf (A) Tj ET" s" 501 0 0 0 400 600 d1 0 0 400 600 re f" a TYPE3-DOC a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" BT /F1 100 Tf (A) Tj ET" s" 500 0 0 0 400 600 d1 0 0 400 600 re f*" a TYPE3-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" BT /F1 100 Tf (A) Tj ET" s" 500 0 0 0 10 10 d1 0 0 400 600 re f" a TYPE3-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" BT /F1 100 Tf (A) Tj ET" TYPE3-A$ TYPE3-B$ s" [0.001 0 0 0.001 0 0]" s" /Bogus"
      a PDF-FIXTURE:TYPE3-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" BT /F1 100 Tf (A) Tj ET" TYPE3-A$ TYPE3-B$ s" [0.001 0 0 0.001 0 0]" s" [20 0 10 650]"
      a PDF-FIXTURE:TYPE3-DOCUMENT VEC:BYTES a PDF:INDEX a RENDER drop ;] PDF:E-SYNTAX TTHROWSQ
   [: s" BT /F1 100 Tf (A) Tj ET" s" 500 0 0 0 400 600 d1 0 0 400 600 re f 0 0 200 300 re f" a TYPE3-DOC a RENDER drop ;] PDF:E-STREAM-FORM TTHROWSQ ;
EXPORT FONT:FONTS
EXPORT FONT:NEXT
EXPORT PDF-FONT:FONTS-TYPE3-WORK
: OPEN-COUNT ( -- n )
   0 FONTS @ begin dup NULLABLE:SOME? while NEXT swap 1+ swap repeat drop ;
\ Runs `visit` on the page with an arena of its own, whose end leaves no font
\ open.
: LEAVES-NONE ( ^PDF:index [ ^PDF:index ^PDF:page ^ARENA:arena -- ] -- )
   {: ix:^ visit :} OPEN-COUNT {: before:n :}
   ARENA:NEW {: a:^ :}
   [: ix [: ix swap a visit execute ;] PDF:PAGES-EACH 1 T= ;]
   [: a ARENA:RELEASE ;] finally
   OPEN-COUNT before T= ;
: TEXT-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^PDF-FONT:fonts ^VEC:vector<u8> -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix fonts:^ out:^ :}
   raw g fonts out PDF-FONT:SHOW+ ;
: THREE-FONTS ( ^ARENA:arena -- ^PDF:index )
   {: a:^ :}
   s" BT /F1 10 Tf (A) Tj /F2 10 Tf (B) Tj /F3 10 Tf (C) Tj ET"
   s" << /Font << /F1 8 0 R /F2 9 0 R /F3 14 0 R >> >>" s" " s" " s" "
   s" << /Type /Font /Subtype /Type1 /BaseFont /Times-Roman >>"
   a PDF-FIXTURE:SCOPES-DOCUMENT VEC:BYTES a PDF:INDEX ;
: THREE-SHOWN ( ^PDF:index ^PDF:page ^ARENA:arena -- ^PDF-FONT:fonts )
   {: ix:^ p:^ a:^ :} OPEN-COUNT {: before:n :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   ix p a PDF-FONT:OPEN {: f:^ :}
   ix p [: f PDF-FONT:RESOLVE ;] [: f out TEXT-SHOW ;] PDF-TEXT:TEXT-EACH
   out VEC:BYTES s" ABC" T$= OPEN-COUNT before 3 + T= f ;
\ A font closed behind them: CLOSE says so once and closes the others.
: THREE-CLOSED ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   OPEN-COUNT {: before:n :} THREE-SHOWN {: f:^ :}
   f 1 FONT-AT f GEOMETRY MATCH option
      none OF PDF:E-STREAM-FORM throw ENDOF some OF FONT:CLOSE ENDOF ;MATCH
   [: f PDF-FONT:CLOSE ;] FONT:E-HANDLE TTHROWSQ
   OPEN-COUNT before T= f PDF-FONT:CLOSE ;
: FIRST-FONT ( ^PDF:index ^PDF:page ^ARENA:arena -- ^PDF-FONT:fonts n )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: f:^ :}
   f s" /F1" p PDF-PAGE:RESOURCES @ f PDF-FONT:RESOLVE ;
: A-BOUNDED ( ^PDF-FONT:fonts n -- )
   65 PDF-FONT:GLYPH-BOUNDS TTRUE 2drop 2drop drop ;
: ONE-OPEN ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   OPEN-COUNT {: before:n :} FIRST-FONT A-BOUNDED OPEN-COUNT before 1+ T= ;
\ A font that opens as another kind than its dictionary names is closed there.
: NONE-OPEN ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   OPEN-COUNT {: before:n :} FIRST-FONT {: f:^ id:n :}
   [: f id A-BOUNDED ;] PDF:E-SYNTAX TTHROWSQ OPEN-COUNT before T= ;
variable ENDED
: NOTE-END ( ^u8 -- ) drop 1 ENDED +! ;
: TYPE3-LEFT ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   FIRST-FONT {: f:^ id:n :} f id A-BOUNDED
   f FONTS-TYPE3-WORK @ 8 [: NOTE-END ;] ARENA:ALLOC-DISPOSE 2drop ;
: TYPE3-END ( ^ARENA:arena -- )
   {: a:^ :} 0 ENDED !
   s" BT /F1 100 Tf (A) Tj ET" TYPE3-A$ a TYPE3-DOC [: TYPE3-LEFT ;] LEAVES-NONE ENDED @ 1 T= ;
: EMBEDDED-ENDS ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   s" BT /F1 10 Tf (A) Tj ET" {: body:str :}
   al VEC:NEW-BYTES {: font:^ :}
   s" /usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" font FS:READ-FILE+ TTRUE
   2 0 ?do
      font VEC:BYTES 32 s" /WinAnsiEncoding" body s" " i 0<> a PDF-FIXTURE:SIMPLE-FONT-DOCUMENT
      VEC:BYTES a PDF:INDEX [: ONE-OPEN ;] LEAVES-NONE
   loop
   al VEC:NEW-BYTES {: otf:^ :}
   s" /usr/share/fonts/opentype/urw-base35/NimbusSans-Regular.otf" otf FS:READ-FILE+ TTRUE
   otf VEC:BYTES PDF-FIXTURE:CFF-DATA {: cff:str :}
   SB-RESET s"  /Length1 1 /Length2 1 /Length3 " SB-APPEND cff STR:LEN 2 - N+
   cff s" /WinAnsiEncoding" body s" " true s" /FontFile" SB$ a PDF-FIXTURE:POSTSCRIPT-DOCUMENT
   VEC:BYTES a PDF:INDEX [: NONE-OPEN ;] LEAVES-NONE ;
: FONT-ENDS ( ^ARENA:arena -- )
   {: a:^ :} a THREE-FONTS {: ix:^ :}
   ix [: THREE-SHOWN drop ;] LEAVES-NONE ix [: THREE-CLOSED ;] LEAVES-NONE
   a EMBEDDED-ENDS ;
: RUN-IN ( ^ARENA:arena -- )
   {: a:^ :} a PAINT-CASES a EXT-CASES a DASH-CASES a PATHLESS-CASES a DASH-FORM a UNBALANCED-CASES a OPACITY-CASES a DIAGONAL-CASE a STRICT-CASES a PAGE-GROUPS a FORM-GROUPS a GROUP-PARTS a GROUP-PICTURES a MASK-PARTS a MASK-REPEATS a MASK-CASES a KNOCK-CASES a KNOCK-PICTURES a UNSEEN-STATES a SMOOTH-CASES a MATTE-CASES a ANNOTATION-CASES a IMAGE-CASES a STENCIL-CASES a SCALED-CASES a TYPE3-CASES a TYPE3-END SAMPLE-PROPERTIES IMAGE-MEMORY MASK-MEMORY HB-TARGET-LINUX? if a GLYPHS a VISIBILITY-CASES a GROUP-SEEN a MASK-SEEN a TOLD-CASES a OPACITY-VISIBLE a COMBINED-VISIBLE a KNOCKOUT-VISIBLE a INHERITED-KNOCKOUT a STANDARD-CASES a FONT-ENDS then ;
: RUN ( -- )
   64 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: RECT? ;] PROP:CHECK TTRUE
   CONFIG [: DASH? ;] PROP:CHECK TTRUE
   32 CONFIG PROP-CONFIG:COUNT ! CONFIG [: CROP? ;] PROP:CHECK TTRUE
   ARENA:NEW {: a:^ :} [: a RUN-IN ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
[then]
;package
