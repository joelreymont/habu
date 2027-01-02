\ Actual PDF appearance streams, selection/placement and paint-order proof.
require test/pdf-fixture.f
require src/lib/pdf-render.f
require src/lib/pdf-font.f
require src/lib/pdf-text.f
require src/lib/pdf-graphics.f
require src/lib/pdf.f
require src/lib/raster.f
require src/lib/arena.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/test/assert.f
require src/lib/property.f
require src/lib/fmt.f

package PDF-WIDGET-TEST
private
HB-TARGET-WINDOWS? 0= [if]
: PIX ( ^RASTER:surface n n -- n n n )
   {: s:^ x:n y:n :} s RASTER:PIXELS {: bytes:str w:n h:n stride:n :}
   bytes STR:DATA y stride * + x 4 * + {: p:^ :}
   p 3 + c@ 255 = TTRUE p 2 + c@ p 1+ c@ p c@ ;
: RGB= ( n n n n n n -- bool )
   {: r:n g:n b:n rr:n gg:n bb:n :} r rr = g gg = and b bb = and ;
: RECORD-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^VEC:vector<u8> ^PDF-RENDER:page -- r )
   {: bytes:str state:^ matrix:PDF-GRAPHICS:matrix shown:^ render:^ :}
   bytes shown VEC:APPEND bytes state matrix render PDF-RENDER:SHOW ;
: VISIBLE-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   ix p fonts 200 a PDF-RENDER:OPEN-VISIBLE {: render:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: shown:^ :}
   [: ix p [: fonts PDF-FONT:RESOLVE ;] [: shown render RECORD-SHOW ;]
      [: render PDF-RENDER:PAINT ;] [: render PDF-RENDER:IMAGE ;] [: render PDF-RENDER:OPERATOR ;] PDF-TEXT:PAGE-VISIT-PAINTED
      shown VEC:BYTES s" AB" STR:= TTRUE
      render 1 PDF-RENDER:VISIBLE? TFALSE render 2 PDF-RENDER:VISIBLE? TTRUE
      render PDF-RENDER:SURFACE 52 42 PIX 255 0 0 RGB= TTRUE
      render PDF-RENDER:SURFACE 49 42 PIX 255 255 255 RGB= TTRUE
      render PDF-RENDER:SURFACE 5 195 PIX 0 0 255 RGB= TTRUE ;]
   [: fonts PDF-FONT:CLOSE ;] finally ;
: BLUE ( ^RASTER:surface -- ) {: surface:^ :}
   surface 52 42 PIX 0 0 255 RGB= TTRUE surface 49 42 PIX 255 255 255 RGB= TTRUE
   surface 5 195 PIX 0 0 255 RGB= TTRUE ;
: RENDER ( ^PDF:index ^PDF:page ^ARENA:arena -- ^RASTER:surface )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts 200 a PDF-RENDER:PAGE ;]
   [: fonts PDF-FONT:CLOSE ;] finally ;
: RENDER-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- ) RENDER BLUE ;
: RUN-DOC ( ^VEC:vector<u8> ^ARENA:arena [ ^PDF:index ^PDF:page ^ARENA:arena -- ] -- )
   {: v:^ a:^ run :} v VEC:BYTES a PDF:INDEX {: ix:^ :}
   ix [: ix swap a run execute ;] PDF:PAGES-EACH 1 T= ;
TYPED-VARIABLE CONFIG PROP:config
: NUMBER+ ( n ^VEC:vector<u8> -- )
   {: num:n v:^ :} num FMT:INT$ v VEC:APPEND 32 v VEC:PUSH c! ;
: PLACEMENT? ( ^ARENA:arena -- bool )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: matrix:^ :}
   1 4 PROP:BETWEEN {: sx:n :} 1 4 PROP:BETWEEN {: sy:n :} 0 3 PROP:BETWEEN {: turn:n :}
   s" /Matrix [" matrix VEC:APPEND
   turn 0= if sx 0 0 sy else
   turn 1 = if 0 sx sy negate 0 else
   turn 2 = if sx negate 0 0 sy negate else 0 sx negate sy 0 then then then
   {: aa:n bb:n cc:n dd:n :} aa matrix NUMBER+ bb matrix NUMBER+ cc matrix NUMBER+ dd matrix NUMBER+
   -100 100 PROP:BETWEEN matrix NUMBER+ -100 100 PROP:BETWEEN matrix NUMBER+ s" ] " matrix VEC:APPEND
   s" " s" " s" /AP << /N 6 0 R >>" matrix VEC:BYTES
   s" 1 0 0 rg 10 20 50 100 re f 0 0 1 rg 60 20 50 100 re f" false a PDF-FIXTURE:WIDGET-DOCUMENT
   VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] ^RASTER:surface ALLOC:NEW {: out:^ :}
   ix [: ix swap a RENDER out ! ;] PDF:PAGES-EACH 1 <> if false exit then
   out @ {: s:^ :}
   s 49 90 PIX 255 255 255 RGB= s 150 90 PIX 255 255 255 RGB= and
   turn 0= if s 75 65 PIX 255 0 0 RGB= s 125 115 PIX 0 0 255 RGB= and else
   turn 1 = if s 75 115 PIX 255 0 0 RGB= s 125 65 PIX 0 0 255 RGB= and else
   turn 2 = if s 125 115 PIX 255 0 0 RGB= s 75 65 PIX 0 0 255 RGB= and else
   s 125 65 PIX 255 0 0 RGB= s 75 115 PIX 0 0 255 RGB= and then then then and ;
: PLACEMENT ( -- bool ) ARENA:NEW {: a:^ :} [: a PLACEMENT? ;] [: a ARENA:RELEASE ;] finally ;
: GENERATED-SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^VEC:vector<u8> ^PDF-RENDER:page -- r )
   {: bytes:str state:^ matrix:PDF-GRAPHICS:matrix shown:^ render:^ :}
   state matrix PDF-TEXT:POSITION {: x:r y:r :}
   x 52.0 f- fabs 0.000001 f< TTRUE y 66.934 f- fabs 0.000001 f< TTRUE
   bytes state matrix shown render RECORD-SHOW ;
: GENERATED-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   ix p fonts 200 a PDF-RENDER:OPEN-VISIBLE {: render:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: shown:^ :}
   [: ix p [: fonts PDF-FONT:RESOLVE ;] [: shown render GENERATED-SHOW ;]
      [: render PDF-RENDER:PAINT ;] [: render PDF-RENDER:IMAGE ;] [: render PDF-RENDER:OPERATOR ;] PDF-TEXT:PAGE-VISIT-PAINTED
      shown VEC:BYTES s" Field value" STR:= TTRUE render 1 PDF-RENDER:VISIBLE? TTRUE
      render PDF-RENDER:SURFACE 5 195 PIX 0 0 255 RGB= TTRUE
      render PDF-RENDER:SURFACE 49 143 PIX 255 255 255 RGB= TTRUE ;]
   [: fonts PDF-FONT:CLOSE ;] finally ;
: BLANK-PAGE ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   RENDER {: s:^ :} s 75 130 PIX 255 255 255 RGB= TTRUE s 5 195 PIX 0 0 255 RGB= TTRUE ;
: STYLE-BLANK ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   RENDER {: s:^ :}
   \ Check the whole widget rectangle and its immediate border.
   s RASTER:PIXELS {: bytes:str w:n h:n stride:n :}
   141 119 ?do 151 49 ?do bytes STR:DATA j stride * + i 4 * + LE:u32@ 4294967295 <> if
      false TTRUE unloop unloop exit then loop loop true TTRUE ;
: STYLE-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" " s" " s" /MK << >> /BS << /W 1 /S /U >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
   a [: STYLE-BLANK ;] RUN-DOC
   [: s" " s" " s" /MK << /BC [1 0 0] >> /BS << /W 1 /S /U >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
      a [: STYLE-BLANK ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   s" " s" " s" /AS /Off /MK << /CA (4) >> /AP << /N << /Yes 6 0 R >> >>" s" " s" 1 0 0 rg 10 20 100 100 re f" s" [50 60 150 80]" s" << /FT /Btn /V /Off /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
   a [: STYLE-BLANK ;] RUN-DOC
   s" " s" " s" /AS /Off" s" " s" " s" [50 60 150 80]" s" << /FT /Btn /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
   a [: STYLE-BLANK ;] RUN-DOC
   [: s" " s" " s" /AS /Off" s" " s" " s" [50 60 150 80]" s" << /FT /Btn /V /Yes /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
      a [: STYLE-BLANK ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " s" " s" /AS /Yes" s" " s" " s" [50 60 150 80]" s" << /FT /Btn /V /Yes /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
      a [: STYLE-BLANK ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " s" " s" /AS /Off /MK << /CA (4) /BC [1 0 0] >> /AP << /N << /Yes 6 0 R >> >>" s" " s" 1 0 0 rg 10 20 100 100 re f" s" [50 60 150 80]" s" << /FT /Btn /V /Off /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
      a [: STYLE-BLANK ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   s" " s" " s" /AS /Yes /MK << /CA (4) >> /AP << /N << /Yes 6 0 R >> >>" s" " s" 1 0 0 rg 10 20 100 100 re f" s" [50 60 150 80]" s" << /FT /Btn /V /Yes /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
   a [: RENDER 75 130 PIX 255 0 0 RGB= TTRUE ;] RUN-DOC ;
: GENERATED-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" /DR << /Font << /F1 8 0 R >> >> /DA (/F1 12 Tf 0 g) " {: acro:str :}
   s" " acro s" /DA (/F1 0 Tf 0 g) /Ff 4096 /V () /MK << /BC [] /BG [] >> /BS << /W 0 >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
   a [: BLANK-PAGE ;] RUN-DOC
   s" " acro s" /Ff 12587008 /AA << /K << /S /JavaScript /JS (1) >> >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
   a [: BLANK-PAGE ;] RUN-DOC
   s" " acro s" /Ff 8388608 /AA << /C << /S /JavaScript /JS (1) >> /D << /S /JavaScript /JS (1) >> /F << /S /JavaScript /JS (1) >> /K << /S /JavaScript /JS (1) >> >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
   a [: STYLE-BLANK ;] RUN-DOC
   s" " acro s" /AA << /C << /S /JavaScript /JS (1) >> >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
   a [: STYLE-BLANK ;] RUN-DOC
   [: s" " acro s" /AA << /Unknown << /S /JavaScript /JS (1) >> >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
      a [: BLANK-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " acro s" /AA << /F (malformed) >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
      a [: BLANK-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " acro s" /DV (Default) /AA << /F << /S /JavaScript /JS (1) >> >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
      a [: BLANK-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " acro s" /V () /AA << /F << /S /JavaScript /JS (1) >> >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
      a [: BLANK-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " s" /NeedAppearances true " s" /AA << /C << /S /JavaScript /JS (1) >> >>" s" " s" " s" [50 60 150 80]" s" " s" " false a PDF-FIXTURE:WIDGET-PAIR
      a [: BLANK-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " acro s" /Ff 8388608 /V (Field value) /AA << /K << /S /JavaScript /JS (1) >> >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
      a [: GENERATED-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " acro s" /Ff 8388608 /MK << /BG [1 0 0] >> /AA << /K << /S /JavaScript /JS (1) >> >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
      a [: BLANK-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   s" " acro s" " s" " s" " s" [50 60 150 80]" s" << /FT /Tx /T (Owner) /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
   a [: BLANK-PAGE ;] RUN-DOC
   s" " s" /NeedAppearances true " s" " s" " s" " s" [50 60 150 80]" s" << /FT /Tx /V () /Kids [5 0 R] >>" s" " false a PDF-FIXTURE:WIDGET-PAIR
   a [: STYLE-BLANK ;] RUN-DOC
   s" " acro s" " s" " s" " s" [50 60 150 80]" s" << /FT /Sig /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
   a [: BLANK-PAGE ;] RUN-DOC
   s" " s" /NeedAppearances true " s" " s" " s" " s" [50 60 150 80]" s" << /FT /Sig /Kids [5 0 R] >>" s" " false a PDF-FIXTURE:WIDGET-PAIR
   a [: STYLE-BLANK ;] RUN-DOC
   [: s" " s" /NeedAppearances true /DR << /Font << /F1 8 0 R >> >> /DA (/F1 12 Tf 0 g) " s" /V (Visible value)" s" " s" " s" [50 60 150 80]" s" " s" " false a PDF-FIXTURE:WIDGET-PAIR
      a [: BLANK-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " acro s" " s" " s" " s" [50 60 150 80]" s" << /FT /Sig /V << /Type /Sig >> /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
      a [: BLANK-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   s" " acro s" " s" " s" " s" [50 60 150 80]" s" << /FT /Ch /T (Owner) /Kids [5 0 R] /Ff 131072 /Opt [(Alpha) (Beta)] /I [] >>" false a PDF-FIXTURE:WIDGET-OWNER
   a [: BLANK-PAGE ;] RUN-DOC
   [: s" " acro s" " s" " s" " s" [50 60 150 80]" s" << /FT /Ch /T (Owner) /Kids [5 0 R] /Ff 131072 /Opt [(Alpha) (Beta)] /I [1] >>" false a PDF-FIXTURE:WIDGET-OWNER
      a [: BLANK-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   s" " acro s" " s" " s" " s" [50 60 150 80]" s" << /FT /Tx /T (Owner) /Kids [5 0 R] /V (Field value) /DA (/F1 12 Tf 0 g) >>" false a PDF-FIXTURE:WIDGET-OWNER
   a [: GENERATED-PAGE ;] RUN-DOC
   [: s" " acro s" /MK << /BG [1 0 0] >>" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
      a [: BLANK-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   s" " acro s" /Ff 8388608 /V (Field value)" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
   a [: GENERATED-PAGE ;] RUN-DOC
   s" " s" " s" /DA (/F1 12 Tf 0 g)" s" " s" " s" [50 60 150 80]" s" << /FT /Ch /V (Field value) /Ff 131072 /Opt [(Other) (Field value)] /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
   a [: GENERATED-PAGE ;] RUN-DOC
   [: s" " s" " s" /DA (/F1 12 Tf 0 g)" s" " s" " s" [50 60 150 80]" s" << /FT /Ch /V (Field value) /Ff 131072 /Opt [[(Field value) (Shown label)]] /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
      a [: GENERATED-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " s" " s" /DA (/F1 12 Tf 0 g)" s" " s" " s" [50 60 150 80]" s" << /FT /Ch /V (Field value) /Ff 131072 /Opt [(Other) (Field value)] /I [0] /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
      a [: GENERATED-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " s" " s" /DA (/F1 12 Tf 0 g)" s" " s" " s" [50 60 150 80]" s" << /FT /Ch /V (Field value) /Ff 131072 /Opt [(Other)] /Kids [5 0 R] >>" false a PDF-FIXTURE:WIDGET-OWNER
      a [: GENERATED-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " acro s" /V (Field value) /DA (/F1 0 Tf 0 g)" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT
      a [: GENERATED-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " acro s" /Ff 8388608 /V (ABCDEFGHIJKLMNO)" s" " s" " s" [50 60 75 80]" false a PDF-FIXTURE:WIDGET-AT
      a [: RENDER drop ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ ;
: APPEARANCE ( ^ARENA:arena -- str )
   {: a:^ :} s" " s" " s" /AP << /N 6 0 R >>" s" " s" 0 g BT /F1 40 Tf 20 45 Td (AB) Tj ET" false
   a PDF-FIXTURE:WIDGET-DOCUMENT VEC:BYTES ;
: PICTURE ( str ^ARENA:arena -- str )
   {: bytes:str a:^ :} bytes a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] ^RASTER:surface ALLOC:NEW {: out:^ :}
   ix [: ix swap a RENDER out ! ;] PDF:PAGES-EACH 1 T= out @ RASTER:PIXELS 2drop drop ;
\ One the reader writes itself from the field's value, in a named font.
: WRITTEN ( str ^ARENA:arena -- str )
   {: name:str a:^ :}
   SB-RESET s" /DA (/F1 12 Tf 0 g) /DR << /Font << /F1 << /Type /Font /Subtype /TrueType /Encoding /WinAnsiEncoding /BaseFont /" SB-APPEND name SB-APPEND
   s"  /FontDescriptor << /Type /FontDescriptor /Flags 32 /Ascent 718 /Descent -207 >> >> >> >> " SB-APPEND
   s" " SB$ a ARENA:COPY s" /V (Field value)" s" " s" " s" [50 60 150 80]" false a PDF-FIXTURE:WIDGET-AT VEC:BYTES ;
: UNHELD-FONT ( ^ARENA:arena -- )
   {: a:^ :} s" a field's font not held" T-LABEL
   a APPEARANCE {: bytes:str :}
   bytes s" /Helvetica" s" /Arial-Reg" PDF-FIXTURE:RENAME
   bytes a PICTURE a APPEARANCE a PICTURE T$=
   s" ArialMT" a WRITTEN a PICTURE s" Helvetica" a WRITTEN a PICTURE T$= ;
: APPEARANCE-TAGS ( ^ARENA:arena -- )
   {: a:^ :} a APPEARANCE {: bytes:str :}
   bytes s" /Type /XObject /Subtype /Form" s"                              " PDF-FIXTURE:RENAME
   bytes a PICTURE a APPEARANCE a PICTURE T$=
   a APPEARANCE {: wrong:str :}
   wrong s" /Subtype /Form" s" /Subtype /Font" PDF-FIXTURE:RENAME
   [: wrong a PICTURE drop ;] PDF:E-STREAM-FORM TTHROWSQ
   a APPEARANCE {: wrong-type:str :}
   wrong-type s" /Type /XObject" s" /Type /XObjecX" PDF-FIXTURE:RENAME
   [: wrong-type a PICTURE drop ;] PDF:E-STREAM-FORM TTHROWSQ ;
: RUN-IN ( ^ARENA:arena -- )
   {: a:^ :} [: a UNHELD-FONT ;] T-CASE a GENERATED-CASES a STYLE-CASES a APPEARANCE-TAGS
   s" BT /F1 25 Tf 60 80 Td (A) Tj ET 0 0 1 1 re W n" s" "
   s" /F 4 /V (Not visible) /AP << /N 6 0 R >>"
   s" /Matrix [2 0 0 3 -20 -40] " s" 1 0 0 rg 10 20 100 100 re f 0 g BT /F1 22 Tf 20 45 Td (B) Tj ET" true a PDF-FIXTURE:WIDGET-DOCUMENT
   a [: VISIBLE-PAGE ;] RUN-DOC
   s" an appearance that is a group" T-LABEL [:
      s" BT /F1 25 Tf 60 80 Td (A) Tj ET 0 0 1 1 re W n" s" "
      s" /F 4 /AP << /N 6 0 R >>"
      s" /Group << /S /Transparency /I true /CS /DeviceRGB >> " s" 1 0 0 rg 10 20 100 100 re f 0 g BT /F1 22 Tf 20 45 Td (B) Tj ET" true a PDF-FIXTURE:WIDGET-DOCUMENT
      a [: VISIBLE-PAGE ;] RUN-DOC ;] catch 0 T= T-LABEL-CLEAR
   s" " s" " s" /AS /Other /AP << /N << /Yes 6 0 R /Other 7 0 R >> >>"
   s" " s" 1 0 0 rg 10 20 100 100 re f" false a PDF-FIXTURE:WIDGET-DOCUMENT a [: RENDER-PAGE ;] RUN-DOC
   s" " s" " s" /AS /Oth#65r /AP << /N << /Yes 6 0 R /Ot#68er 7 0 R >> >>"
   s" " s" 1 0 0 rg 10 20 100 100 re f" false a PDF-FIXTURE:WIDGET-DOCUMENT a [: RENDER-PAGE ;] RUN-DOC
   [: s" " s" /NeedAppearances true " s" /AP << /N 6 0 R >>" s" " s" " false a PDF-FIXTURE:WIDGET-DOCUMENT
      a [: RENDER-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " s" " s" /AS /Missing /AP << /N << /Yes 6 0 R >> >>" s" " s" " false a PDF-FIXTURE:WIDGET-DOCUMENT
      a [: RENDER-PAGE ;] RUN-DOC ;] PDF:E-STREAM-FORM TTHROWSQ ;
public
: RUN ( -- )
   24 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: PLACEMENT ;] PROP:CHECK TTRUE
   ARENA:NEW {: a:^ :} [: a RUN-IN ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
[then]
;package
