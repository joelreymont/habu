\ Native PDF paint visitor over borrowed paths and exact font outlines.
\ The document owns the PDF index and shared font faces; this page owns its
\ raster and drawing context. Unsupported paint semantics are explicit.
require src/lib/pdf.f
require src/lib/pdf-text.f
require src/lib/pdf-font.f
require src/lib/pdf-graphics.f
require src/lib/pdf-image.f
require src/lib/pdf-visibility.f
require src/lib/font.f
require src/lib/raster.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/cursor.f
require src/lib/fmath.f
require src/lib/string.f
require src/lib/task.f

package PDF-RENDER
private
\ `drawing` is a text object from its Do to the scope of the Form drawn or, past
\ an image, to the next operator.
ENUM text-object closed open drawing ;ENUM
\ The image drawn last, for the next: `new` before any, `met` when it has been drawn
\ once, `held` when its samples are kept too. They are kept from its second drawing
\ on, so an image drawn once costs nothing, and only while no other is drawn: at most
\ as many as the page has pixels, as the image's own or, when it has more, as the
\ page's pixels it falls on, which serve where its matrix is the same.
ENUM hold-state new met held ;ENUM
STRUCTURE piece DERIVE addr
   FIELD from n
   FIELD x n
   FIELD y n
   FIELD width n
   FIELD height n
;STRUCTURE
STRUCTURE hold DERIVE addr
   FIELD state hold-state
   FIELD ref PDF:reference
   FIELD fill PDF-GRAPHICS:colour
   FIELD matrix PDF-GRAPHICS:matrix
   FIELD top bool
   FIELD arena nullable<ARENA:arena>
   FIELD samples ^VEC:vector<u8>
   FIELD pieces ^VEC:vector<piece>
   FIELD cursor CURSOR:cursor
;STRUCTURE
public
STRUCTURE page OPAQUE DERIVE addr
   FIELD index ^PDF:index
   FIELD raster ^RASTER:surface
   FIELD width n
   FIELD height n
   FIELD arena ^ARENA:arena
   FIELD text-group nullable<PDF-VISIBILITY:visibility>
   FIELD text-mode n
   FIELD text text-object
   FIELD depth n
   FIELD clipped n
   FIELD hold ^hold
   FIELD forms ^VEC:vector<n>
   FIELD group-bytes str
   FIELD group-shapes str
   FIELD visibility nullable<PDF-VISIBILITY:visibility>
   FIELD outline ^FONT:outline
   FIELD fonts ^PDF-FONT:fonts
   FIELD matrix PDF-GRAPHICS:matrix
   FIELD x r
   FIELD y r
   FIELD start-x r
   FIELD start-y r
;STRUCTURE
private
CAST: >PAGE ( ^u8 -- ^page )
: MATRIX ( ^RASTER:surface PDF-GRAPHICS:matrix -- )
   {: s:^ m:PDF-GRAPHICS:matrix :} s m PDF--GRAPHICS-MATRIX:UNMAKE RASTER:MATRIX ;
: COLOUR ( ^RASTER:surface ^PDF-GRAPHICS:colour r -- )
   {: s:^ c:^ alpha:r :}
   s c PDF-GRAPHICS:DEVICE-RGB alpha RASTER:COLOUR ;
: UNIFORM-SCALE ( PDF-GRAPHICS:matrix -- r )
   PDF--GRAPHICS-MATRIX:UNMAKE {: a:r b:r c:r d:r e:r f:r :}
   a a f* b b f* f+ {: x:r :} c c f* d d f* f+ {: y:r :}
   x y f= a c f* b d f* f+ 0.0 f= and x 0.0 f> and x FMATH:FINITE? and 0= if PDF:E-STREAM-FORM throw then
   x fsqrt ;
: PEN ( ^page ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix -- )
   {: p:^ style:^ ctm:PDF-GRAPHICS:matrix :} p PAGE-RASTER @ {: s:^ :}
   style PDF--GRAPHICS-STYLE:WIDTH @ {: width:r :}
   p PAGE-MATRIX @ ctm PDF-GRAPHICS:PRODUCT {: matrix:PDF-GRAPHICS:matrix :}
   width 0.0 f= if style PDF--GRAPHICS-STYLE:DASH @ NULL-PTR = if s PDF-GRAPHICS:IDENTITY MATRIX 1.0
      else s matrix MATRIX 1.0 matrix UNIFORM-SCALE f/ then
   else s matrix MATRIX width then {: pen:r :}
   s pen style PDF--GRAPHICS-STYLE:CAP @ style PDF--GRAPHICS-STYLE:JOIN @ style PDF--GRAPHICS-STYLE:MITER @ RASTER:PEN
   s style PDF--GRAPHICS-STYLE:DASH @ style PDF--GRAPHICS-STYLE:PHASE @ RASTER:DASH ;
: ELEMENT ( ^PDF-GRAPHICS:element ^RASTER:surface -- )
   {: e:^ s:^ :}
   e PDF--GRAPHICS-ELEMENT:KIND @ MATCH PDF-GRAPHICS:segment
      move OF s e PDF--GRAPHICS-ELEMENT:X1 @ e PDF--GRAPHICS-ELEMENT:Y1 @ RASTER:MOVE ENDOF
      line OF s e PDF--GRAPHICS-ELEMENT:X1 @ e PDF--GRAPHICS-ELEMENT:Y1 @ RASTER:LINE ENDOF
      cubic OF s e PDF--GRAPHICS-ELEMENT:X1 @ e PDF--GRAPHICS-ELEMENT:Y1 @
         e PDF--GRAPHICS-ELEMENT:X2 @ e PDF--GRAPHICS-ELEMENT:Y2 @
         e PDF--GRAPHICS-ELEMENT:X3 @ e PDF--GRAPHICS-ELEMENT:Y3 @ RASTER:CURVE ENDOF
      close OF s RASTER:CLOSE ENDOF
   ;MATCH ;
: PATH ( ^PDF-GRAPHICS:path ^page -- )
   {: path:^ p:^ :} p PAGE-RASTER @ {: s:^ :}
   s p PAGE-MATRIX @ MATRIX s RASTER:PATH
   path PDF-GRAPHICS:COUNT 0 ?do path i PDF-GRAPHICS:ELEMENT s ELEMENT loop ;
: TRACK ( ^page bool n bool [ -- ] -- )
   {: p:^ stroke:bool id:n keep:bool paint :}
   p PAGE-VISIBILITY @ MATCH nullable
      none OF ENDOF
      some OF {: v:^ :} p PAGE-RASTER @ stroke RASTER:BOUNDS id v paint PDF-VISIBILITY:PAINT if
         keep 0= if p PAGE-RASTER @ RASTER:PATH then exit then ENDOF
   ;MATCH paint execute ;
: FILL ( ^page bool bool n -- )
   {: p:^ even:bool keep:bool id:n :} p PAGE-RASTER @ {: s:^ :}
   p false id keep [: s even keep RASTER:FILL ;] TRACK ;
: STROKE ( ^page bool n -- )
   {: p:^ keep:bool id:n :} p PAGE-RASTER @ {: s:^ :}
   p true id keep [: s keep RASTER:STROKE ;] TRACK ;
: PARTIAL? ( ^PDF-GRAPHICS:style -- bool )
   dup PDF--GRAPHICS-STYLE:FILL-ALPHA @ 1.0 f= swap PDF--GRAPHICS-STYLE:STROKE-ALPHA @ 1.0 f= and 0= ;
32 constant GROUP-SIDE
GROUP-SIDE 4 * constant GROUP-ROW
GROUP-SIDE GROUP-ROW * constant GROUP-BYTES
\ The stroke replaces fill by geometric shape, not by its paint opacity.
\ The final premultiplied source is composited once against the page.
: LAYER ( str n n n n n str n n n -- )
   {: samples:str x:n y:n w:n h:n stride:n dst:str left:n top:n kind:n :}
   x left < y top < or w GROUP-SIDE > or h GROUP-SIDE > or
   x left - w + GROUP-SIDE > or y top - h + GROUP-SIDE > or if PDF:E-SYNTAX throw then
   h 0 ?do w 0 ?do
      dst STR:DATA y top - j + GROUP-ROW * x left - i + 4 * + + {: d:^ :}
      samples STR:DATA j stride * i kind 1 = if 1 else 4 then * + + {: s:^ :}
      kind 1 = if s c@ {: shape:n :}
         4 0 ?do 0 d i + c@ shape RASTER:OVER-BYTE >U8 d i + c! loop
      else kind 0 = if 4 0 ?do s i + c@ d i + c! loop
         else 4 0 ?do s i + c@ d i + c@ + 255 min >U8 d i + c! loop then
      then
   loop loop ;
: SHAPE-LAYER ( str n n n n n str n n -- )
   {: samples:str x:n y:n w:n h:n stride:n dst:str left:n top:n :}
   x left < y top < or w GROUP-SIDE > or h GROUP-SIDE > or
   x left - w + GROUP-SIDE > or y top - h + GROUP-SIDE > or if PDF:E-SYNTAX throw then
   h 0 ?do w 0 ?do
      dst STR:DATA y top - j + GROUP-SIDE * x left - i + + + {: d:^ :}
      samples STR:DATA j stride * i + + c@ {: shape:n :}
      shape d c@ shape RASTER:OVER-BYTE >U8 d c!
   loop loop ;
: KNOCKOUT-SHAPE ( str n n n n n str str n n -- )
   {: raw:str x:n y:n w:n h:n stride:n bytes:str shapes:str left:n top:n :}
   raw x y w h stride bytes left top 1 LAYER
   shapes STR:LEN 0<> if raw x y w h stride shapes left top SHAPE-LAYER then ;
: COMBINED-SOURCE ( ^RASTER:surface ^PDF-GRAPHICS:style bool n n str str -- )
   {: s:^ style:^ even:bool x:n y:n bytes:str shapes:str :}
   0 bytes STR:DATA GROUP-BYTES SPAN:MAKE SPAN:FILL
   s x y GROUP-SIDE GROUP-SIDE
   [: s style PDF--GRAPHICS-STYLE:FILL style PDF--GRAPHICS-STYLE:FILL-ALPHA @ COLOUR s even true RASTER:FILL ;]
   [: bytes x y 0 LAYER ;] RASTER:PAINT-SAMPLE
   shapes STR:LEN 0<> if
      s x y GROUP-SIDE GROUP-SIDE
      [: s 0.0 0.0 0.0 1.0 RASTER:COLOUR s even true RASTER:FILL ;]
      [: shapes x y SHAPE-LAYER ;] RASTER:COVERAGE
   then
   s x y GROUP-SIDE GROUP-SIDE
   [: s 0.0 0.0 0.0 1.0 RASTER:COLOUR s true RASTER:STROKE ;]
   [: bytes shapes x y KNOCKOUT-SHAPE ;] RASTER:COVERAGE
   s x y GROUP-SIDE GROUP-SIDE
   [: s style PDF--GRAPHICS-STYLE:STROKE style PDF--GRAPHICS-STYLE:STROKE-ALPHA @ COLOUR s true RASTER:STROKE ;]
   [: bytes x y 2 LAYER ;] RASTER:PAINT-SAMPLE ;
: GROUP-TILE ( ^page ^PDF-GRAPHICS:style bool n n n str -- )
   {: p:^ style:^ even:bool id:n x:n y:n bytes:str :}
   p PAGE-RASTER @ {: s:^ :}
   s style even x y bytes s" " COMBINED-SOURCE
   p PAGE-WIDTH @ p PAGE-HEIGHT @ {: ww:n hh:n :}
   ww x - GROUP-SIDE min {: w:n :} hh y - GROUP-SIDE min {: h:n :}
   p PAGE-VISIBILITY @ MATCH nullable
      none OF s bytes x y w h GROUP-ROW RASTER:OPAQUE-OVER ENDOF
      some OF {: v:^ :} bytes x y w h GROUP-ROW id v PDF-VISIBILITY:SOURCE ENDOF
   ;MATCH ;
: GROUP-TILES ( ^page ^PDF-GRAPHICS:style bool n n n n n ^ARENA:arena -- )
   {: p:^ style:^ even:bool id:n left:n top:n right:n bottom:n a:^ :}
   a ARENA:ALLOCATOR GROUP-BYTES ALLOC:BYTES >str {: bytes:str :}
   bottom GROUP-SIDE 1- + GROUP-SIDE / top GROUP-SIDE / ?do
      right GROUP-SIDE 1- + GROUP-SIDE / left GROUP-SIDE / ?do
         p style even id i GROUP-SIDE * j GROUP-SIDE * bytes GROUP-TILE
      loop
   loop ;
: COMBINED ( ^page ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix bool n -- )
   {: p:^ style:^ ctm:PDF-GRAPHICS:matrix even:bool id:n :} p PAGE-RASTER @ {: s:^ :}
   s false RASTER:BOUNDS {: fx:n fy:n fw:n fh:n :}
   p style ctm PEN
   s true RASTER:BOUNDS {: sx:n sy:n sw:n sh:n :}
   fw 0= fh 0= or if sx sy sx sw + sy sh +
   else sw 0= sh 0= or if fx fy fx fw + fy fh +
   else fx sx min fy sy min fx fw + sx sw + max fy fh + sy sh + max then then
   {: left:n top:n right:n bottom:n :}
   left right >= top bottom >= or if exit then
   ARENA:NEW {: a:^ :}
   [: p style even id left top right bottom a GROUP-TILES ;] [: a ARENA:RELEASE ;] finally ;
: GLYPH-ID ( ^page -- n )
   PAGE-VISIBILITY @ MATCH nullable
      none OF 0 ENDOF some OF PDF-VISIBILITY:GLYPH ENDOF ;MATCH ;
: INSIDE? ( ^page -- bool )
   PAGE-TEXT @ MATCH text-object
      closed OF false ENDOF open OF true ENDOF drawing OF true ENDOF ;MATCH ;
\ A Form drawn in a text object has text objects of its own. `forms` holds the
\ depth of each such Form's scope; the text object goes on where that ends.
: SCOPE-OPEN ( ^page -- )
   {: p:^ :} 1 p PAGE-DEPTH +!
   p PAGE-TEXT @ MATCH text-object
      closed OF ENDOF open OF ENDOF
      drawing OF construct text-object closed p PAGE-TEXT !
         p PAGE-DEPTH @ p PAGE-FORMS @ VEC:PUSH ! ENDOF
   ;MATCH ;
: SCOPE-CLOSE ( ^page -- )
   {: p:^ :} p PAGE-FORMS @ {: forms:^ :} forms VEC:COUNT {: count:n :}
   count 0<> if forms count 1- VEC:AT @ p PAGE-DEPTH @ = if
      forms count 1- VEC:RESIZE-N construct text-object open p PAGE-TEXT !
   then then
   p PAGE-CLIPPED @ p PAGE-DEPTH @ > if 0 p PAGE-CLIPPED ! then -1 p PAGE-DEPTH +! ;
: KIND ( ^PDF-GRAPHICS:element -- n )
   PDF--GRAPHICS-ELEMENT:KIND @ MATCH PDF-GRAPHICS:segment
      move OF 0 ENDOF line OF 1 ENDOF cubic OF 2 ENDOF close OF 3 ENDOF ;MATCH ;
: CORNER ( ^PDF-GRAPHICS:path n ^page -- r r )
   {: path:^ at:n p:^ :} path at PDF-GRAPHICS:ELEMENT {: e:^ :}
   p PAGE-MATRIX @ e PDF--GRAPHICS-ELEMENT:X1 @ e PDF--GRAPHICS-ELEMENT:Y1 @ PDF-GRAPHICS:POINT ;
\ Whether v to w, in either order, holds 0 to most.
: SPANS? ( r r n -- bool )
   {: v:r w:r most:n :} v w FMATH:FMIN 0.0 f<= v w FMATH:FMAX most s>f f>= and ;
\ Whether the path is an upright rectangle round the whole raster, which cuts nothing.
: COVERS? ( ^PDF-GRAPHICS:path ^page -- bool )
   {: path:^ p:^ :}
   path PDF-GRAPHICS:COUNT 5 <> if false exit then
   path 0 p CORNER path 2 p CORNER {: x0:r y0:r x1:r y1:r :}
   x0 x1 p PAGE-WIDTH @ SPANS? y0 y1 p PAGE-HEIGHT @ SPANS? and 0= if false exit then
   4 1 ?do path i PDF-GRAPHICS:ELEMENT KIND 1 <> if false unloop exit then loop
   path 4 PDF-GRAPHICS:ELEMENT KIND 3 <> if false exit then
   path 1 p CORNER path 3 p CORNER {: ax:r ay:r bx:r by:r :}
   ax x1 f= ay y0 f= and bx x0 f= and by y1 f= and
   ax x0 f= ay y1 f= and bx x1 f= and by y0 f= and or ;
\ `clipped` is the depth, from 1, of the outermost scope whose clip may cut the raster.
: CUT ( ^PDF-GRAPHICS:path ^page -- )
   {: path:^ p:^ :}
   path PDF-GRAPHICS:CLIP dup 0= if drop p PAGE-RASTER @ RASTER:PATH exit then {: clip:n :}
   p PAGE-CLIPPED @ 0= if path p COVERS? 0= if p PAGE-DEPTH @ 1+ p PAGE-CLIPPED ! then then
   p PAGE-RASTER @ clip 2 = false RASTER:CLIP ;
: PAINTED ( ^page -- ) false swap PAGE-HOLD @ HOLD-TOP ! ;
public
: PAINT ( ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n ^page -- )
   {: path:^ style:^ ctm:PDF-GRAPHICS:matrix flags:n p:^ :} p PAGE-RASTER @ {: s:^ :}
   flags 8 = if p SCOPE-OPEN s RASTER:SAVE exit then
   flags 16 = if p SCOPE-CLOSE s RASTER:RESTORE exit then
   p INSIDE? if PDF:E-STREAM-FORM throw then 0 TASK:HALT-UNWIND
   path p PATH path PDF-GRAPHICS:CLIP {: clip:n :}
   flags 1 and 0<> {: stroke:bool :}
   flags 7 and 0<> if p PAINTED then
   stroke flags 6 and 0<> and style PARTIAL? and if
      p style ctm flags 4 and 0<> 0 COMBINED
      path p CUT exit then
   flags 6 and 0<> if
      s style PDF--GRAPHICS-STYLE:FILL style PDF--GRAPHICS-STYLE:FILL-ALPHA @ COLOUR
      p flags 4 and 0<> stroke clip 0<> or 0 FILL
   then
   stroke if
      p style ctm PEN s style PDF--GRAPHICS-STYLE:STROKE style PDF--GRAPHICS-STYLE:STROKE-ALPHA @ COLOUR
      p clip 0<> 0 STROKE
   then
   path p CUT ;
private
: CURRENT ( r r ^page -- )
   {: x:r y:r p:^ :} x p PAGE-X ! y p PAGE-Y ! ;
: GLYPH-SEGMENT ( r r r r r r FONT:outline-op ^u8 -- )
   {: x0:r y0:r x1:r y1:r x2:r y2:r op:FONT:outline-op data:^ :}
   data >PAGE {: p:^ :} p PAGE-RASTER @ {: s:^ :}
   op MATCH FONT:outline-op
      move OF s x0 y0 RASTER:MOVE x0 y0 p CURRENT x0 p PAGE-START-X ! y0 p PAGE-START-Y ! ENDOF
      line OF s x0 y0 RASTER:LINE x0 y0 p CURRENT ENDOF
      quadratic OF
         p PAGE-X @ {: x:r :} p PAGE-Y @ {: y:r :}
         s x x0 x f- 2.0 f* 3.0 f/ f+ y y0 y f- 2.0 f* 3.0 f/ f+
         x1 x0 x1 f- 2.0 f* 3.0 f/ f+ y1 y0 y1 f- 2.0 f* 3.0 f/ f+
         x1 y1 RASTER:CURVE x1 y1 p CURRENT
      ENDOF
      cubic OF s x0 y0 x1 y1 x2 y2 RASTER:CURVE x2 y2 p CURRENT ENDOF
      close OF s RASTER:CLOSE p PAGE-START-X @ p PAGE-START-Y @ p CURRENT ENDOF
   ;MATCH ;
: TEXT-PARTIAL? ( ^PDF-GRAPHICS:style n -- bool )
   {: style:^ mode:n :}
   mode 1 <> style PDF--GRAPHICS-STYLE:FILL-ALPHA @ 1.0 f= 0= and
   mode 0<> style PDF--GRAPHICS-STYLE:STROKE-ALPHA @ 1.0 f= 0= and or ;
: TEXT-SOURCE ( ^RASTER:surface ^PDF-GRAPHICS:style n n n str str -- )
   {: s:^ style:^ mode:n x:n y:n bytes:str shapes:str :}
   shapes STR:LEN 0<> if 0 shapes STR:DATA GROUP-SIDE GROUP-SIDE * SPAN:MAKE SPAN:FILL then
   mode 2 = shapes STR:LEN 0<> and if s style false x y bytes shapes COMBINED-SOURCE exit then
   0 bytes STR:DATA GROUP-BYTES SPAN:MAKE SPAN:FILL
   s x y GROUP-SIDE GROUP-SIDE
   [: mode 1 <> if s style PDF--GRAPHICS-STYLE:FILL style PDF--GRAPHICS-STYLE:FILL-ALPHA @ COLOUR s false true RASTER:FILL then
      mode 0<> if s style PDF--GRAPHICS-STYLE:STROKE style PDF--GRAPHICS-STYLE:STROKE-ALPHA @ COLOUR s true RASTER:STROKE then ;]
   [: bytes x y 0 LAYER ;] RASTER:PAINT-SAMPLE
   shapes STR:LEN 0<> if
      s x y GROUP-SIDE GROUP-SIDE
      [: s 0.0 0.0 0.0 1.0 RASTER:COLOUR
         mode 1 <> if s false true RASTER:FILL then mode 0<> if s true RASTER:STROKE then ;]
      [: shapes x y SHAPE-LAYER ;] RASTER:COVERAGE
   then ;
: TEXT-GROUP ( ^page -- ^PDF-VISIBILITY:visibility )
   {: p:^ :} p PAGE-TEXT-GROUP @ MATCH nullable
      some OF ENDOF
      none OF
         p PAGE-ARENA @ {: a:^ :}
         p PAGE-RASTER @ a p PAGE-VISIBILITY @ NULLABLE:NONE <> PDF-VISIBILITY:GROUP-OPEN {: group:^ :}
         a ARENA:ALLOCATOR GROUP-BYTES ALLOC:BYTES >str p PAGE-GROUP-BYTES !
         a ARENA:ALLOCATOR GROUP-SIDE GROUP-SIDE * ALLOC:BYTES >str p PAGE-GROUP-SHAPES !
         group NULLABLE:SOME p PAGE-TEXT-GROUP ! group
      ENDOF
   ;MATCH ;
: TEXT-TILE ( ^page ^PDF-GRAPHICS:style n n n n -- )
   {: p:^ style:^ mode:n id:n x:n y:n :}
   p PAGE-RASTER @ {: s:^ :}
   p TEXT-GROUP {: group:^ :}
   p PAGE-GROUP-BYTES @ {: bytes:str :}
   style mode TEXT-PARTIAL? if p PAGE-GROUP-SHAPES @ else s" " then {: shapes:str :}
   s style mode x y bytes shapes TEXT-SOURCE
   p PAGE-WIDTH @ p PAGE-HEIGHT @ {: w:n h:n :}
   bytes shapes x y w x - GROUP-SIDE min h y - GROUP-SIDE min id group PDF-VISIBILITY:GROUP-SOURCE ;
: TEXT-KNOCKOUT ( ^page ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n n -- )
   {: p:^ style:^ ctm:PDF-GRAPHICS:matrix mode:n id:n :}
   p PAGE-RASTER @ {: s:^ :}
   mode 1 <> if s false RASTER:BOUNDS else 0 0 0 0 then {: fx:n fy:n fw:n fh:n :}
   mode 0<> if p style ctm PEN s true RASTER:BOUNDS else 0 0 0 0 then {: sx:n sy:n sw:n sh:n :}
   fw 0= fh 0= or if sx sy sx sw + sy sh +
   else sw 0= sh 0= or if fx fy fx fw + fy fh +
   else fx sx min fy sy min fx fw + sx sw + max fy fh + sy sh + max then then
   {: left:n top:n right:n bottom:n :}
   left right >= top bottom >= or if exit then
   bottom GROUP-SIDE 1- + GROUP-SIDE / top GROUP-SIDE / ?do
      right GROUP-SIDE 1- + GROUP-SIDE / left GROUP-SIDE / ?do
         p style mode id i GROUP-SIDE * j GROUP-SIDE * TEXT-TILE
      loop
   loop ;
\ The font has outlines, so a code without one shows nothing.
: GLYPH ( n r ^PDF-TEXT:text-state PDF-GRAPHICS:matrix n n ^page -- )
   {: code:n off:r g:^ m:PDF-GRAPHICS:matrix units:n id:n p:^ :} p PAINTED
   p PAGE-RASTER @ {: s:^ :} p PAGE-FONTS @ {: fonts:^ :}
   p PAGE-MATRIX @ g m off units PDF-TEXT:GLYPH-MATRIX PDF-GRAPHICS:PRODUCT
   s swap MATRIX s RASTER:PATH
   fonts g PDF--TEXT-TEXT--STATE:FONT @ code p PAGE-OUTLINE @ p BYTE-VIEW ['] GLYPH-SEGMENT PDF-FONT:GLYPH-OUTLINE
   0= if drop exit then units <> if PDF:E-SYNTAX throw then
   g PDF--TEXT-TEXT--STATE:PAINT {: style:^ :}
   fonts g PDF--TEXT-TEXT--STATE:FONT @ PDF-FONT:TYPE3? if 0 else g PDF--TEXT-TEXT--STATE:MODE @ then {: mode:n :}
   p PAGE-TEXT-MODE @ 1 = if p style g PDF--TEXT-TEXT--STATE:CTM @ mode id TEXT-KNOCKOUT s RASTER:PATH exit then
   mode 2 = style PARTIAL? and if p style g PDF--TEXT-TEXT--STATE:CTM @ false id COMBINED s RASTER:PATH exit then
   mode 1 <> if s style PDF--GRAPHICS-STYLE:FILL style PDF--GRAPHICS-STYLE:FILL-ALPHA @ COLOUR p false mode 2 = id FILL then
   mode 0<> if p style g PDF--TEXT-TEXT--STATE:CTM @ PEN s style PDF--GRAPHICS-STYLE:STROKE style PDF--GRAPHICS-STYLE:STROKE-ALPHA @ COLOUR p false id STROKE then ;
: GLYPH-EVENT ( str n r r r ^PDF-TEXT:text-state PDF-GRAPHICS:matrix n ^page [ str n r r r n -- ] -- )
   {: raw:str code:n off:r width:r step:r g:^ m:PDF-GRAPHICS:matrix units:n p:^ sink :} 0 TASK:HALT-UNWIND
   p GLYPH-ID {: id:n :}
   code off g m units id p GLYPH
   raw code off width step id sink execute ;
public
\ Borrow each already decoded glyph exactly once, after its actual paint.
\ Its ID is valid until this rendered page ends; mode 3 and space retain
\ evidence but contribute no painted pixels. The text-state is lent by the
\ enclosing show visitor. Render-only pages assign ID zero.
: SHOW-EACH ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^page [ str n r r r n -- ] -- r )
   {: raw:str g:^ m:PDF-GRAPHICS:matrix p:^ sink :}
   p PAGE-FONTS @ {: fonts:^ :} fonts g PDF--TEXT-TEXT--STATE:FONT @ PDF-FONT:TYPE3? if 0 else g PDF--TEXT-TEXT--STATE:MODE @ then {: mode:n :}
   mode 3 = if fonts g PDF--TEXT-TEXT--STATE:FONT @ PDF-FONT:ADVANCE-FACE raw g fonts [: p GLYPH-ID sink execute ;] PDF-FONT:GLYPHS-EACH exit then
   mode 0< mode 2 > or if PDF:E-STREAM-FORM throw then
   g PDF--TEXT-TEXT--STATE:PAINT {: style:^ :}
   p INSIDE? if
      g PDF--TEXT-TEXT--STATE:KNOCKOUT @
      g PDF--TEXT-TEXT--STATE:EXT-STATES @ style PARTIAL? or and if 1 else 2 then {: current:n :}
      p PAGE-TEXT-MODE @ dup 0<> swap current <> and if PDF:E-STREAM-FORM throw then
      current p PAGE-TEXT-MODE !
   else g PDF--TEXT-TEXT--STATE:KNOCKOUT @ style mode TEXT-PARTIAL? and if PDF:E-STREAM-FORM throw then then
   fonts g PDF--TEXT-TEXT--STATE:FONT @ PDF-FONT:UNITS 0= if drop PDF:E-STREAM-FORM throw then {: units:n :}
   raw g fonts [: g m units p sink GLYPH-EVENT ;] PDF-FONT:GLYPHS-EACH ;
: SHOW ( str ^PDF-TEXT:text-state PDF-GRAPHICS:matrix ^page -- r )
   [: 2drop 2drop 2drop ;] SHOW-EACH ;
: CHECK ( str -- )
   {: op:str :}
   op PDF-GRAPHICS:ARITY 0 >= if exit then
   op s" d" STR:= if exit then
   op s" q" STR:= op s" Q" STR:= or op s" cm" STR:= or op s" BT" STR:= or op s" ET" STR:= or
   op s" gs" STR:= or op s" Tf" STR:= or op s" Tc" STR:= or op s" Tw" STR:= or op s" Tz" STR:= or
   op s" TL" STR:= or op s" Ts" STR:= or op s" Tr" STR:= or op s" Tm" STR:= or
   op s" Td" STR:= or op s" TD" STR:= or op s" T*" STR:= or op s" Tj" STR:= or op s" TJ" STR:= or
   op s" '" STR:= or op S\" \"" STR:= or op s" Do" STR:= or op s" BMC" STR:= or
   op s" BDC" STR:= or op s" EMC" STR:= or op s" MP" STR:= or op s" DP" STR:= or
   0= if PDF:E-STREAM-FORM throw then ;
private
\ The text-object boundary owns the sparse knockout source; ordinary
\ graphics paint never observes or overwrites unfinished group pixels. What a
\ Do in a text object draws lies over the text before it, so that is painted.
: GROUP-DONE ( ^page -- )
   {: p:^ :} p PAGE-TEXT-MODE @ 1 = if p PAGE-TEXT-GROUP @ MATCH nullable
      none OF ENDOF some OF p PAGE-VISIBILITY @ PDF-VISIBILITY:GROUP-END ENDOF
   ;MATCH then 0 p PAGE-TEXT-MODE ! ;
public
: OPERATOR ( str ^page -- )
   {: op:str p:^ :}
   op s" BT" STR:= if p INSIDE? if PDF:E-SYNTAX throw then
      construct text-object open p PAGE-TEXT ! exit then
   op s" ET" STR:= if p INSIDE? 0= if PDF:E-SYNTAX throw then
      p GROUP-DONE construct text-object closed p PAGE-TEXT ! exit then
   p INSIDE? if
      op s" Do" STR:= if p GROUP-DONE construct text-object drawing p PAGE-TEXT ! exit then
      construct text-object open p PAGE-TEXT !
   then op CHECK ;
private
public
: CHECK-ANNOTATIONS ( ^PDF:index ^PDF:page ^ARENA:arena -- ) PDF-TEXT:CHECK-ANNOTATIONS ;
private
: PAGE-BOX ( ^PDF:index ^PDF:page ^ARENA:arena -- PDF-GRAPHICS:matrix r r )
   {: ix:^ p:^ a:^ :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   ix p c PDF-GRAPHICS:PAGE-MATRIX ;
: FINITE-MATRIX? ( PDF-GRAPHICS:matrix -- bool )
   PDF--GRAPHICS-MATRIX:UNMAKE {: a:r b:r c:r d:r e:r f:r :}
   a FMATH:FINITE? b FMATH:FINITE? and c FMATH:FINITE? and d FMATH:FINITE? and e FMATH:FINITE? and f FMATH:FINITE? and ;
: OPEN-IN ( ^PDF:index ^PDF-FONT:fonts PDF-GRAPHICS:matrix n n ^ARENA:arena -- ^page )
   {: ix:^ fonts:^ m:PDF-GRAPHICS:matrix w:n h:n a:^ :}
   m FINITE-MATRIX? 0= if PDF:E-SYNTAX throw then
   w h a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   a ARENA:ALLOCATOR [type] page ALLOC:NEW {: render:^ :}
   ix render PAGE-INDEX ! s render PAGE-RASTER ! a FONT:OUTLINE render PAGE-OUTLINE !
   a ARENA:ALLOCATOR [type] hold ALLOC:NEW render PAGE-HOLD !
   construct hold-state new render PAGE-HOLD @ HOLD-STATE ! NULLABLE:NONE render PAGE-HOLD @ HOLD-ARENA !
   a render PAGE-ARENA ! construct text-object closed render PAGE-TEXT !
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW render PAGE-FORMS !
   w render PAGE-WIDTH ! h render PAGE-HEIGHT !
   fonts render PAGE-FONTS ! m render PAGE-MATRIX ! render ;
public
\ Create an opaque raster at the requested longest side, preserving crop,
\ rotation and UserUnit. Shared document fonts are borrowed.
: OPEN ( ^PDF:index ^PDF:page ^PDF-FONT:fonts n ^ARENA:arena -- ^page )
   {: ix:^ p:^ fonts:^ maximum:n a:^ :}
   maximum 0 <= if PDF:E-SYNTAX throw then
   ix p a PAGE-BOX {: m:PDF-GRAPHICS:matrix w:r h:r :}
   maximum s>f w h FMATH:FMAX f/ {: scale:r :}
   ix fonts scale 0.0 0.0 scale 0.0 0.0 PDF--GRAPHICS-MATRIX:MAKE m PDF-GRAPHICS:PRODUCT
   w scale f* FMATH:FROUND 1 max h scale f* FMATH:FROUND 1 max a OPEN-IN ;
\ Render only the requested device-pixel region at independent x/y scale
\ factors (pixels per PDF point). No full-page raster or crop copy exists.
: OPEN-REGION ( ^PDF:index ^PDF:page ^PDF-FONT:fonts r r n n n n ^ARENA:arena -- ^page )
   {: ix:^ p:^ fonts:^ sx:r sy:r x:n y:n w:n h:n a:^ :}
   sx FMATH:FINITE? sy FMATH:FINITE? and sx 0.0 f> and sy 0.0 f> and
   x 0 >= and y 0 >= and w 0 > and h 0 > and 0= if PDF:E-SYNTAX throw then
   ix p a PAGE-BOX {: m:PDF-GRAPHICS:matrix pw:r ph:r :}
   pw sx f* x s>f f- w s>f FMATH:FMIN FMATH:FCEIL {: rw:n :}
   ph sy f* y s>f f- h s>f FMATH:FMIN FMATH:FCEIL {: rh:n :}
   rw 0 <= rh 0 <= or if PDF:E-SYNTAX throw then
   ix fonts sx 0.0 0.0 sy x s>f fnegate y s>f fnegate PDF--GRAPHICS-MATRIX:MAKE m PDF-GRAPHICS:PRODUCT
   rw rh a OPEN-IN ;
: OPEN-VISIBLE ( ^PDF:index ^PDF:page ^PDF-FONT:fonts n ^ARENA:arena -- ^page )
   {: ix:^ p:^ fonts:^ maximum:n a:^ :} ix p fonts maximum a OPEN {: render:^ :}
   render PAGE-RASTER @ a PDF-VISIBILITY:OPEN NULLABLE:SOME render PAGE-VISIBILITY ! render ;
: SURFACE ( ^page -- ^RASTER:surface ) PAGE-RASTER @ ;
: VISIBLE? ( ^page n -- bool )
   {: p:^ id:n :} p PAGE-VISIBILITY @ MATCH nullable
      none OF PDF:E-STREAM-FORM throw ENDOF some OF id PDF-VISIBILITY:VISIBLE? ENDOF ;MATCH ;
private
: TILE ( str n n n n PDF-GRAPHICS:matrix r ^page -- )
   {: bytes:str x:n y:n w:n h:n m:PDF-GRAPHICS:matrix alpha:r p:^ :} p PAGE-RASTER @ {: s:^ :}
   s m x s>f y s>f PDF-GRAPHICS:MOVE MATRIX
   p PAGE-VISIBILITY @ MATCH nullable none OF ENDOF some OF drop
      s RASTER:PATH s 0.0 0.0 w s>f h s>f RASTER:RECT ENDOF ;MATCH
   p false 0 false [: s bytes w h w 4 * alpha RASTER:BLIT-ALPHA ;] TRACK ;
\ An image mask's samples take their colour from the style.
: COLOUR= ( PDF-GRAPHICS:colour PDF-GRAPHICS:colour -- bool )
   PDF--GRAPHICS-COLOUR:UNMAKE {: n:n a:r b:r c:r d:r :} PDF--GRAPHICS-COLOUR:UNMAKE {: m:n e:r f:r g:r h:r :}
   n m = a e f= and b f f= and c g f= and d h f= and ;
: MATRIX= ( PDF-GRAPHICS:matrix PDF-GRAPHICS:matrix -- bool )
   PDF--GRAPHICS-MATRIX:UNMAKE {: a:r b:r c:r d:r e:r f:r :}
   PDF--GRAPHICS-MATRIX:UNMAKE {: g:r h:r i:r j:r k:r l:r :}
   a g f= b h f= and c i f= and d j f= and e k f= and f l f= and ;
: REF= ( PDF:reference PDF:reference -- bool )
   PDF-REFERENCE:UNMAKE {: a:n ag:n :} PDF-REFERENCE:UNMAKE {: b:n bg:n :} a b = ag bg = and ;
: SMALL? ( PDF-TEXT:image ^page -- bool )
   {: image:PDF-TEXT:image p:^ :}
   image PDF--TEXT-IMAGE:UNMAKE {: ref:PDF:reference dict:str w:n h:n mask:bool :}
   h p PAGE-WIDTH @ p PAGE-HEIGHT @ * w / <= ;
\ Whether what is known of the image drawn last is this one's too.
: AGAIN? ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style ^page -- bool )
   {: image:PDF-TEXT:image m:PDF-GRAPHICS:matrix style:^ p:^ :} p PAGE-HOLD @ {: h:^ :}
   h HOLD-STATE @ MATCH hold-state new OF false exit ENDOF met OF ENDOF held OF ENDOF ;MATCH
   image PDF--TEXT-IMAGE:UNMAKE {: ref:PDF:reference dict:str iw:n ih:n mask:bool :}
   ref h HOLD-REF @ REF= 0= if false exit then
   mask if style PDF--GRAPHICS-STYLE:FILL @ h HOLD-FILL @ COLOUR= 0= if false exit then then
   image p SMALL? if true exit then m h HOLD-MATRIX @ MATRIX= ;
: SOLID? ( PDF-TEXT:image ^page -- bool )
   {: image:PDF-TEXT:image p:^ :}
   image PDF--TEXT-IMAGE:UNMAKE {: ref:PDF:reference dict:str w:n h:n mask:bool :}
   mask if false exit then p PAGE-HOLD @ HOLD-CURSOR {: c:^ :}
   p PAGE-INDEX @ dict s" /SMask" c PDF:MEMBER STR:LEN 0= p PAGE-INDEX @ dict s" /Mask" c PDF:MEMBER STR:LEN 0= and ;
\ Whether what is painted now stays as it is: no clip cuts it and no alpha mixes it in.
: WHOLE? ( ^PDF-GRAPHICS:style ^page -- bool )
   {: style:^ p:^ :} p PAGE-CLIPPED @ 0= style PDF--GRAPHICS-STYLE:FILL-ALPHA @ 1.0 f= and ;
\ Whether the image lies on the raster as it would be painted: whole samples of it
\ cover whole pixels, and it was painted whole.
: SHOWN? ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style ^page -- bool )
   {: image:PDF-TEXT:image m:PDF-GRAPHICS:matrix style:^ p:^ :} p PAGE-HOLD @ {: h:^ :}
   h HOLD-TOP @ style p WHOLE? and 0= if false exit then
   m h HOLD-MATRIX @ MATRIX= if image p SOLID? else false then ;
: FORGET ( ^hold -- )
   {: h:^ :} h HOLD-ARENA @ MATCH nullable none OF ENDOF some OF ARENA:RELEASE ENDOF ;MATCH
   NULLABLE:NONE h HOLD-ARENA ! construct hold-state new h HOLD-STATE ! ;
: PIECE+ ( str n n n n ^hold -- )
   {: bytes:str x:n y:n w:n h:n k:^ :} k HOLD-SAMPLES @ {: all:^ :}
   all VEC:COUNT x y w h PIECE-MAKE k HOLD-PIECES @ VEC:PUSH ! bytes all VEC:APPEND ;
: ONTO ( str n n n n ^RASTER:surface PDF-GRAPHICS:matrix -- )
   {: bytes:str x:n y:n w:n h:n s:^ m:PDF-GRAPHICS:matrix :}
   s m x s>f y s>f PDF-GRAPHICS:MOVE MATRIX s bytes w h w 4 * RASTER:BLIT ;
\ The pixels of the w by h rectangle at x y on the raster that the image falls on, as one piece.
: PLACED ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:colour ^page n n n n ^ARENA:arena -- )
   {: image:PDF-TEXT:image m:PDF-GRAPHICS:matrix fill:^ p:^ x:n y:n w:n h:n a:^ :}
   PDF-GRAPHICS:IDENTITY x negate s>f y negate s>f PDF-GRAPHICS:MOVE m PDF-GRAPHICS:PRODUCT {: at:PDF-GRAPHICS:matrix :}
   w h a RASTER:OPEN {: s:^ :}
   p PAGE-INDEX @ image fill [: s at ONTO ;] PDF-IMAGE:TILES
   s RASTER:PIXELS drop 2drop x y w h p PAGE-HOLD @ PIECE+ ;
: PLACE ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:colour ^page -- )
   {: image:PDF-TEXT:image m:PDF-GRAPHICS:matrix fill:^ p:^ :}
   image PDF--TEXT-IMAGE:UNMAKE {: ref:PDF:reference dict:str iw:n ih:n mask:bool :} p PAGE-RASTER @ {: s:^ :}
   s m MATRIX s RASTER:PATH s 0.0 0.0 iw s>f ih s>f RASTER:RECT s false RASTER:BOUNDS s RASTER:PATH
   {: x:n y:n w:n h:n :} w 0= h 0= or if exit then ARENA:NEW {: a:^ :}
   [: image m fill p x y w h a PLACED ;] [: a ARENA:RELEASE ;] finally ;
: KEEP ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style ^page -- )
   {: image:PDF-TEXT:image m:PDF-GRAPHICS:matrix style:^ p:^ :} p PAGE-HOLD @ {: k:^ :}
   p PAGE-ARENA @ ARENA:NEW-IN {: a:^ :} a NULLABLE:SOME k HOLD-ARENA !
   a ARENA:ALLOCATOR {: al:^ :} al VEC:NEW-BYTES k HOLD-SAMPLES ! al 0 [type] piece VEC:NEW k HOLD-PIECES !
   style PDF--GRAPHICS-STYLE:FILL {: fill:^ :}
   image p SMALL? if p PAGE-INDEX @ image fill [: k PIECE+ ;] PDF-IMAGE:TILES else image m fill p PLACE then
   construct hold-state held k HOLD-STATE ! ;
: REPAINT ( PDF-TEXT:image PDF-GRAPHICS:matrix r ^page -- )
   {: image:PDF-TEXT:image m:PDF-GRAPHICS:matrix alpha:r p:^ :} p PAGE-HOLD @ {: k:^ :}
   image p SMALL? if m else PDF-GRAPHICS:IDENTITY then {: at:PDF-GRAPHICS:matrix :}
   k HOLD-PIECES @ {: pieces:^ :}
   pieces VEC:COUNT 0 ?do 0 TASK:HALT-UNWIND pieces i VEC:AT @ PIECE-UNMAKE {: from:n x:n y:n w:n h:n :}
      k HOLD-SAMPLES @ VEC:BYTES from w h * 4 * STR:SLICE x y w h at alpha p TILE loop ;
: DECODED ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style ^page -- )
   {: image:PDF-TEXT:image m:PDF-GRAPHICS:matrix style:^ p:^ :}
   p PAGE-INDEX @ image style PDF--GRAPHICS-STYLE:FILL [: m style PDF--GRAPHICS-STYLE:FILL-ALPHA @ p TILE ;] PDF-IMAGE:TILES ;
public
: IMAGE ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style ^page -- )
   {: image:PDF-TEXT:image ctm:PDF-GRAPHICS:matrix style:^ p:^ :}
   image PDF--TEXT-IMAGE:UNMAKE {: ref:PDF:reference dict:str w:n h:n mask:bool :}
   p PAGE-MATRIX @ ctm PDF-GRAPHICS:PRODUCT
   1.0 w s>f f/ 0.0 0.0 -1.0 h s>f f/ 0.0 1.0 PDF--GRAPHICS-MATRIX:MAKE PDF-GRAPHICS:PRODUCT {: m:PDF-GRAPHICS:matrix :}
   p PAGE-HOLD @ {: k:^ :}
   image m style p AGAIN? if
      image m style p SHOWN? if exit then
      k HOLD-STATE @ MATCH hold-state
         new OF ENDOF met OF image m style p KEEP ENDOF held OF ENDOF ;MATCH
      image m style PDF--GRAPHICS-STYLE:FILL-ALPHA @ p REPAINT
   else
      k FORGET image m style p DECODED
      ref k HOLD-REF ! style PDF--GRAPHICS-STYLE:FILL @ k HOLD-FILL ! construct hold-state met k HOLD-STATE !
   then m k HOLD-MATRIX ! style p WHOLE? k HOLD-TOP ! ;
\ Convenience for render-only callers; a text reader may compose the same
\ SHOW and PAINT visitors with its own glyph evidence in one interpretation.
: RENDER ( ^PDF:index ^PDF:page ^PDF-FONT:fonts ^page -- ^RASTER:surface )
   {: ix:^ p:^ fonts:^ render:^ :}
   ix p [: fonts PDF-FONT:RESOLVE ;] [: render SHOW ;] [: render PAINT ;] [: render IMAGE ;]
   [: render OPERATOR ;] PDF-TEXT:PAGE-VISIT-PAINTED render PAGE-RASTER @ dup RASTER:CHECK ;
: PAGE ( ^PDF:index ^PDF:page ^PDF-FONT:fonts n ^ARENA:arena -- ^RASTER:surface )
   {: ix:^ p:^ fonts:^ maximum:n a:^ :} ix p fonts ix p fonts maximum a OPEN RENDER ;
;package
