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
   then then -1 p PAGE-DEPTH +! ;
public
: PAINT ( ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n ^page -- )
   {: path:^ style:^ ctm:PDF-GRAPHICS:matrix flags:n p:^ :} p PAGE-RASTER @ {: s:^ :}
   flags 8 = if p SCOPE-OPEN s RASTER:SAVE exit then
   flags 16 = if p SCOPE-CLOSE s RASTER:RESTORE exit then
   p INSIDE? if PDF:E-STREAM-FORM throw then 0 TASK:HALT-UNWIND
   path p PATH path PDF-GRAPHICS:CLIP {: clip:n :}
   flags 1 and 0<> {: stroke:bool :}
   stroke flags 6 and 0<> and style PARTIAL? and if
      p style ctm flags 4 and 0<> 0 COMBINED
      clip 0<> if s clip 2 = false RASTER:CLIP else s RASTER:PATH then exit then
   flags 6 and 0<> if
      s style PDF--GRAPHICS-STYLE:FILL style PDF--GRAPHICS-STYLE:FILL-ALPHA @ COLOUR
      p flags 4 and 0<> stroke clip 0<> or 0 FILL
   then
   stroke if
      p style ctm PEN s style PDF--GRAPHICS-STYLE:STROKE style PDF--GRAPHICS-STYLE:STROKE-ALPHA @ COLOUR
      p clip 0<> 0 STROKE
   then
   clip 0<> if s clip 2 = false RASTER:CLIP else s RASTER:PATH then ;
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
   {: code:n off:r g:^ m:PDF-GRAPHICS:matrix units:n id:n p:^ :}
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
\ The renderer has no annotation appearance engine. Accept only annotation
\ states that provably add no screen paint (PDF 1.7 §8.4); never silently
\ discard a visible widget, markup or appearance stream.
STRUCTURE annotation OPAQUE DERIVE addr
   FIELD subtype str
   FIELD flags str
   FIELD rect str
   FIELD appearance str
   FIELD border str
   FIELD style str
   FIELD colour str
;STRUCTURE
: ANNOTATION-RESET ( ^annotation -- )
   {: p:^ :} s" " p ANNOTATION-SUBTYPE ! s" " p ANNOTATION-FLAGS ! s" " p ANNOTATION-RECT !
   s" " p ANNOTATION-APPEARANCE ! s" " p ANNOTATION-BORDER ! s" " p ANNOTATION-STYLE ! s" " p ANNOTATION-COLOUR ! ;
: ANNOTATION! ( str ^str -- )
   {: value:str slot:^ :} slot @ STR:LEN 0<> if PDF:E-SYNTAX throw then value slot ! ;
: ANNOTATION-FIELD ( str str ^annotation -- )
   {: key:str value:str p:^ :}
   key s" /Subtype" PDF:NAME= if value p ANNOTATION-SUBTYPE ANNOTATION! exit then
   key s" /F" PDF:NAME= if value p ANNOTATION-FLAGS ANNOTATION! exit then
   key s" /Rect" PDF:NAME= if value p ANNOTATION-RECT ANNOTATION! exit then
   key s" /AP" PDF:NAME= if value p ANNOTATION-APPEARANCE ANNOTATION! exit then
   key s" /Border" PDF:NAME= if value p ANNOTATION-BORDER ANNOTATION! exit then
   key s" /BS" PDF:NAME= if value p ANNOTATION-STYLE ANNOTATION! exit then
   key s" /C" PDF:NAME= if value p ANNOTATION-COLOUR ANNOTATION! then ;
: ANNOTATION-VALUE ( ^PDF:index str ^CURSOR:cursor -- str )
   {: ix:^ raw:str c:^ :} raw STR:LEN 0= raw s" null" STR:= or if s" " exit then
   ix raw c PDF:RESOLVE c PDF:VALUE dup s" null" STR:= if drop s" " then ;
\ The next element of an array, a number.
: FINITE-REAL ( ^PDF:index ^CURSOR:cursor -- r )
   PDF:ELEMENT PDF:REAL dup FMATH:FINITE? 0= if PDF:E-SYNTAX throw then ;
: ANNOTATION-RECT-CHECK ( ^PDF:index str ^CURSOR:cursor -- )
   {: ix:^ raw:str c:^ :} raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   4 0 ?do ix c FINITE-REAL drop loop c PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then ;
: ZERO-BORDER? ( ^PDF:index ^annotation ^CURSOR:cursor -- bool )
   {: ix:^ p:^ c:^ :}
   ix p ANNOTATION-COLOUR @ c ANNOTATION-VALUE {: colour:str :}
   colour STR:LEN 0<> if colour c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
      ix c PDF:ELEMENT s" ]" STR:= if true exit then then
   ix p ANNOTATION-STYLE @ c ANNOTATION-VALUE {: style:str :}
   style STR:LEN 0<> if
      ix ix style s" /W" c PDF:MEMBER c ANNOTATION-VALUE
      dup STR:LEN 0= if drop false exit then PDF:REAL
      dup FMATH:FINITE? 0= over 0.0 f< or if PDF:E-SYNTAX throw then 0.0 f= exit
   then
   ix p ANNOTATION-BORDER @ c ANNOTATION-VALUE {: border:str :}
   border STR:LEN 0= if false exit then border c CURSOR:INIT
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   2 0 ?do ix c FINITE-REAL 0.0 f< if PDF:E-SYNTAX throw then loop
   ix c FINITE-REAL dup 0.0 f< if PDF:E-SYNTAX throw then 0.0 f= {: zero:bool :}
   c PDF:TOKEN drop s" ]" STR:= zero and ;
: ANNOTATION-CHECK ( ^PDF:index str ^annotation ^CURSOR:cursor -- )
   {: ix:^ raw:str p:^ c:^ :} p ANNOTATION-RESET
   ix raw c PDF:RESOLVE c [: p ANNOTATION-FIELD ;] PDF:DICT-EACH
   ix ix p ANNOTATION-RECT @ c ANNOTATION-VALUE c ANNOTATION-RECT-CHECK
   ix p ANNOTATION-SUBTYPE @ c ANNOTATION-VALUE {: subtype:str :}
   subtype STR:LEN 1 <= if PDF:E-SYNTAX throw then subtype STR:DATA c@ 47 <> if PDF:E-SYNTAX throw then
   ix p ANNOTATION-FLAGS @ c ANNOTATION-VALUE dup STR:LEN 0= if drop 0 else PDF:UNSIGNED then {: flags:n :}
   flags 2 and 0<> if exit then
   flags 32 and 0<> if
      flags 256 and 0<> if PDF:E-STREAM-FORM throw then exit then
   \ Invisible alone is not sufficient; ToggleNoView can depend on interaction.
   subtype s" /Link" PDF:NAME= 0= if PDF:E-STREAM-FORM throw then
   ix p ANNOTATION-APPEARANCE @ c ANNOTATION-VALUE STR:LEN 0<> if PDF:E-STREAM-FORM throw then
   ix p c ZERO-BORDER? 0= if PDF:E-STREAM-FORM throw then ;
: ANNOTATIONS-IN ( ^PDF:index ^PDF:page ^CURSOR:cursor ^ARENA:arena -- )
   {: ix:^ p:^ c:^ a:^ :}
   ix p PDF-PAGE:REF @ c PDF:OBJECT c PDF:VALUE {: dict:str :}
   ix dict s" /Annots" c PDF:MEMBER {: raw:str :}
   raw STR:LEN 0= raw s" null" STR:= or if exit then
   ix raw c PDF:RESOLVE
   c PDF:TOKEN drop {: first:str :} first s" null" STR:= if exit then
   first s" [" STR:= 0= if PDF:E-SYNTAX throw then
   a ARENA:ALLOCATOR {: al:^ :}
   al [type] CURSOR:cursor ALLOC:NEW {: value:^ :}
   al [type] annotation ALLOC:NEW {: record:^ :}
   begin 0 TASK:HALT-UNWIND ix c PDF:ELEMENT {: entry:str :}
      entry s" ]" STR:= 0= while ix entry record value ANNOTATION-CHECK
   repeat ;
public
: CHECK-ANNOTATIONS ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW a ANNOTATIONS-IN ;
private
: PAGE-BOX ( ^PDF:index ^PDF:page ^ARENA:arena -- PDF-GRAPHICS:matrix r r )
   {: ix:^ p:^ a:^ :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   ix p c a ANNOTATIONS-IN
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
public
: IMAGE ( PDF-TEXT:image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style ^page -- )
   {: image:PDF-TEXT:image ctm:PDF-GRAPHICS:matrix style:^ p:^ :}
   image PDF--TEXT-IMAGE:UNMAKE {: ref:PDF:reference dict:str w:n h:n mask:bool :}
   p PAGE-MATRIX @ ctm PDF-GRAPHICS:PRODUCT
   1.0 w s>f f/ 0.0 0.0 -1.0 h s>f f/ 0.0 1.0 PDF--GRAPHICS-MATRIX:MAKE PDF-GRAPHICS:PRODUCT {: m:PDF-GRAPHICS:matrix :}
   p PAGE-RASTER @ {: s:^ :}
   p PAGE-INDEX @ image style PDF--GRAPHICS-STYLE:FILL [: m style PDF--GRAPHICS-STYLE:FILL-ALPHA @ p TILE ;] PDF-IMAGE:TILES ;
\ Convenience for render-only callers; a text reader may compose the same
\ SHOW and PAINT visitors with its own glyph evidence in one interpretation.
: RENDER ( ^PDF:index ^PDF:page ^PDF-FONT:fonts ^page -- ^RASTER:surface )
   {: ix:^ p:^ fonts:^ render:^ :}
   ix p [: fonts PDF-FONT:RESOLVE ;] [: render SHOW ;] [: render PAINT ;] [: render IMAGE ;]
   [: render OPERATOR ;] PDF-TEXT:PAGE-VISIT-PAINTED render PAGE-RASTER @ dup RASTER:CHECK ;
: PAGE ( ^PDF:index ^PDF:page ^PDF-FONT:fonts n ^ARENA:arena -- ^RASTER:surface )
   {: ix:^ p:^ fonts:^ maximum:n a:^ :} ix p fonts ix p fonts maximum a OPEN RENDER ;
;package
