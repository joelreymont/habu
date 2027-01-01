\ Generated exact pixel rectangles, clipping and lossless page bytes.
require src/lib/raster.f
require src/lib/webp.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/test/assert.f
require src/lib/string.f

package RASTER-TEST
private
HB-TARGET-WINDOWS? 0= [if]
TYPED-VARIABLE CONFIG PROP:config
: BYTE-R ( n -- r ) s>f 255.0 f/ ;
: INSIDE? ( n n n n n n -- bool )
   {: x:n y:n left:n top:n right:n bottom:n :} x left >= x right < and y top >= and y bottom < and ;
: EXPECTED ( n n n n n n n n n -- n n n )
   {: x:n y:n left:n top:n right:n bottom:n r:n g:n b:n :}
   x y left top right bottom INSIDE? if r g b else 255 255 255 then ;
: RECT-CASE ( ^ARENA:arena -- bool )
   {: a:^ :} 8 40 PROP:BETWEEN {: w:n :} 8 40 PROP:BETWEEN {: h:n :}
   0 w 2 - PROP:BETWEEN {: left:n :} 0 h 2 - PROP:BETWEEN {: top:n :}
   left 1+ w PROP:BETWEEN {: right:n :} top 1+ h PROP:BETWEEN {: bottom:n :}
   0 255 PROP:BETWEEN {: r:n :} 0 255 PROP:BETWEEN {: g:n :} 0 255 PROP:BETWEEN {: b:n :}
   w h a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s RASTER:SAVE s left s>f top s>f right left - s>f bottom top - s>f RASTER:RECT
   s false false RASTER:CLIP
   s r BYTE-R g BYTE-R b BYTE-R 1.0 RASTER:COLOUR
   s 0.0 0.0 w s>f h s>f RASTER:RECT s false false RASTER:FILL s RASTER:RESTORE
   s RASTER:PIXELS {: pixels:str ww:n hh:n stride:n :} ww w <> hh h <> or if false exit then
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: decoded:^ :}
   s [: decoded WEBP:DECODE-RGB 2drop ;] RASTER:OPAQUE-WEBP
   decoded VEC:COUNT w h * 3 * <> if false exit then
   h 0 ?do
      w 0 ?do
         i j left top right bottom r g b EXPECTED {: er:n eg:n eb:n :}
         pixels STR:DATA j stride * + i 4 * + {: p:^ :}
         p c@ eb = p 1+ c@ eg = and p 2 + c@ er = and p 3 + c@ 255 = and 0= if false unloop unloop exit then
         decoded VEC:BYTES STR:DATA j w * i + 3 * + {: q:^ :}
         q c@ er = q 1+ c@ eg = and q 2 + c@ eb = and 0= if false unloop unloop exit then
      loop
   loop true ;
: RECT? ( -- bool ) ARENA:NEW {: a:^ :} [: a RECT-CASE ;] [: a ARENA:RELEASE ;] finally ;
: PIX ( ^RASTER:surface n n -- n n n n )
   {: s:^ x:n y:n :} s RASTER:PIXELS {: pix:str w:n h:n stride:n :}
   pix STR:DATA y stride * + x 4 * + {: p:^ :} p 2 + c@ p 1+ c@ p c@ p 3 + c@ ;
: BLACK? ( ^RASTER:surface n n -- bool )
   PIX {: r:n g:n b:n a:n :} r 0= g 0= and b 0= and a 255 = and ;
: WHITE? ( ^RASTER:surface n n -- bool )
   PIX {: r:n g:n b:n a:n :} r 255 = g 255 = and b 255 = and a 255 = and ;
: PAINT-CASES ( ^ARENA:arena -- )
   {: a:^ :} 16 16 a RASTER:OPEN {: s:^ :}
   s 1.0 1.0 1.0 1.0 RASTER:CLEAR s 0.0 0.0 0.0 1.0 RASTER:COLOUR
   s 2.0 2.0 12.0 12.0 RASTER:RECT s 5.0 5.0 6.0 6.0 RASTER:RECT
   s true false RASTER:FILL
   s 3 3 BLACK? TTRUE s 6 6 WHITE? TTRUE s 0 0 WHITE? TTRUE
   s 1.0 1.0 1.0 1.0 RASTER:CLEAR s 0.0 0.0 0.0 1.0 RASTER:COLOUR
   s 1.0 0 0 10.0 RASTER:PEN s 2.5 2.0 RASTER:MOVE s 2.5 8.0 RASTER:LINE s false RASTER:STROKE
   s 2 4 BLACK? TTRUE s 1 4 WHITE? TTRUE s 3 4 WHITE? TTRUE
   s 1.0 1.0 1.0 1.0 RASTER:CLEAR s 0.0 0.0 0.0 0.5 RASTER:COLOUR
   s 2.0 2.0 8.0 8.0 RASTER:RECT s false false RASTER:FILL
   s 4 4 PIX {: r:n g:n b:n alpha:n :}
   r g = g b = and r 127 >= r 128 <= and and alpha 255 = and TTRUE
   s 0 0 WHITE? TTRUE
   s 1.0 1.0 1.0 1.0 RASTER:CLEAR s 0.0 0.0 0.0 1.0 RASTER:COLOUR
   s 2.0 8.0 RASTER:MOVE s 2.0 0.0 14.0 0.0 14.0 8.0 RASTER:CURVE
   s 14.0 14.0 RASTER:LINE s 2.0 14.0 RASTER:LINE s RASTER:CLOSE s false false RASTER:FILL
   s 8 7 BLACK? TTRUE s 0 0 WHITE? TTRUE s 8 15 WHITE? TTRUE ;
: MASK-CHECK ( str n n n n n -- )
   {: bytes:str x:n y:n w:n h:n stride:n :}
   x 7 = y 8 = and w 4 = and h 3 = and TTRUE
   h 0 ?do w 0 ?do
      bytes STR:DATA j stride * + i + c@
      j 0= if 0 else i 0= if 0 else 255 then then = TTRUE
   loop loop ;
: COVERAGE-CASE ( ^ARENA:arena -- )
   {: a:^ :} 64 64 a RASTER:OPEN {: s:^ :}
   s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s 7.0 8.0 4.0 3.0 RASTER:RECT s false false RASTER:CLIP
   s 0.0 0.0 0.0 1.0 RASTER:COLOUR
   s 8.0 9.0 3.0 2.0 RASTER:RECT
   s 6 7 6 5 [: s false false RASTER:FILL ;] ['] MASK-CHECK RASTER:COVERAGE
   s 9 10 WHITE? TTRUE
   s false false RASTER:FILL s 9 10 BLACK? TTRUE s 7 10 WHITE? TTRUE ;
: RUN ( -- )
   100 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: RECT? ;] PROP:CHECK TTRUE
   ARENA:NEW {: a:^ :} [: a PAINT-CASES a COVERAGE-CASE ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
[then]
;package
