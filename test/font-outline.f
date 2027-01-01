\ Native glyph contour events, independent of SVG text and rasterisation.
require src/lib/font.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/fs.f
require src/lib/fmath.f
require src/lib/test/assert.f

package FONT-OUTLINE-TEST
private
HB-TARGET-WINDOWS? 0= [if]
STRUCTURE bounds OPAQUE DERIVE addr
   FIELD xmin r
   FIELD ymin r
   FIELD xmax r
   FIELD ymax r
   FIELD x r
   FIELD y r
   FIELD seen n
   FIELD curves n
   FIELD opened bool
;STRUCTURE
: RESET ( ^bounds -- )
   {: b:^ :} 0 b BOUNDS-SEEN ! 0 b BOUNDS-CURVES ! false b BOUNDS-OPENED ! ;
: POINT ( r r ^bounds -- )
   {: x:r y:r b:^ :}
   b BOUNDS-SEEN @ 0= if
      x b BOUNDS-XMIN ! x b BOUNDS-XMAX ! y b BOUNDS-YMIN ! y b BOUNDS-YMAX !
   else x b BOUNDS-XMIN @ FMATH:FMIN b BOUNDS-XMIN !
      x b BOUNDS-XMAX @ FMATH:FMAX b BOUNDS-XMAX !
      y b BOUNDS-YMIN @ FMATH:FMIN b BOUNDS-YMIN !
      y b BOUNDS-YMAX @ FMATH:FMAX b BOUNDS-YMAX !
   then 1 b BOUNDS-SEEN +! ;
: QUAD ( r r r r ^bounds -- )
   {: x0:r y0:r x1:r y1:r b:^ :}
   64 1+ 1 ?do i s>f 64.0 f/ {: t:r :} 1.0 t f- {: u:r :}
      b BOUNDS-X @ u u f* f* x0 2.0 u f* t f* f* f+ x1 t t f* f* f+
      b BOUNDS-Y @ u u f* f* y0 2.0 u f* t f* f* f+ y1 t t f* f* f+
      b POINT
   loop x1 b BOUNDS-X ! y1 b BOUNDS-Y ! 1 b BOUNDS-CURVES +! ;
: CUBIC ( r r r r r r ^bounds -- )
   {: x0:r y0:r x1:r y1:r x2:r y2:r b:^ :}
   64 1+ 1 ?do i s>f 64.0 f/ {: t:r :} 1.0 t f- {: u:r :}
      b BOUNDS-X @ u u f* u f* f* x0 3.0 u f* u f* t f* f* f+
      x1 3.0 u f* t f* t f* f* f+ x2 t t f* t f* f* f+
      b BOUNDS-Y @ u u f* u f* f* y0 3.0 u f* u f* t f* f* f+
      y1 3.0 u f* t f* t f* f* f+ y2 t t f* t f* f* f+
      b POINT
   loop x2 b BOUNDS-X ! y2 b BOUNDS-Y ! 1 b BOUNDS-CURVES +! ;
: SEGMENT ( r r r r r r FONT:outline-op ^bounds -- )
   {: x0:r y0:r x1:r y1:r x2:r y2:r op:FONT:outline-op b:^ :}
   op MATCH FONT:outline-op
      move OF b BOUNDS-OPENED @ 0= TTRUE true b BOUNDS-OPENED !
         x0 y0 b POINT x0 b BOUNDS-X ! y0 b BOUNDS-Y ! ENDOF
      line OF b BOUNDS-OPENED @ TTRUE x0 y0 b POINT x0 b BOUNDS-X ! y0 b BOUNDS-Y ! ENDOF
      quadratic OF b BOUNDS-OPENED @ TTRUE x0 y0 x1 y1 b QUAD ENDOF
      cubic OF b BOUNDS-OPENED @ TTRUE x0 y0 x1 y1 x2 y2 b CUBIC ENDOF
      close OF b BOUNDS-OPENED @ TTRUE false b BOUNDS-OPENED ! ENDOF
   ;MATCH ;
CAST: >BOUNDS ( ^u8 -- ^bounds )
: SEGMENT-CB ( r r r r r r FONT:outline-op ^u8 -- ) >BOUNDS SEGMENT ;
: FAIL-SEGMENT ( r r r r r r FONT:outline-op ^u8 -- ) 2drop 2drop 2drop 2drop FONT:E-RENDER throw ;
: NEAR ( r n -- bool ) s>f f- fabs 2.0 f<= ;
: GLYPH-CHECK ( FONT:font n ^FONT:outline ^bounds -- )
   {: face:FONT:font scalar:n o:^ b:^ :}
   b RESET face scalar FONT:GLYPH-ID {: glyph:n found:bool :} found TTRUE
   face glyph FONT:GLYPH-BOUNDS {: x0:n y0:n x1:n y1:n units:n have:bool :} have TTRUE
   face glyph o b BYTE-VIEW ['] SEGMENT-CB FONT:GLYPH-OUTLINE TTRUE units T=
   b BOUNDS-OPENED @ 0= TTRUE b BOUNDS-SEEN @ 0 > TTRUE
   b BOUNDS-XMIN @ x0 NEAR b BOUNDS-YMIN @ y0 NEAR and
   b BOUNDS-XMAX @ x1 NEAR and b BOUNDS-YMAX @ y1 NEAR and TTRUE ;
: FONT$ ( -- str )
   HB-TARGET-MACOS? if s" /System/Library/Fonts/Supplemental/Arial.ttf" exit then
   s" /usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" dup FS:FILE? if exit then
   drop s" /usr/share/fonts/TTF/DejaVuSans.ttf" ;
: CHECKS ( FONT:font ^ARENA:arena -- )
   {: face:FONT:font a:^ :} a FONT:OUTLINE {: o:^ :}
   a ARENA:ALLOCATOR [type] bounds ALLOC:NEW {: b:^ :}
   face 65 o b GLYPH-CHECK
   HB-TARGET-MACOS? 0= if
      b BOUNDS-XMIN @ 16.0 f= b BOUNDS-YMIN @ 0.0 f= and
      b BOUNDS-XMAX @ 1384.0 f= and b BOUNDS-YMAX @ 1493.0 f= and b BOUNDS-CURVES @ 0= and TTRUE
   then
   face 79 o b GLYPH-CHECK b BOUNDS-CURVES @ 0 > TTRUE
   face 32 FONT:GLYPH-ID TTRUE {: space:n :} b RESET
   face space o b BYTE-VIEW ['] SEGMENT-CB FONT:GLYPH-OUTLINE TTRUE drop b BOUNDS-SEEN @ 0 T=
   face -1 o b BYTE-VIEW ['] SEGMENT-CB FONT:GLYPH-OUTLINE 0= TTRUE drop
   face 65 FONT:GLYPH-ID TTRUE {: glyph:n :}
   [: face glyph o b BYTE-VIEW ['] FAIL-SEGMENT FONT:GLYPH-OUTLINE 2drop ;] FONT:E-RENDER TTHROWSQ
   a ARENA:MARK {: warm:n :}
   100 0 ?do face 65 i 26 mod + o b GLYPH-CHECK loop
   a ARENA:MARK warm = TTRUE ;
: RUN-IN ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: bytes:^ :}
   FONT$ bytes FS:READ-FILE+ TTRUE
   bytes VEC:BYTES 0 FONT:OPEN {: face:FONT:font :}
   [: face a CHECKS ;] [: face FONT:CLOSE ;] finally ;
: RUN ( -- ) ARENA:NEW {: a:^ :} [: a RUN-IN ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
[then]
;package
