require src/lib/pdf-visibility.f
require src/lib/raster.f
require src/lib/test/assert.f
require src/lib/arena.f

package PDF-VISIBILITY-TEST
private
HB-TARGET-WINDOWS? 0= [if]
: FILL ( ^RASTER:surface ^PDF-VISIBILITY:visibility n -- )
   {: s:^ v:^ id:n :}
   s false RASTER:BOUNDS id v [: s false false RASTER:FILL ;] PDF-VISIBILITY:TRACK
   s false false RASTER:FILL ;
: CASES ( ^ARENA:arena -- )
   {: a:^ :}
   80 60 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :}
   v PDF-VISIBILITY:GLYPH {: first:n :} first 1 = TTRUE
   s 0.0 0.0 0.0 1.0 RASTER:COLOUR
   s 29.0 16.0 12.0 8.0 RASTER:RECT s v first FILL
   v first PDF-VISIBILITY:VISIBLE? TTRUE
   s 1.0 1.0 1.0 1.0 RASTER:COLOUR
   s 30.0 15.0 11.0 10.0 RASTER:RECT s v 0 FILL
   v first PDF-VISIBILITY:VISIBLE? TTRUE
   s 28.0 15.0 13.0 10.0 RASTER:RECT s v 0 FILL
   v first PDF-VISIBILITY:VISIBLE? 0= TTRUE
   v PDF-VISIBILITY:GLYPH {: second:n :}
   s 30.0 16.0 10.0 8.0 RASTER:RECT s v second FILL
   v second PDF-VISIBILITY:VISIBLE? 0= TTRUE
   s 0.0 0.0 0.0 1.0 RASTER:COLOUR
   v PDF-VISIBILITY:GLYPH {: third:n :}
   s 12.0 12.0 8.0 8.0 RASTER:RECT s v third FILL
   v third PDF-VISIBILITY:VISIBLE? TTRUE
   s 0.0 0.0 0.0 0.0 RASTER:COLOUR
   s 0.0 0.0 50.0 50.0 RASTER:RECT s v 0 FILL
   v third PDF-VISIBILITY:VISIBLE? TTRUE
   s 1.0 1.0 1.0 1.0 RASTER:COLOUR
   1000 0 do s 0.0 0.0 50.0 50.0 RASTER:RECT s v 0 FILL loop
   v third PDF-VISIBILITY:VISIBLE? 0= TTRUE ;
: MEMORY ( ^ARENA:arena n bool -- n )
   {: a:^ side:n dense:bool :}
   side side a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR
   s a PDF-VISIBILITY:OPEN {: v:^ :} s 0.0 0.0 0.0 1.0 RASTER:COLOUR
   dense if
      side 16 / 0 ?do side 16 / 0 ?do
         s i 16 * s>f j 16 * s>f 8.0 8.0 RASTER:RECT s v v PDF-VISIBILITY:GLYPH FILL
      loop loop
   else s 8.0 8.0 8.0 8.0 RASTER:RECT s v v PDF-VISIBILITY:GLYPH FILL then
   a ARENA:PEAK {: peak:n :}
   s 1.0 1.0 1.0 1.0 RASTER:COLOUR
   1000 0 ?do s 0.0 0.0 32.0 32.0 RASTER:RECT s v 0 FILL loop
   a ARENA:PEAK peak T= peak ;
: MEASURE ( n bool -- n )
   {: side:n dense:bool :} ARENA:NEW {: a:^ :}
   [: a side dense MEMORY ;] [: a ARENA:RELEASE ;] finally ;
: MEMORY-CASES ( -- )
   1600 false MEASURE {: sparse:n :} 1600 true MEASURE {: dense:n :}
   s" visibility sparse/dense arena peak bytes: " type sparse . dense . cr
   sparse 100000 < TTRUE dense sparse > TTRUE dense 6000000 < TTRUE ;
: RUN ( -- )
   ARENA:NEW {: a:^ :} [: a CASES ;] [: a ARENA:RELEASE ;] finally MEMORY-CASES T-REPORT ;
RUN
[then]
;package
