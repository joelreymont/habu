\ What a page repeats costs the page what it shows, not what it says: counted in
\ instructions, each case at two sizes.
require test/pdf-fixture.f
require src/lib/pdf-render.f
require src/lib/pdf-font.f
require src/lib/pdf.f
require src/lib/pdf-visibility.f
require src/lib/pdf-graphics.f
require src/lib/raster.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/perf.f
require src/lib/test/assert.f

package PDF-GROWTH-TEST
private
HB-TARGET-WINDOWS? 0= [if]
: TIMES+ ( str n ^VEC:vector<u8> -- ) {: part:str n:n out:^ :} n 0 ?do part out VEC:APPEND loop ;
: BODY ( str str n str ^ARENA:arena -- str )
   {: before:str part:str n:n after:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   before out VEC:APPEND part n out TIMES+ after out VEC:APPEND out VEC:BYTES ;
: DRAW ( ^PDF:index ^PDF:page ^ARENA:arena ^^RASTER:surface -- )
   {: ix:^ p:^ a:^ out:^ :} ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts 200 a PDF-RENDER:PAGE out ! ;] [: fonts PDF-FONT:CLOSE ;] finally ;
\ The one page of a PDF, 200 pixels square.
: DRAWN ( ^PDF:index ^ARENA:arena -- ^RASTER:surface )
   {: ix:^ a:^ :} a ARENA:ALLOCATOR [type] ^RASTER:surface ALLOC:NEW {: out:^ :}
   ix [: ix swap a out DRAW ;] PDF:PAGES-EACH 1 T= out @ ;
: SAME-PICTURE? ( ^PDF:index ^PDF:index ^ARENA:arena -- bool )
   {: one:^ two:^ a:^ :} one a DRAWN RASTER:PIXELS drop 2drop two a DRAWN RASTER:PIXELS drop 2drop STR:= ;
: COST ( [ -- ] ^ARENA:arena -- n ) swap PERF:INSTRUCTIONS ;
\ Whether `more` takes less than `percent` of what `some` takes; true where no count is to be had.
\ `some` runs once uncounted: what the process pays once would hide growth in its count.
: WITHIN? ( [ -- ] [ -- ] n ^ARENA:arena -- bool )
   {: some more percent:n a:^ :}
   some execute  [: some a COST more a COST ;] catch {: code:n :}
   code PERF:E-PMU = if 2drop true exit then code 0<> if code throw then
   {: small:n large:n :} large 100 * small percent * < {: held:bool :}
   held 0= if s" instructions: " type small . large . cr then held ;

\ ---- images --------------------------------------------------------------------

\ An image side by side samples, each of its own place's grey.
: GREYS ( n ^ARENA:arena -- str )
   {: side:n a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   side 0 ?do side 0 ?do i j * 255 and >U8 out VEC:PUSH c! loop loop out VEC:BYTES ;
: IMAGED ( str n ^ARENA:arena -- ^PDF:index )
   {: body:str side:n a:^ :}
   body side a GREYS
   side 300 = if s" /Width 300 /Height 300 /ColorSpace /DeviceGray /BitsPerComponent 8"
   else s" /Width 100 /Height 100 /ColorSpace /DeviceGray /BitsPerComponent 8" then
   true a PDF-FIXTURE:IMAGE-PAINT-DOCUMENT VEC:BYTES a PDF:INDEX ;
\ A page whose /S is half transparent and /T is not.
: FADED ( str ^ARENA:arena -- ^PDF:index )
   {: body:str a:^ :}
   body 100 a GREYS s" /Width 100 /Height 100 /ColorSpace /DeviceGray /BitsPerComponent 8" true s" " s" " false
   s" /XObject << /Im 8 0 R >> /ExtGState << /S << /ca 0.5 >> /T << /ca 1 >> >>"
   a PDF-FIXTURE:IMAGE-RESOURCE-DOCUMENT VEC:BYTES a PDF:INDEX ;
\ 40 of part cost less than percent of what 10 do.
: IMAGE-GROWTH ( str n n str ^ARENA:arena -- )
   {: part:str side:n percent:n label:str a:^ :} label T-LABEL
   s" " part 10 s" " a BODY side a IMAGED {: some:^ :} s" " part 40 s" " a BODY side a IMAGED {: more:^ :}
   [: some a DRAWN drop ;] [: more a DRAWN drop ;] percent a WITHIN? TTRUE T-LABEL-CLEAR ;
\ Two places of an image, painted from its stream first and from what is kept of it
\ after, show the same whichever is painted first.
: EITHER-ORDER ( str str n str ^ARENA:arena -- )
   {: one:str two:str side:n label:str a:^ :} label T-LABEL
   one two 1 s" " a BODY side a IMAGED two one 1 s" " a BODY side a IMAGED a SAME-PICTURE? TTRUE T-LABEL-CLEAR ;
: IMAGE-CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" q 200 0 0 200 0 0 cm /Im Do Q " 300 110 s" an image drawn again over itself" a IMAGE-GROWTH
   s" q 10.3 20.6 90.1 70.2 re W n 200 0 0 200 0 0 cm /Im Do Q " 300 150 s" a large image drawn again under a clip" a IMAGE-GROWTH
   s" q 1 0 0 1 1 1 cm 30 0 0 30 0 0 cm /Im Do Q 0 0 1 1 re f q 40 0 0 40 99 99 cm /Im Do Q " 100 200
      s" a small image drawn in two places again" a IMAGE-GROWTH
   s" q 37 0 0 41 3.3 5.1 cm /Im Do Q " s" q 60 11 -11 60 90.7 80.9 cm /Im Do Q " 100 s" a small image from its kept samples" a EITHER-ORDER
   s" q 5 6 50 60 re W n 200 0 0 200 0 0 cm /Im Do Q " s" q 100 90 70 80 re W n 200 0 0 200 0 0 cm /Im Do Q " 300
      s" a large image from its kept pixels" a EITHER-ORDER
   s" an image whole after a part of it" T-LABEL
   s" q 10 20 90 70 re W n 200 0 0 200 0 0 cm /Im Do Q " s" " 0 s" q 200 0 0 200 0 0 cm /Im Do Q" a BODY 300 a IMAGED
   s" q 200 0 0 200 0 0 cm /Im Do Q" s" " 0 s" " a BODY 300 a IMAGED a SAME-PICTURE? TTRUE
   s" an image solid after it was faint" T-LABEL
   s" /S gs q 200 0 0 200 0 0 cm /Im Do Q /T gs " s" " 0 s" q 200 0 0 200 0 0 cm /Im Do Q" a BODY a FADED
   s" /T gs q 200 0 0 200 0 0 cm /Im Do Q" a FADED a SAME-PICTURE? TTRUE T-LABEL-CLEAR ;

\ ---- dashed paths --------------------------------------------------------------

: PAGE-OF ( str str n str ^ARENA:arena -- ^PDF:index ) {: a:^ :} a BODY 100 a IMAGED ;
: DARK? ( ^RASTER:surface n n -- bool )
   {: s:^ x:n y:n :} s RASTER:PIXELS {: pixels:str w:n h:n stride:n :}
   pixels STR:DATA y stride * x 4 * + + c@ 128 < ;
\ A square of 40 gone round n times in dashes of 10 and gaps of 6: a lap is ten of them,
\ so each lies on the lap before, and its first gap is from 50 to 56 along the lower edge.
\ The scale makes their lengths no whole number of a pixel's 256ths.
: ROUNDS ( n str ^ARENA:arena -- ^PDF:index )
   {: n:n after:str a:^ :}
   s" 1.02 0 0 1.02 0 0 cm [10 6] 0 d 2 w 40 40 m " s" 80 40 l 80 80 l 40 80 l 40 40 l " n after a PAGE-OF ;
: GAPS ( ^RASTER:surface -- )
   {: s:^ :} s 46 159 DARK? TTRUE s 54 159 DARK? TFALSE s 61 159 DARK? TTRUE s 70 159 DARK? TFALSE ;
: DASH-CASES ( ^ARENA:arena -- )
   {: a:^ :} s" a dashed path gone over again" T-LABEL
   500 s" S" a ROUNDS {: some:^ :} 2000 s" S" a ROUNDS {: more:^ :}
   [: some a DRAWN drop ;] [: more a DRAWN drop ;] 480 a WITHIN? TTRUE
   s" its gaps stay open" T-LABEL more a DRAWN GAPS
   s" a dashed path that fills too" T-LABEL
   3 s" B" a ROUNDS a DRAWN {: full:^ :} full GAPS full 60 140 DARK? TTRUE
   s" a dashed path that clips too" T-LABEL
   3 s" W S 0 0 100 100 re f" a ROUNDS a DRAWN {: cut:^ :} cut 60 140 DARK? TTRUE cut 30 140 DARK? TFALSE cut 53 158 DARK? TTRUE
   s" a closed dashed path" T-LABEL
   s" 1.02 0 0 1.02 0 0 cm [10 6] 0 d 2 w " s" 40 40 m 80 40 l 80 80 l 40 80 l h " 3 s" S" a PAGE-OF a DRAWN GAPS
   s" dashes finer than any pixel" T-LABEL
   s" [0.0001] 0 d 40 40 m " s" 80 40 l 40 40 l " 2 s" S" a PAGE-OF {: fine:^ :}
   [: some a DRAWN drop ;] [: fine a DRAWN drop ;] 200 a WITHIN? TTRUE
   s" dashes far off the page" T-LABEL
   s" [10 6] 0 d " s" 40 40 m 200000000 40 l 40 60 m 200000000 60 l " 1 s" S" a PAGE-OF {: out:^ :}
   s" [10 6] 0 d " s" 40 40 m 200000000 40 l " 2 s" S" a PAGE-OF {: back:^ :}
   [: out a DRAWN drop ;] [: back a DRAWN drop ;] 200 a WITHIN? TTRUE T-LABEL-CLEAR ;

\ ---- what hides text -----------------------------------------------------------

\ A zigzag of 2,000 lines over the lower `side` pixels of a page of 256, painted as what may hide a glyph there.
: HIDING ( n ^ARENA:arena -- )
   {: side:n a:^ :} 256 256 a RASTER:OPEN {: s:^ :} s 1.0 1.0 1.0 1.0 RASTER:CLEAR s 0.0 0.0 0.0 1.0 RASTER:COLOUR
   s a PDF-VISIBILITY:OPEN {: v:^ :}
   s 1.0 1.0 RASTER:MOVE 2000 1 do s i side 2 - * s>f 2000.0 f/ 1.0 f+ i 1 and side 2 - * 1+ s>f RASTER:LINE loop
   s true RASTER:BOUNDS v PDF-VISIBILITY:GLYPH v [: s true RASTER:STROKE ;] PDF-VISIBILITY:PAINT TTRUE ;
\ 64 tiles hold 64 times the pixels of one, but the path is gone through once.
: HIDING-CASES ( ^ARENA:arena -- )
   {: a:^ :} s" a long path over many tiles" T-LABEL
   [: 30 a HIDING ;] [: 256 a HIDING ;] 1200 a WITHIN? TTRUE T-LABEL-CLEAR ;

\ ---- long paths ----------------------------------------------------------------

: N+ ( n ^VEC:vector<u8> -- ) {: n:n v:^ :} n FMT:INT$ v VEC:APPEND s"  " v VEC:APPEND ;
\ n squares in rows, each with `each` after it and `last` after them all.
: SQUARES ( n str str ^ARENA:arena -- ^PDF:index )
   {: n:n each:str last:str a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   n 0 ?do i 66 mod 3 * v N+ i 66 / 66 mod 3 * v N+ s" 2 2 re " v VEC:APPEND each v VEC:APPEND loop
   last v VEC:APPEND v VEC:BYTES 100 a IMAGED ;
EXPORT PDF-GRAPHICS:START
EXPORT PDF-GRAPHICS:LINE
EXPORT PDF-GRAPHICS:CLEAR
: LINES ( n ^PDF-GRAPHICS:path -- ) {: n:n p:^ :} 0.0 0.0 p START n 1 ?do i s>f 0.0 p LINE loop ;
: LINE-AT? ( ^PDF-GRAPHICS:path n -- bool ) {: p:^ at:n :} p at PDF-GRAPHICS:ELEMENT PDF--GRAPHICS-ELEMENT:X1 @ at s>f f= ;
: HELD ( n ^ARENA:arena -- n )
   {: n:n a:^ :} a PDF-GRAPHICS:NEW {: p:^ :} n p LINES
   p PDF-GRAPHICS:COUNT n T= n 0 ?do p i LINE-AT? p n 1- i - LINE-AT? and 0= if false TTRUE leave then loop
   a ARENA:PEAK ;
: PEAK ( n -- n ) ['] HELD ARENA:WITH ;
\ 20,000 elements are four blocks of a path and more: filled, clipped with and painted
\ through each goes through them all again.
: PATH-CASES ( ^ARENA:arena -- )
   {: a:^ :} s" a long path fills what its pieces do" T-LABEL
   4000 s" " s" f" a SQUARES 4000 s" f " s" " a SQUARES a SAME-PICTURE? TTRUE
   4000 s" " s" W f 0 0 200 200 re f" a SQUARES 4000 s" f " s" " a SQUARES a SAME-PICTURE? TTRUE
   s" a longer path holds no more" T-LABEL
   20000 PEAK {: small:n :} 80000 PEAK {: large:n :}
   large small - 100000 < dup 0= if s" peak bytes: " type small . large . cr then TTRUE
   s" a path begun again" T-LABEL
   a PDF-GRAPHICS:NEW {: p:^ :} 9000 p LINES p 10 LINE-AT? TTRUE p CLEAR 3 p LINES p PDF-GRAPHICS:COUNT 3 T= p 2 LINE-AT? TTRUE
   p CLEAR 0.0 0.0 p START 9000 1 ?do 7.0 0.0 p LINE loop p 10 PDF-GRAPHICS:ELEMENT PDF--GRAPHICS-ELEMENT:X1 @ 7.0 f= TTRUE T-LABEL-CLEAR ;

: RUN-IN ( ^ARENA:arena -- ) {: a:^ :} a IMAGE-CASES a DASH-CASES a HIDING-CASES a PATH-CASES ;
: RUN ( -- ) T-RESET ['] RUN-IN ARENA:WITH T-REPORT ;
RUN
[then]
;package
