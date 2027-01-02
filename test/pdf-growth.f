\ What a page repeats costs the page what it shows, not what it says: counted in
\ instructions, each case at two sizes.
require test/pdf-fixture.f
require src/lib/pdf-render.f
require src/lib/pdf-font.f
require src/lib/pdf.f
require src/lib/raster.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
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
: WITHIN? ( [ -- ] [ -- ] n ^ARENA:arena -- bool )
   {: some more percent:n a:^ :}
   [: some a COST more a COST ;] catch {: code:n :}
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

: RUN-IN ( ^ARENA:arena -- ) IMAGE-CASES ;
: RUN ( -- ) T-RESET ['] RUN-IN ARENA:WITH T-REPORT ;
RUN
[then]
;package
