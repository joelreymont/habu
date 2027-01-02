\ PDF path construction in user-space transforms, with page-local reusable
\ storage. A paint callback receives an immutable borrowed path and style;
\ no painted page is accumulated. The outer interpreter owns q/Q and cm.
require src/lib/pdf.f
require src/lib/pdf-content.f
require src/lib/cursor.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/spool.f
require src/lib/span.f
require src/lib/string.f
require src/lib/fmath.f

package PDF-GRAPHICS
public
STRUCTURE matrix DERIVE addr
   FIELD a r
   FIELD b r
   FIELD c r
   FIELD d r
   FIELD e r
   FIELD f r
;STRUCTURE
: IDENTITY ( -- matrix ) 1.0 0.0 0.0 1.0 0.0 0.0 PDF--GRAPHICS-MATRIX:MAKE ;
: PRODUCT ( matrix matrix -- matrix )
   {: left:matrix right:matrix :}
   left PDF--GRAPHICS-MATRIX:UNMAKE {: a:r b:r c:r d:r e:r f:r :}
   right PDF--GRAPHICS-MATRIX:UNMAKE {: g:r h:r i:r j:r k:r l:r :}
   a g f* c h f* f+ b g f* d h f* f+
   a i f* c j f* f+ b i f* d j f* f+
   a k f* c l f* f+ e f+ b k f* d l f* f+ f f+
   PDF--GRAPHICS-MATRIX:MAKE ;
: POINT ( matrix r r -- r r )
   {: m:matrix x:r y:r :}
   m PDF--GRAPHICS-MATRIX:UNMAKE {: a:r b:r c:r d:r e:r f:r :}
   a x f* c y f* f+ e f+ b x f* d y f* f+ f f+ ;
: MOVE ( matrix r r -- matrix )
   {: m:matrix x:r y:r :}
   m 1.0 0.0 0.0 1.0 x y PDF--GRAPHICS-MATRIX:MAKE PRODUCT ;
private
: BOX ( ^PDF:index str ^CURSOR:cursor -- r r r r )
   {: ix:^ raw:str c:^ :}
   ix raw c PDF:RESOLVE c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   ix c PDF:ELEMENT PDF:REAL ix c PDF:ELEMENT PDF:REAL
   ix c PDF:ELEMENT PDF:REAL ix c PDF:ELEMENT PDF:REAL {: x0:r y0:r x1:r y1:r :}
   c PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then
   x0 x1 FMATH:FMIN y0 y1 FMATH:FMIN x0 x1 FMATH:FMAX y0 y1 FMATH:FMAX ;
: NUMBER ( ^PDF:index str r ^CURSOR:cursor -- r )
   {: ix:^ raw:str default:r c:^ :}
   raw STR:LEN 0= if default exit then
   ix raw c PDF:RESOLVE c PDF:TOKEN drop dup s" null" STR:= if drop default else PDF:REAL then ;
: ROTATION ( r -- n )
   360.0 FMATH:FMOD {: deg:r :}
   deg 0.0 f< if deg 360.0 f+ else deg then {: positive:r :}
   positive 90.0 FMATH:FMOD 0.0 f= 0= if PDF:E-SYNTAX throw then positive f>s ;
public
\ Transform default PDF user space into top-left page points, respecting the
\ intersection of the inherited media/crop boxes and clockwise rotation.
\ UserUnit is a page property, not inherited from the page tree.
: PAGE-MATRIX ( ^PDF:index ^PDF:page ^CURSOR:cursor -- matrix r r )
   {: ix:^ page:^ c:^ :}
   ix page PDF-PAGE:MEDIA-BOX @ c BOX {: mx0:r my0:r mx1:r my1:r :}
   ix page PDF-PAGE:CROP-BOX @ c BOX {: cx0:r cy0:r cx1:r cy1:r :}
   mx0 cx0 FMATH:FMAX {: x0:r :} my0 cy0 FMATH:FMAX {: y0:r :}
   mx1 cx1 FMATH:FMIN {: x1:r :} my1 cy1 FMATH:FMIN {: y1:r :}
   x1 x0 f- {: w:r :} y1 y0 f- {: h:r :}
   w 0.0 f<= h 0.0 f<= or if PDF:E-SYNTAX throw then
   ix page PDF-PAGE:REF @ c PDF:OBJECT c PDF:VALUE {: dict:str :}
   ix ix dict s" /UserUnit" c PDF:MEMBER 1.0 c NUMBER {: u:r :}
   u 0.0 f<= if PDF:E-SYNTAX throw then
   ix page PDF-PAGE:ROTATE @ 0.0 c NUMBER ROTATION {: deg:n :}
   x0 u f* {: left:r :} y0 u f* {: bottom:r :} x1 u f* {: right:r :} y1 u f* {: top:r :}
   w u f* {: width:r :} h u f* {: height:r :}
   left FMATH:FINITE? bottom FMATH:FINITE? and right FMATH:FINITE? and top FMATH:FINITE? and
   width FMATH:FINITE? and height FMATH:FINITE? and 0= if PDF:E-SYNTAX throw then
   deg 0= if u 0.0 0.0 u fnegate left fnegate top PDF--GRAPHICS-MATRIX:MAKE width height exit then
   deg 90 = if 0.0 u u 0.0 bottom fnegate left fnegate PDF--GRAPHICS-MATRIX:MAKE height width exit then
   deg 180 = if u fnegate 0.0 0.0 u right bottom fnegate PDF--GRAPHICS-MATRIX:MAKE width height exit then
   0.0 u fnegate u fnegate 0.0 top right PDF--GRAPHICS-MATRIX:MAKE height width ;
STRUCTURE colour DERIVE addr
   FIELD components n
   FIELD a r
   FIELD b r
   FIELD c r
   FIELD d r
;STRUCTURE
\ ISO 32000-1 10.3.5: uncalibrated device conversion, not an ICC
\ profile or simulation of a particular printer's gamut.
private
: COMPLEMENT ( r r -- r ) f+ 1.0 FMATH:FMIN 1.0 swap f- ;
public
: CMYK-RGB ( r r r r -- r r r )
   {: cyan:r magenta:r yellow:r black:r :}
   cyan black COMPLEMENT magenta black COMPLEMENT yellow black COMPLEMENT ;
: DEVICE-RGB ( ^colour -- r r r )
   {: c:^ :} c PDF--GRAPHICS-COLOUR:COMPONENTS @ case
      1 of c PDF--GRAPHICS-COLOUR:A @ dup dup endof
      3 of c PDF--GRAPHICS-COLOUR:A @ c PDF--GRAPHICS-COLOUR:B @ c PDF--GRAPHICS-COLOUR:C @ endof
      4 of c PDF--GRAPHICS-COLOUR:A @ c PDF--GRAPHICS-COLOUR:B @ c PDF--GRAPHICS-COLOUR:C @ c PDF--GRAPHICS-COLOUR:D @ CMYK-RGB endof
      PDF:E-STREAM-FORM throw
   endcase ;
\ Validated packed image samples retain their full source precision until conversion.
: CMYK8 ( n n n n n -- n n n )
   {: cyan:n magenta:n yellow:n black:n maximum:n :}
   maximum cyan black + maximum min - 255 * maximum 2 / + maximum /
   maximum magenta black + maximum min - 255 * maximum 2 / + maximum /
   maximum yellow black + maximum min - 255 * maximum 2 / + maximum / ;
STRUCTURE style DERIVE addr
   FIELD width r
   FIELD cap n
   FIELD join n
   FIELD miter r
   FIELD flatness r
   FIELD stroke colour
   FIELD fill colour
   FIELD stroke-alpha r
   FIELD fill-alpha r
   FIELD dash ^VEC:vector<r>
   FIELD phase r
;STRUCTURE
: DEFAULT ( -- style )
   1.0 0 0 10.0 1.0 1 0.0 0.0 0.0 0.0 PDF--GRAPHICS-COLOUR:MAKE
   1 0.0 0.0 0.0 0.0 PDF--GRAPHICS-COLOUR:MAKE 1.0 1.0 NULL-PTR 0.0 PDF--GRAPHICS-STYLE:MAKE ;
\ The endpoint of a move/line, or two controls and endpoint of a cubic.
\ A close has no coordinate payload: it joins to the remembered subpath.
ENUM segment move line cubic close ;ENUM
STRUCTURE element DERIVE addr
   FIELD kind segment
   FIELD x1 r
   FIELD y1 r
   FIELD x2 r
   FIELD y2 r
   FIELD x3 r
   FIELD y3 r
;STRUCTURE
\ A path's last elements are in `parts`. Each time these are a block they go to a file,
\ `filed` counting them, and the two blocks last asked for come back into `near` and `far`.
STRUCTURE path OPAQUE DERIVE addr
   FIELD arena ^ARENA:arena
   FIELD parts ^VEC:vector<element>
   FIELD filed n
   FIELD file ^SPOOL:stream
   FIELD near ^VEC:vector<element>
   FIELD near-block n
   FIELD far ^VEC:vector<element>
   FIELD far-block n
   FIELD current bool
   FIELD cx r
   FIELD cy r
   FIELD sx r
   FIELD sy r
   FIELD clip n
;STRUCTURE
: NEW ( ^ARENA:arena -- ^path )
   {: a:^ :} a ARENA:ALLOCATOR [type] path ALLOC:NEW {: p:^ :}
   a p PATH-ARENA ! NULL-PTR p PATH-FILE ! 0 p PATH-FILED !
   a ARENA:ALLOCATOR 0 [type] element VEC:NEW p PATH-PARTS !
   false p PATH-CURRENT ! 0 p PATH-CLIP ! p ;
: COUNT ( ^path -- n ) {: p:^ :} p PATH-FILED @ p PATH-PARTS @ VEC:COUNT + ;
private
4096 constant BLOCK
: BLOCK-BYTES ( -- n ) [type] element width>n BLOCK * ;
: BLOCK-DATA ( ^VEC:vector<element> -- ^u8 ) 0 VEC:AT BYTE-VIEW ;
: NEW-BLOCK ( ^path -- ^VEC:vector<element> )
   {: p:^ :} p PATH-ARENA @ ARENA:ALLOCATOR BLOCK [type] element VEC:NEW-N {: v:^ :} v BLOCK VEC:RESIZE-N v ;
: FORGET-BLOCKS ( ^path -- ) {: p:^ :} -1 p PATH-NEAR-BLOCK ! -1 p PATH-FAR-BLOCK ! ;
: FILE-BLOCK ( ^path -- )
   {: p:^ :}
   p PATH-FILE @ NULL-PTR = if
      p PATH-ARENA @ SPOOL:OPEN p PATH-FILE ! p NEW-BLOCK p PATH-NEAR ! p NEW-BLOCK p PATH-FAR ! p FORGET-BLOCKS then
   p PATH-PARTS @ {: v:^ :} v BLOCK-DATA BLOCK-BYTES >str p PATH-FILE @ SPOOL:APPEND
   v 0 VEC:RESIZE-N BLOCK p PATH-FILED +! ;
: READ-BLOCK ( ^path n -- )
   {: p:^ block:n :} block p PATH-NEAR-BLOCK @ = if exit then
   p PATH-NEAR @ p PATH-NEAR-BLOCK @ {: v:^ was:n :}
   p PATH-FAR @ p PATH-NEAR ! p PATH-FAR-BLOCK @ p PATH-NEAR-BLOCK ! v p PATH-FAR ! was p PATH-FAR-BLOCK !
   block p PATH-NEAR-BLOCK @ = if exit then -1 p PATH-NEAR-BLOCK !
   p PATH-FILE @ block BLOCK-BYTES * p PATH-NEAR @ BLOCK-DATA BLOCK-BYTES SPAN:MAKE SPOOL:READ-AT block p PATH-NEAR-BLOCK ! ;
public
\ An element stays where it is until elements of two other blocks are asked for.
: ELEMENT ( ^path n -- ^element )
   {: p:^ idx:n :} idx p PATH-FILED @ - {: at:n :} at 0 >= if p PATH-PARTS @ at VEC:AT exit then
   p idx BLOCK / READ-BLOCK p PATH-NEAR @ idx BLOCK mod VEC:AT ;
: CLIP ( ^path -- n ) PATH-CLIP @ ;
private
\ Whether the path has no current point. A line, a curve or a close is passed
\ over there, as Poppler passes over it.
: NOWHERE? ( ^path -- bool ) PATH-CURRENT @ 0= ;
: ADD ( element ^path -- )
   {: p:^ :} p PATH-PARTS @ VEC:COUNT BLOCK = if p FILE-BLOCK then p PATH-PARTS @ VEC:PUSH ! ;
: AT! ( r r ^path -- )
   {: x:r y:r p:^ :} x p PATH-CX ! y p PATH-CY ! true p PATH-CURRENT ! ;
: START ( r r ^path -- )
   {: x:r y:r p:^ :}
   construct segment move x y 0.0 0.0 0.0 0.0 PDF--GRAPHICS-ELEMENT:MAKE p ADD
   x y p AT! x p PATH-SX ! y p PATH-SY ! ;
: LINE ( r r ^path -- )
   {: x:r y:r p:^ :} p NOWHERE? if exit then
   construct segment line x y 0.0 0.0 0.0 0.0 PDF--GRAPHICS-ELEMENT:MAKE p ADD x y p AT! ;
: CURVE ( r r r r r r ^path -- )
   {: x1:r y1:r x2:r y2:r x3:r y3:r p:^ :} p NOWHERE? if exit then
   construct segment cubic x1 y1 x2 y2 x3 y3 PDF--GRAPHICS-ELEMENT:MAKE p ADD x3 y3 p AT! ;
: CLOSE-PATH ( ^path -- )
   {: p:^ :} p NOWHERE? if exit then
   construct segment close 0.0 0.0 0.0 0.0 0.0 0.0 PDF--GRAPHICS-ELEMENT:MAKE p ADD
   p PATH-SX @ p PATH-SY @ p AT! ;
: CLEAR ( ^path -- )
   {: p:^ :} p PATH-PARTS @ 0 VEC:RESIZE-N
   p PATH-FILED @ 0<> if p PATH-FILE @ SPOOL:RESET 0 p PATH-FILED ! p FORGET-BLOCKS then false p PATH-CURRENT ! 0 p PATH-CLIP ! ;
: COUNT= ( ^PDF-CONTENT:operands n -- )
   swap PDF-CONTENT:OPERANDS# <> if PDF:E-SYNTAX throw then ;
: NUM ( ^PDF-CONTENT:operands n -- r ) PDF-CONTENT:NUMBER ;
: PT ( ^PDF-CONTENT:operands n matrix -- r r )
   {: o:^ idx:n m:matrix :} m o idx NUM o idx 1+ NUM POINT ;
: RECT ( ^PDF-CONTENT:operands matrix ^path -- )
   {: o:^ m:matrix p:^ :} o 4 COUNT=
   o 0 NUM o 1 NUM o 2 NUM o 3 NUM {: x:r y:r w:r h:r :}
   m x y POINT p START m x w f+ y POINT p LINE
   m x w f+ y h f+ POINT p LINE m x y h f+ POINT p LINE p CLOSE-PATH ;
: ENUM-N ( ^PDF-CONTENT:operands -- n )
   {: o:^ :} o 1 COUNT= o 0 NUM {: r:r :}
   r 0.0 f< r 2.0 f> or if PDF:E-SYNTAX throw then r f>s dup s>f r f= 0= if PDF:E-SYNTAX throw then ;
: UNIT ( r -- r ) dup 0.0 f< if drop 0.0 exit then dup 1.0 f> if drop 1.0 then ;
: GREY ( ^PDF-CONTENT:operands -- colour ) {: o:^ :} o 1 COUNT= 1 o 0 NUM UNIT 0.0 0.0 0.0 PDF--GRAPHICS-COLOUR:MAKE ;
: RGB ( ^PDF-CONTENT:operands -- colour ) {: o:^ :} o 3 COUNT= 3 o 0 NUM UNIT o 1 NUM UNIT o 2 NUM UNIT 0.0 PDF--GRAPHICS-COLOUR:MAKE ;
: CMYK ( ^PDF-CONTENT:operands -- colour ) {: o:^ :} o 4 COUNT= 4 o 0 NUM UNIT o 1 NUM UNIT o 2 NUM UNIT o 3 NUM UNIT PDF--GRAPHICS-COLOUR:MAKE ;
public
\ Paint flags: bit 0 stroke, bit 1 winding fill, bit 2 even-odd fill.
\ CLIP on the path is 0 none, 1 winding, 2 even-odd. The sink applies
\ pending clipping after painting. Coordinates are already transformed.
\ Only interpreted graphics operators have fixed operands; -1 means another
\ interpreter owns the operator (or has deliberately ignored it).
: ARITY ( str -- n )
   {: op:str :}
   op s" m" STR:= op s" l" STR:= or if 2 exit then
   op s" c" STR:= if 6 exit then
   op s" v" STR:= op s" y" STR:= or op s" re" STR:= or op s" K" STR:= or op s" k" STR:= or if 4 exit then
   op s" RG" STR:= op s" rg" STR:= or if 3 exit then
   op s" w" STR:= op s" J" STR:= or op s" j" STR:= or op s" M" STR:= or
   op s" i" STR:= or op s" G" STR:= or op s" g" STR:= or if 1 exit then
   op s" h" STR:= op s" W" STR:= or op s" W*" STR:= or op s" S" STR:= or op s" s" STR:= or
   op s" f" STR:= or op s" F" STR:= or op s" f*" STR:= or op s" B" STR:= or op s" B*" STR:= or
   op s" b" STR:= or op s" b*" STR:= or op s" n" STR:= or if 0 exit then -1 ;
: STEP ( str ^PDF-CONTENT:operands matrix ^style ^path [ ^path ^style matrix n -- ] -- bool )
   {: op:str o:^ m:matrix g:^ p:^ sink :}
   op s" m" STR:= if o 2 COUNT= o 0 m PT p START true exit then
   op s" l" STR:= if o 2 COUNT= o 0 m PT p LINE true exit then
   op s" c" STR:= if o 6 COUNT= o 0 m PT o 2 m PT o 4 m PT p CURVE true exit then
   op s" v" STR:= if o 4 COUNT= p PATH-CX @ p PATH-CY @ o 0 m PT o 2 m PT p CURVE true exit then
   op s" y" STR:= if o 4 COUNT= o 0 m PT o 2 m PT o 2 m PT p CURVE true exit then
   op s" h" STR:= if o 0 COUNT= p CLOSE-PATH true exit then
   op s" re" STR:= if o m p RECT true exit then
   op s" w" STR:= if o 1 COUNT= o 0 NUM dup 0.0 f< if PDF:E-SYNTAX throw then g PDF--GRAPHICS-STYLE:WIDTH ! true exit then
   op s" J" STR:= if o ENUM-N g PDF--GRAPHICS-STYLE:CAP ! true exit then
   op s" j" STR:= if o ENUM-N g PDF--GRAPHICS-STYLE:JOIN ! true exit then
   op s" M" STR:= if o 1 COUNT= o 0 NUM dup 1.0 f< if PDF:E-SYNTAX throw then g PDF--GRAPHICS-STYLE:MITER ! true exit then
   op s" i" STR:= if o 1 COUNT= o 0 NUM g PDF--GRAPHICS-STYLE:FLATNESS ! true exit then
   op s" G" STR:= if o GREY g PDF--GRAPHICS-STYLE:STROKE ! true exit then
   op s" g" STR:= if o GREY g PDF--GRAPHICS-STYLE:FILL ! true exit then
   op s" RG" STR:= if o RGB g PDF--GRAPHICS-STYLE:STROKE ! true exit then
   op s" rg" STR:= if o RGB g PDF--GRAPHICS-STYLE:FILL ! true exit then
   op s" K" STR:= if o CMYK g PDF--GRAPHICS-STYLE:STROKE ! true exit then
   op s" k" STR:= if o CMYK g PDF--GRAPHICS-STYLE:FILL ! true exit then
   op s" W" STR:= op s" W*" STR:= or if o 0 COUNT= op s" W" STR:= if 1 else 2 then p PATH-CLIP ! true exit then
   op s" s" STR:= op s" b" STR:= or op s" b*" STR:= or if o 0 COUNT= p CLOSE-PATH then
   op s" S" STR:= op s" s" STR:= or if 1 else
   op s" f" STR:= op s" F" STR:= or if 2 else
   op s" f*" STR:= if 4 else
   op s" B" STR:= op s" b" STR:= or if 3 else
   op s" B*" STR:= op s" b*" STR:= or if 5 else
   op s" n" STR:= if 0 else false exit then then then then then then {: flags:n :}
   o 0 COUNT= p g m flags sink execute p CLEAR true ;
public
\ Form BBox clipping is an ordinary winding clip in the form's CTM.
: CLIP-BOX ( matrix r r r r ^path ^style [ ^path ^style matrix n -- ] -- )
   {: m:matrix x0:r y0:r x1:r y1:r p:^ g:^ sink :}
   p COUNT 0<> if PDF:E-SYNTAX throw then
   m x0 y0 POINT p START m x1 y0 POINT p LINE
   m x1 y1 POINT p LINE m x0 y1 POINT p LINE p CLOSE-PATH
   1 p PATH-CLIP ! p g m 0 sink execute p CLEAR ;
;package
