\ PDF path construction in user-space transforms, with page-local reusable
\ storage. A paint callback receives an immutable borrowed path and style;
\ no painted page is accumulated. The outer interpreter owns q/Q and cm.
require src/lib/pdf.f
require src/lib/pdf-content.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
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
STRUCTURE colour DERIVE addr
   FIELD components n
   FIELD a r
   FIELD b r
   FIELD c r
   FIELD d r
;STRUCTURE
STRUCTURE style DERIVE addr
   FIELD width r
   FIELD cap n
   FIELD join n
   FIELD miter r
   FIELD flatness r
   FIELD stroke colour
   FIELD fill colour
;STRUCTURE
: DEFAULT ( -- style )
   1.0 0 0 10.0 1.0 1 0.0 0.0 0.0 0.0 PDF--GRAPHICS-COLOUR:MAKE
   1 0.0 0.0 0.0 0.0 PDF--GRAPHICS-COLOUR:MAKE PDF--GRAPHICS-STYLE:MAKE ;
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
STRUCTURE path OPAQUE DERIVE addr
   FIELD parts ^VEC:vector<element>
   FIELD current bool
   FIELD cx r
   FIELD cy r
   FIELD sx r
   FIELD sy r
   FIELD clip n
;STRUCTURE
: NEW ( ^ARENA:arena -- ^path )
   {: a:^ :} a ARENA:ALLOCATOR [type] path ALLOC:NEW {: p:^ :}
   a ARENA:ALLOCATOR 0 [type] element VEC:NEW p PATH-PARTS !
   false p PATH-CURRENT ! 0 p PATH-CLIP ! p ;
: COUNT ( ^path -- n ) PATH-PARTS @ VEC:COUNT ;
: ELEMENT ( ^path n -- ^element ) {: p:^ idx:n :} p PATH-PARTS @ idx VEC:AT ;
: CLIP ( ^path -- n ) PATH-CLIP @ ;
private
: NEED-CURRENT ( ^path -- ) PATH-CURRENT @ 0= if PDF:E-SYNTAX throw then ;
: ADD ( element ^path -- ) PATH-PARTS @ VEC:PUSH ! ;
: AT! ( r r ^path -- )
   {: x:r y:r p:^ :} x p PATH-CX ! y p PATH-CY ! true p PATH-CURRENT ! ;
: START ( r r ^path -- )
   {: x:r y:r p:^ :}
   construct segment move x y 0.0 0.0 0.0 0.0 PDF--GRAPHICS-ELEMENT:MAKE p ADD
   x y p AT! x p PATH-SX ! y p PATH-SY ! ;
: LINE ( r r ^path -- )
   {: x:r y:r p:^ :} p NEED-CURRENT
   construct segment line x y 0.0 0.0 0.0 0.0 PDF--GRAPHICS-ELEMENT:MAKE p ADD x y p AT! ;
: CURVE ( r r r r r r ^path -- )
   {: x1:r y1:r x2:r y2:r x3:r y3:r p:^ :} p NEED-CURRENT
   construct segment cubic x1 y1 x2 y2 x3 y3 PDF--GRAPHICS-ELEMENT:MAKE p ADD x3 y3 p AT! ;
: CLOSE-PATH ( ^path -- )
   {: p:^ :} p NEED-CURRENT
   construct segment close 0.0 0.0 0.0 0.0 0.0 0.0 PDF--GRAPHICS-ELEMENT:MAKE p ADD
   p PATH-SX @ p PATH-SY @ p AT! ;
: CLEAR ( ^path -- )
   {: p:^ :} p PATH-PARTS @ 0 VEC:RESIZE-N false p PATH-CURRENT ! 0 p PATH-CLIP ! ;
: COUNT= ( ^PDF-CONTENT:operands n -- )
   swap PDF-CONTENT:OPERANDS# <> if PDF:E-SYNTAX throw then ;
: NUM ( ^PDF-CONTENT:operands n -- r )
   PDF-CONTENT:OPERAND {: raw:str kind:PDF:token-kind :}
   kind MATCH PDF:token-kind
      word OF raw PDF:REAL ENDOF
      eof OF PDF:E-SYNTAX throw ENDOF name OF PDF:E-SYNTAX throw ENDOF
      literal OF PDF:E-SYNTAX throw ENDOF hex-string OF PDF:E-SYNTAX throw ENDOF
      array-open OF PDF:E-SYNTAX throw ENDOF array-close OF PDF:E-SYNTAX throw ENDOF
      dict-open OF PDF:E-SYNTAX throw ENDOF dict-close OF PDF:E-SYNTAX throw ENDOF
   ;MATCH ;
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
: STEP ( str ^PDF-CONTENT:operands matrix ^style ^path [ ^path ^style matrix n -- ] -- bool )
   {: op:str o:^ m:matrix g:^ p:^ sink :}
   op s" m" STR:= if o 2 COUNT= o 0 m PT p START true exit then
   op s" l" STR:= if o 2 COUNT= o 0 m PT p LINE true exit then
   op s" c" STR:= if o 6 COUNT= o 0 m PT o 2 m PT o 4 m PT p CURVE true exit then
   op s" v" STR:= if o 4 COUNT= p NEED-CURRENT p PATH-CX @ p PATH-CY @ o 0 m PT o 2 m PT p CURVE true exit then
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
