\ An uncoloured Type3 charproc that describes one winding-filled vector
\ outline. The charproc is a PDF content stream, never executable PostScript.
\ Keep only declared glyph metadata across visits; do not keep a display list.
require src/lib/pdf.f
require src/lib/pdf-content.f
require src/lib/pdf-graphics.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/fmath.f
require src/lib/font.f

package PDF-TYPE3
public
STRUCTURE glyph OPAQUE DERIVE addr
   FIELD ref PDF:reference
   FIELD width r
   FIELD x0 n
   FIELD y0 n
   FIELD x1 n
   FIELD y1 n
   FIELD ready bool
   FIELD ink bool
;STRUCTURE
private
STRUCTURE pass DERIVE addr
   FIELD glyph ^glyph
   FIELD path ^PDF-GRAPHICS:path
   FIELD style PDF-GRAPHICS:style
   FIELD ctm PDF-GRAPHICS:matrix
   FIELD stack ^VEC:vector<PDF-GRAPHICS:matrix>
   FIELD operands ^PDF-CONTENT:operands
   FIELD scalar ^VEC:vector<u8>
   FIELD decimal ^PDF:decimal
   FIELD first bool
   FIELD filled bool
   FIELD ink bool
;STRUCTURE
: INTEGER ( r -- n )
   {: value:r :} value FMATH:FINITE? 0= if PDF:E-SYNTAX throw then
   value f>s dup s>f value f= 0= if drop PDF:E-STREAM-FORM throw then ;
: NUM ( ^PDF-CONTENT:operands n -- r ) PDF-CONTENT:NUMBER ;
: HEADER ( ^pass ^PDF-CONTENT:operands -- )
   {: p:^ o:^ :} p PASS-GLYPH @ {: g:^ :}
   o 0 NUM g GLYPH-WIDTH @ f= o 1 NUM 0.0 f= and 0= if PDF:E-SYNTAX throw then
   o 2 NUM INTEGER {: x0:n :} o 3 NUM INTEGER {: y0:n :}
   o 4 NUM INTEGER {: x1:n :} o 5 NUM INTEGER {: y1:n :}
   x0 x1 > y0 y1 > or if PDF:E-SYNTAX throw then
   x0 g GLYPH-X0 ! y0 g GLYPH-Y0 ! x1 g GLYPH-X1 ! y1 g GLYPH-Y1 !
   false p PASS-FIRST ! ;
: MAT ( ^PDF-CONTENT:operands -- PDF-GRAPHICS:matrix )
   {: o:^ :} o 0 NUM o 1 NUM o 2 NUM o 3 NUM o 4 NUM o 5 NUM PDF--GRAPHICS-MATRIX:MAKE ;
\ Reject uncertain glyphs conservatively: every point of the Bezier
\ control hull must lie in the declared d1 box. Then the painted outline
\ cannot extend beyond the box reported to the layout/visibility visitor.
: CHECKED-POINT ( r r ^glyph -- r r )
   {: x:r y:r g:^ :}
   x g GLYPH-X0 @ s>f f>= x g GLYPH-X1 @ s>f f<= and
   y g GLYPH-Y0 @ s>f f>= and y g GLYPH-Y1 @ s>f f<= and 0= if PDF:E-STREAM-FORM throw then x y ;
: EMIT ( ^PDF-GRAPHICS:path ^glyph ^u8 [ r r r r r r FONT:outline-op ^u8 -- ] -- )
   {: path:^ g:^ ctx:^ sink :}
   path PDF-GRAPHICS:COUNT 0 ?do path i PDF-GRAPHICS:ELEMENT {: e:^ :}
      e PDF--GRAPHICS-ELEMENT:KIND @ MATCH PDF-GRAPHICS:segment
         move OF e PDF--GRAPHICS-ELEMENT:X1 @ e PDF--GRAPHICS-ELEMENT:Y1 @ g CHECKED-POINT 0.0 0.0 0.0 0.0 FONT-OUTLINE--OP:MOVE ENDOF
         line OF e PDF--GRAPHICS-ELEMENT:X1 @ e PDF--GRAPHICS-ELEMENT:Y1 @ g CHECKED-POINT 0.0 0.0 0.0 0.0 FONT-OUTLINE--OP:LINE ENDOF
         cubic OF e PDF--GRAPHICS-ELEMENT:X1 @ e PDF--GRAPHICS-ELEMENT:Y1 @ g CHECKED-POINT
            e PDF--GRAPHICS-ELEMENT:X2 @ e PDF--GRAPHICS-ELEMENT:Y2 @ g CHECKED-POINT
            e PDF--GRAPHICS-ELEMENT:X3 @ e PDF--GRAPHICS-ELEMENT:Y3 @ g CHECKED-POINT FONT-OUTLINE--OP:CUBIC ENDOF
         close OF 0.0 0.0 0.0 0.0 0.0 0.0 FONT-OUTLINE--OP:CLOSE ENDOF
      ;MATCH ctx sink execute
   loop ;
: PAINT ( ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n ^pass ^u8 [ r r r r r r FONT:outline-op ^u8 -- ] -- )
   {: path:^ style:^ m:PDF-GRAPHICS:matrix flags:n p:^ ctx:^ sink :}
   flags 2 <> p PASS-FILLED @ or path PDF-GRAPHICS:CLIP 0<> or if PDF:E-STREAM-FORM throw then
   true p PASS-FILLED ! path PDF-GRAPHICS:COUNT 0<> p PASS-INK !
   path p PASS-GLYPH @ ctx sink EMIT ;
: PATH-OP? ( str -- bool )
   {: op:str :} op s" m" STR:= op s" l" STR:= or op s" c" STR:= or
   op s" v" STR:= or op s" y" STR:= or op s" re" STR:= or op s" h" STR:= or
   op s" f" STR:= or op s" F" STR:= or ;
: ARITY ( str -- n )
   {: op:str :}
   op s" d1" STR:= op s" cm" STR:= or if 6 exit then
   op s" q" STR:= op s" Q" STR:= or if 0 exit then
   op PATH-OP? if op PDF-GRAPHICS:ARITY exit then PDF:E-STREAM-FORM throw ;
: OP ( str ^PDF-CONTENT:stream ^pass ^u8 [ r r r r r r FONT:outline-op ^u8 -- ] -- )
   {: op:str s:^ p:^ ctx:^ sink :}
   op ARITY s PDF-CONTENT:STREAM# <> if PDF:E-SYNTAX throw then
   p PASS-OPERANDS @ {: o:^ :}
   s o p PASS-SCALAR @ p PASS-DECIMAL @ PDF-CONTENT:NUMBER-OPERANDS
   p PASS-FIRST @ if op s" d1" STR:= 0= if PDF:E-STREAM-FORM throw then p o HEADER exit then
   op s" q" STR:= if p PASS-CTM @ p PASS-STACK @ VEC:PUSH ! exit then
   op s" Q" STR:= if p PASS-STACK @ {: stack:^ :}
      stack VEC:COUNT dup 0= if drop PDF:E-SYNTAX throw then 1- {: n:n :}
      stack n VEC:AT @ p PASS-CTM ! stack n VEC:RESIZE-N exit then
   op s" cm" STR:= if p PASS-CTM @ o MAT PDF-GRAPHICS:PRODUCT p PASS-CTM ! exit then
   p PASS-FILLED @ if PDF:E-STREAM-FORM throw then
   op o p PASS-CTM @ p PASS-STYLE p PASS-PATH @ [: p ctx sink PAINT ;] PDF-GRAPHICS:STEP 0= if PDF:E-STREAM-FORM throw then ;
: IN ( ^PDF:index ^glyph ^u8 [ r r r r r r FONT:outline-op ^u8 -- ] ^ARENA:arena -- )
   {: ix:^ g:^ ctx:^ sink a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al [type] pass ALLOC:NEW {: p:^ :}
   g p PASS-GLYPH ! a PDF-GRAPHICS:NEW p PASS-PATH ! PDF-GRAPHICS:DEFAULT p PASS-STYLE !
   PDF-GRAPHICS:IDENTITY p PASS-CTM ! al 0 [type] PDF-GRAPHICS:matrix VEC:NEW p PASS-STACK !
   a PDF-CONTENT:OPERANDS p PASS-OPERANDS ! al VEC:NEW-BYTES p PASS-SCALAR ! a PDF:DECIMAL p PASS-DECIMAL !
   true p PASS-FIRST !
   ix g GLYPH-REF @ [: p ctx sink OP ;] a PDF-CONTENT:FORM-OPERATORS-IN
   p PASS-FIRST @ p PASS-STACK @ VEC:COUNT 0<> or p PASS-PATH @ PDF-GRAPHICS:COUNT 0<> or if PDF:E-SYNTAX throw then
   p PASS-INK @ g GLYPH-INK ! true g GLYPH-READY ! ;
public
: NEW ( PDF:reference r ^ARENA:arena -- ^glyph )
   {: ref:PDF:reference width:r a:^ :}
   a ARENA:ALLOCATOR [type] glyph ALLOC:NEW {: g:^ :} ref g GLYPH-REF ! width g GLYPH-WIDTH ! g ;
: OUTLINE ( ^PDF:index ^glyph ^u8 [ r r r r r r FONT:outline-op ^u8 -- ] ^ARENA:arena -- )
   {: ix:^ g:^ ctx:^ sink a:^ :}
   a ARENA:RESET ix g ctx sink a IN ;
: BOUNDS ( ^PDF:index ^glyph ^ARENA:arena -- n n n n n bool )
   {: ix:^ g:^ a:^ :}
   g GLYPH-READY @ 0= if ix g NULL-PTR [: 2drop 2drop 2drop 2drop ;] a OUTLINE then
   g GLYPH-X0 @ g GLYPH-Y0 @ g GLYPH-X1 @ g GLYPH-Y1 @ 1000 g GLYPH-INK @ ;
;package
