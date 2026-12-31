\ Page-local PDF text interpreter. Fonts are resolved by the caller; the
\ glyph sink supplies the actual horizontal advance, including character
\ and word spacing but before horizontal scaling. No display list is kept.
require src/lib/pdf-content.f
require src/lib/pdf.f
require src/lib/cursor.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/fmath.f

package PDF-TEXT
public
STRUCTURE matrix DERIVE addr
   FIELD a r
   FIELD b r
   FIELD c r
   FIELD d r
   FIELD e r
   FIELD f r
;STRUCTURE
STRUCTURE text-state DERIVE addr
   FIELD ctm matrix
   FIELD font n
   FIELD size r
   FIELD char-space r
   FIELD word-space r
   FIELD scale r
   FIELD leading r
   FIELD rise r
   FIELD mode n
;STRUCTURE
private
STRUCTURE form OPAQUE DERIVE addr
   FIELD scope str
   FIELD name str
   FIELD ref PDF:reference
   FIELD resources str
   FIELD transform matrix
;STRUCTURE
STRUCTURE page-state DERIVE addr
   FIELD owner ^ARENA:arena
   FIELD forms ^VEC:vector<^form>
   FIELD index ^PDF:index
   FIELD resources str
   FIELD ancestors ^VEC:vector<PDF:reference>
   FIELD cursor ^CURSOR:cursor
   FIELD graphics text-state
   FIELD text-matrix matrix
   FIELD line-matrix matrix
   FIELD stack ^VEC:vector<text-state>
   FIELD glyphs ^VEC:vector<u8>
   FIELD inside bool
;STRUCTURE
: IDENTITY ( -- matrix ) 1.0 0.0 0.0 1.0 0.0 0.0 PDF--TEXT-MATRIX:MAKE ;
: PRODUCT ( matrix matrix -- matrix )
   {: left:matrix right:matrix :}
   left PDF--TEXT-MATRIX:UNMAKE {: a:r b:r c:r d:r e:r f:r :}
   right PDF--TEXT-MATRIX:UNMAKE {: g:r h:r i:r j:r k:r l:r :}
   a g f* c h f* f+ b g f* d h f* f+
   a i f* c j f* f+ b i f* d j f* f+
   a k f* c l f* f+ e f+ b k f* d l f* f+ f f+
   PDF--TEXT-MATRIX:MAKE ;
: MOVE ( matrix r r -- matrix )
   {: m:matrix x:r y:r :}
   m 1.0 0.0 0.0 1.0 x y PDF--TEXT-MATRIX:MAKE PRODUCT ;
public
\ Physical origin of a glyph, including text rise and the current CTM.
: POSITION ( ^text-state matrix -- r r )
   {: g:^ m:matrix :}
   g PDF--TEXT-TEXT--STATE:CTM @ m 0.0 g PDF--TEXT-TEXT--STATE:RISE @ MOVE PRODUCT
   PDF--TEXT-MATRIX:UNMAKE {: a:r b:r c:r d:r e:r f:r :} e f ;
private
: COUNT= ( ^PDF-CONTENT:operands n -- )
   swap PDF-CONTENT:OPERANDS# <> if PDF:E-SYNTAX throw then ;
: KIND ( PDF:token-kind -- n )
   MATCH PDF:token-kind
      eof OF 0 ENDOF word OF 1 ENDOF name OF 2 ENDOF literal OF 3 ENDOF
      hex-string OF 4 ENDOF array-open OF 5 ENDOF array-close OF 6 ENDOF
      dict-open OF 7 ENDOF dict-close OF 8 ENDOF
   ;MATCH ;
: NUM ( ^PDF-CONTENT:operands n -- r )
   PDF-CONTENT:OPERAND {: raw:str kind:PDF:token-kind :}
   kind KIND 1 <> if PDF:E-SYNTAX throw then raw PDF:REAL ;
: MAT ( ^PDF-CONTENT:operands -- matrix )
   {: o:^ :} o 6 COUNT=
   o 0 NUM o 1 NUM o 2 NUM o 3 NUM o 4 NUM o 5 NUM PDF--TEXT-MATRIX:MAKE ;
: NEW ( ^PDF:index str ^VEC:vector<PDF:reference> ^VEC:vector<^form> ^ARENA:arena ^ARENA:arena -- ^page-state )
   {: ix:^ resources:str ancestors:^ forms:^ owner:^ a:^ :}
   a ARENA:ALLOCATOR [type] page-state ALLOC:NEW {: s:^ :}
   ix s PAGE-STATE-INDEX ! resources s PAGE-STATE-RESOURCES ! ancestors s PAGE-STATE-ANCESTORS !
   forms s PAGE-STATE-FORMS ! owner s PAGE-STATE-OWNER !
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW s PAGE-STATE-CURSOR !
   IDENTITY -1 0.0 0.0 0.0 1.0 0.0 0.0 0 PDF--TEXT-TEXT--STATE:MAKE s PAGE-STATE-GRAPHICS !
   IDENTITY s PAGE-STATE-TEXT-MATRIX ! IDENTITY s PAGE-STATE-LINE-MATRIX !
   a ARENA:ALLOCATOR 0 [type] text-state VEC:NEW s PAGE-STATE-STACK !
   a ARENA:ALLOCATOR VEC:NEW-BYTES s PAGE-STATE-GLYPHS !
   false s PAGE-STATE-INSIDE ! s ;
: SAVE ( ^page-state -- )
   {: s:^ :} s PAGE-STATE-GRAPHICS @ s PAGE-STATE-STACK @ VEC:PUSH ! ;
: RESTORE ( ^page-state -- )
   {: s:^ :} s PAGE-STATE-STACK @ {: stack:^ :}
   stack VEC:COUNT dup 0= if PDF:E-SYNTAX throw then 1- {: idx:n :}
   stack idx VEC:AT @ s PAGE-STATE-GRAPHICS ! stack idx VEC:RESIZE-N ;
: LINE ( ^page-state r r -- )
   {: s:^ x:r y:r :}
   s PAGE-STATE-LINE-MATRIX @ x y MOVE dup s PAGE-STATE-LINE-MATRIX ! s PAGE-STATE-TEXT-MATRIX ! ;
: NEXT-LINE ( ^page-state -- )
   {: s:^ :} s 0.0 s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:LEADING @ fnegate LINE ;
: ADVANCE ( ^page-state r -- )
   {: s:^ dx:r :}
   dx s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:SCALE @ f* {: shift:r :}
   s PAGE-STATE-TEXT-MATRIX @ shift 0.0 MOVE s PAGE-STATE-TEXT-MATRIX ! ;
: SHOW ( ^PDF-CONTENT:operands n ^page-state [ str ^text-state matrix -- r ] -- )
   {: o:^ i:n s:^ sink :}
   s PAGE-STATE-INSIDE @ 0= s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:FONT @ 0< or if PDF:E-SYNTAX throw then
   s PAGE-STATE-GLYPHS @ {: b:^ :} b 0 VEC:RESIZE-N
   o i PDF-CONTENT:OPERAND b PDF-CONTENT:STRING+
   b VEC:BYTES s PAGE-STATE-GRAPHICS s PAGE-STATE-TEXT-MATRIX @ sink execute {: advance:r :}
   advance FMATH:FINITE? 0= if PDF:E-SYNTAX throw then s advance ADVANCE ;
: ARRAY-SHOW ( ^PDF-CONTENT:operands ^page-state [ str ^text-state matrix -- r ] -- )
   {: o:^ s:^ sink :}
   s PAGE-STATE-INSIDE @ 0= s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:FONT @ 0< or if PDF:E-SYNTAX throw then
   o PDF-CONTENT:OPERANDS# {: count:n :} count 2 < if PDF:E-SYNTAX throw then
   o 0 PDF-CONTENT:OPERAND nip KIND 5 <> if PDF:E-SYNTAX throw then
   o count 1- PDF-CONTENT:OPERAND nip KIND 6 <> if PDF:E-SYNTAX throw then
   count 1- 1 ?do
      o i PDF-CONTENT:OPERAND {: raw:str kind:PDF:token-kind :}
      kind KIND {: tag:n :}
      tag 3 = tag 4 = or if o i s sink SHOW
      else tag 1 = if s raw PDF:REAL fnegate 1000.0 f/ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:SIZE @ f* ADVANCE
      else PDF:E-SYNTAX throw then then
   loop ;
: FONT ( ^PDF-CONTENT:operands ^page-state [ str str -- n ] -- )
   {: o:^ s:^ resolve :} s PAGE-STATE-GRAPHICS {: g:^ :} o 2 COUNT=
   o 0 PDF-CONTENT:OPERAND {: raw:str kind:PDF:token-kind :}
   kind KIND 2 <> if PDF:E-SYNTAX throw then
   raw s PAGE-STATE-RESOURCES @ resolve execute dup 0< if PDF:E-REFERENCE throw then g PDF--TEXT-TEXT--STATE:FONT !
   o 1 NUM g PDF--TEXT-TEXT--STATE:SIZE ! ;
: TEXT-OPEN? ( ^page-state -- ) PAGE-STATE-INSIDE @ 0= if PDF:E-SYNTAX throw then ;
: CHECK-END ( ^page-state -- )
   {: s:^ :} s PAGE-STATE-INSIDE @ s PAGE-STATE-STACK @ VEC:COUNT 0<> or if PDF:E-SYNTAX throw then ;
: GET ( str str ^page-state -- str )
   {: raw:str key:str s:^ :}
   s PAGE-STATE-INDEX @ raw key s PAGE-STATE-CURSOR @ PDF:MEMBER ;
: REF= ( PDF:reference PDF:reference -- bool )
   PDF-REFERENCE:UNMAKE {: b:n bg:n :} PDF-REFERENCE:UNMAKE {: a:n ag:n :} a b = ag bg = and ;
: FORM-MATRIX ( str ^page-state -- matrix )
   {: raw:str s:^ :}
   raw STR:LEN 0= if IDENTITY exit then
   s PAGE-STATE-CURSOR @ {: c:^ :}
   s PAGE-STATE-INDEX @ raw c PDF:RESOLVE
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   c PDF:TOKEN drop PDF:REAL c PDF:TOKEN drop PDF:REAL
   c PDF:TOKEN drop PDF:REAL c PDF:TOKEN drop PDF:REAL
   c PDF:TOKEN drop PDF:REAL c PDF:TOKEN drop PDF:REAL
   c PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then PDF--TEXT-MATRIX:MAKE ;

: BBOX-CHECK ( str ^page-state -- )
   {: raw:str s:^ :}
   raw STR:LEN 0= if PDF:E-SYNTAX throw then
   s PAGE-STATE-CURSOR @ {: c:^ :}
   s PAGE-STATE-INDEX @ raw c PDF:RESOLVE
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   c PDF:TOKEN drop PDF:REAL c PDF:TOKEN drop PDF:REAL
   c PDF:TOKEN drop PDF:REAL c PDF:TOKEN drop PDF:REAL {: x0:r y0:r x1:r y1:r :}
   x0 x1 f> y0 y1 f> or if PDF:E-SYNTAX throw then
   c PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then ;
: FORM-CACHE ( str ^page-state -- ^form )
   {: name:str s:^ :} s PAGE-STATE-FORMS @ {: forms:^ :}
   s PAGE-STATE-RESOURCES @ {: scope:str :}
   forms VEC:COUNT 0 ?do
      forms i VEC:AT @ {: old:^ :}
      old FORM-SCOPE @ scope STR:= old FORM-NAME @ name PDF:NAME= and if old unloop exit then
   loop
   scope s" /XObject" s GET name s GET {: raw:str :}
   raw STR:LEN 0= if PDF:E-REFERENCE throw then
   raw s" /Subtype" s GET s" /Form" PDF:NAME= 0= if PDF:E-STREAM-FORM throw then
   raw s" /BBox" s GET s BBOX-CHECK
   raw s" /Resources" s GET dup STR:LEN 0= if drop scope then {: resources:str :}
   raw s" /Matrix" s GET s FORM-MATRIX {: transform:matrix :}
   raw s PAGE-STATE-CURSOR @ PDF:REF-OF {: ref:PDF:reference :}
   s PAGE-STATE-OWNER @ {: a:^ :}
   a ARENA:ALLOCATOR [type] form ALLOC:NEW {: row:^ :}
   scope row FORM-SCOPE ! name a ARENA:COPY row FORM-NAME !
   ref row FORM-REF ! resources row FORM-RESOURCES ! transform row FORM-TRANSFORM !
   row forms VEC:PUSH ! row ;
: FORM-SPEC ( ^PDF-CONTENT:operands ^page-state -- PDF:reference str matrix )
   {: o:^ s:^ :}
   o 1 COUNT= s PAGE-STATE-INSIDE @ if PDF:E-SYNTAX throw then
   o 0 PDF-CONTENT:OPERAND {: name:str kind:PDF:token-kind :}
   kind KIND 2 <> if PDF:E-SYNTAX throw then
   name s FORM-CACHE {: row:^ :} row FORM-REF @ {: ref:PDF:reference :}
   s PAGE-STATE-ANCESTORS @ {: path:^ :}
   path VEC:COUNT 0 ?do path i VEC:AT @ ref REF= if PDF:E-REFERENCE throw then loop
   ref row FORM-RESOURCES @ row FORM-TRANSFORM @ ;
: FORM-IN ( ^page-state PDF:reference str matrix [ str ^PDF-CONTENT:operands ^page-state -- ] ^ARENA:arena -- )
   {: parent:^ ref:PDF:reference resources:str transform:matrix dispatch a:^ :}
   parent PAGE-STATE-INDEX @ {: ix:^ :}
   ix resources parent PAGE-STATE-ANCESTORS @ parent PAGE-STATE-FORMS @ parent PAGE-STATE-OWNER @ a NEW {: s:^ :}
   parent PAGE-STATE-GRAPHICS @ s PAGE-STATE-GRAPHICS !
   s PAGE-STATE-GRAPHICS {: g:^ :}
   g PDF--TEXT-TEXT--STATE:CTM @ transform PRODUCT g PDF--TEXT-TEXT--STATE:CTM !
   ix ref [: s dispatch execute ;] PDF-CONTENT:STREAM-OPERATORS s CHECK-END ;
 : WITH-FORM ( ^PDF-CONTENT:operands ^page-state [ str ^PDF-CONTENT:operands ^page-state -- ] -- )
   {: o:^ s:^ dispatch :}
   o s FORM-SPEC {: ref:PDF:reference resources:str transform:matrix :}
   s PAGE-STATE-ANCESTORS @ {: path:^ :} path VEC:COUNT {: depth:n :}
   ref path VEC:PUSH ! ARENA:NEW {: tmp:^ :}
   [: s ref resources transform dispatch tmp FORM-IN ;]
   [: tmp ARENA:RELEASE path depth VEC:RESIZE-N ;] finally ;
: OP ( str ^PDF-CONTENT:operands ^page-state [ str str -- n ] [ str ^text-state matrix -- r ] -- )
   {: op:str o:^ s:^ resolve sink :}
   s PAGE-STATE-GRAPHICS {: g:^ :}
   op s" q" STR:= if o 0 COUNT= s SAVE exit then
   op s" Q" STR:= if o 0 COUNT= s RESTORE exit then
   op s" cm" STR:= if g PDF--TEXT-TEXT--STATE:CTM @ o MAT PRODUCT g PDF--TEXT-TEXT--STATE:CTM ! exit then
   op s" BT" STR:= if o 0 COUNT= s PAGE-STATE-INSIDE @ if PDF:E-SYNTAX throw then true s PAGE-STATE-INSIDE ! IDENTITY s PAGE-STATE-TEXT-MATRIX ! IDENTITY s PAGE-STATE-LINE-MATRIX ! exit then
   op s" ET" STR:= if o 0 COUNT= s TEXT-OPEN? false s PAGE-STATE-INSIDE ! exit then
   op s" Tf" STR:= if o s resolve FONT exit then
   op s" Tc" STR:= if o 1 COUNT= o 0 NUM g PDF--TEXT-TEXT--STATE:CHAR-SPACE ! exit then
   op s" Tw" STR:= if o 1 COUNT= o 0 NUM g PDF--TEXT-TEXT--STATE:WORD-SPACE ! exit then
   op s" Tz" STR:= if o 1 COUNT= o 0 NUM 100.0 f/ g PDF--TEXT-TEXT--STATE:SCALE ! exit then
   op s" TL" STR:= if o 1 COUNT= o 0 NUM g PDF--TEXT-TEXT--STATE:LEADING ! exit then
   op s" Ts" STR:= if o 1 COUNT= o 0 NUM g PDF--TEXT-TEXT--STATE:RISE ! exit then
   op s" Tr" STR:= if o 1 COUNT= o 0 NUM {: mode:r :} mode 0.0 f< mode 7.0 f> or if PDF:E-SYNTAX throw then mode f>s dup s>f mode f= 0= if PDF:E-SYNTAX throw then g PDF--TEXT-TEXT--STATE:MODE ! exit then
   op s" Tm" STR:= if s TEXT-OPEN? o MAT dup s PAGE-STATE-TEXT-MATRIX ! s PAGE-STATE-LINE-MATRIX ! exit then
   op s" Td" STR:= if s TEXT-OPEN? o 2 COUNT= s o 0 NUM o 1 NUM LINE exit then
   op s" TD" STR:= if s TEXT-OPEN? o 2 COUNT= o 1 NUM {: y:r :} y fnegate g PDF--TEXT-TEXT--STATE:LEADING ! s o 0 NUM y LINE exit then
   op s" T*" STR:= if s TEXT-OPEN? o 0 COUNT= s NEXT-LINE exit then
   op s" Tj" STR:= if o 1 COUNT= o 0 s sink SHOW exit then
   op s" TJ" STR:= if o s sink ARRAY-SHOW exit then
   op s" '" STR:= if s TEXT-OPEN? o 1 COUNT= s NEXT-LINE o 0 s sink SHOW exit then
   op S\" \"" STR:= if s TEXT-OPEN? o 3 COUNT= o 0 NUM g PDF--TEXT-TEXT--STATE:WORD-SPACE ! o 1 NUM g PDF--TEXT-TEXT--STATE:CHAR-SPACE ! s NEXT-LINE o 2 s sink SHOW exit then
   \ Unknown external graphics states or form XObjects can affect text.
   \ Until resolved, report unsupported rather than lose their content.
   op s" Do" STR:= if o s [: resolve sink recurse ;] WITH-FORM exit then
   op s" gs" STR:= if PDF:E-STREAM-FORM throw then ;

: TEXT-IN ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state matrix -- r ] ^ARENA:arena -- )
   {: ix:^ p:^ resolve sink a:^ :}
   a ARENA:ALLOCATOR 0 [type] PDF:reference VEC:NEW {: path:^ :}
   a ARENA:ALLOCATOR 0 [type] ^form VEC:NEW {: forms:^ :}
   ix p PDF-PAGE:RESOURCES @ path forms a a NEW {: s:^ :}
   ix p [: s resolve sink OP ;] PDF-CONTENT:OPERATORS-EACH s CHECK-END ;
public
\ The font resolver maps a borrowed resource name and its current resource dictionary to a stable ID.
\ The synchronous sink sees borrowed decoded glyph bytes and text state;
\ it returns horizontal advance before scaling. No text is retained.
: TEXT-EACH ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state matrix -- r ] -- )
   {: ix:^ p:^ resolve sink :} ARENA:NEW {: a:^ :}
   [: ix p resolve sink a TEXT-IN ;] [: a ARENA:RELEASE ;] finally ;
;package
