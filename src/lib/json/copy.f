\ copy.f - COPY-VALUE, one JSON:value into a writer, COPY-EDITED, one copied
\ with members picked by name handed to a body to write, and COPY-MEMBERS, an
\ object's members into an object being written.
\
\ COPY-EDITED walks the value's tokens with a cursor in one loop, counting
\ containers opened minus closed, and stops after the token that brings the
\ count back to 0: a value of any depth copies in constant stack. At a key the
\ pick body sees the name alone; a picked member's value is handed on as the
\ span the cursor skipped, so the cursor passes over the text once. A comma is
\ due before a key, a value or a start exactly when the token written last was
\ a value or an end.

require src/lib/vector.f
require src/lib/heap.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/json/value.f

package JSON

private

: COPY-COMMA ( ^writer bool -- ^writer )
   if WRITE-COMMA then ;

: COPY-KEY ( ^writer ^cursor ^VEC:vector<u8> -- ^writer )
   {: state:^ text:^ :}
   state text DECODED$ WRITE-KEY ;

: COPY-SCALAR ( ^writer ^cursor ^VEC:vector<u8> n -- ^writer )
   {: state:^ text:^ kind:n :}
   kind T-STR = if state text DECODED$ WRITE-STRING exit then
   kind T-INT = kind T-FLOAT = or if
      state RAW-SPAN$ WRITE-RAW exit
   then
   kind T-TRUE = if true WRITE-BOOL exit then
   kind T-FALSE = if false WRITE-BOOL exit then
   WRITE-NULL ;

\ Open a container: the depth one deeper, no comma due.
: COPY-OPEN ( ^writer n n bool -- n bool )
   {: w kind:n depth:n sep:bool :}
   w sep COPY-COMMA
   kind T-OBJ = if WRITE-OBJECT-START else WRITE-ARRAY-START then
   drop depth 1 + false ;

\ Close a container: the depth one shallower, a comma due.
: COPY-CLOSE ( ^writer n n -- n bool )
   {: w kind:n depth:n :}
   w kind T-OBJ-END = if WRITE-OBJECT-END else WRITE-ARRAY-END then
   drop depth 1 - true ;

\ Write the cursor's current token, of kind kind, and answer the new depth
\ and whether a comma is due before the next token.
: COPY-STEP ( n n bool ^writer ^cursor ^VEC:vector<u8> -- n bool )
   {: kind:n depth:n sep:bool w state:^ text:^ :}
   kind T-OBJ = kind T-ARR = or if
      w kind depth sep COPY-OPEN exit
   then
   kind T-OBJ-END = kind T-ARR-END = or if
      w kind depth COPY-CLOSE exit
   then
   kind T-KEY = if
      w sep COPY-COMMA state text COPY-KEY drop depth false exit
   then
   w sep COPY-COMMA state text kind COPY-SCALAR drop depth true ;

\ Whether the token of kind kind is a key the body picks.
: PICKED? ( n ^cursor [ value -- bool ] -- bool )
   {: kind:n state:^ pick :}
   kind T-KEY <> if false exit then
   state NAME-VALUE pick execute ;

: COMMA-DUE? ( ^writer -- bool )
   JW-LAYOUT@ {: indent:n depth:n layout:writer-layout :}
   layout MATCH writer-layout
      fresh OF false ENDOF
      valued OF true ENDOF
      opened OF false ENDOF
      separated OF false ENDOF
      keyed OF false ENDOF
      quoting OF false ENDOF
   ;MATCH ;

\ Hand the member at the cursor's key to edit, the cursor left on its value's
\ last token, and answer whether a comma is due after what edit wrote.
: COPY-EDIT ( ^writer ^cursor [ ^writer value value -- ^writer ] -- bool )
   {: w state:^ edit :}
   w state NAME-VALUE  state NEXT-INNER drop  state TOKEN-VALUE
   edit execute COMMA-DUE? ;

\ Each key or string decodes into the vector, in place of the one before.
: COPY-WALK ( ^writer ^cursor ^VEC:vector<u8> [ value -- bool ] [ ^writer value value -- ^writer ] -- ^writer )
   {: w state:^ text:^ pick edit :}
   0 false begin
      state NEXT-INNER dup state pick PICKED? if
         drop w state edit COPY-EDIT nip
      else -rot w state text COPY-STEP then
   over 0= until drop drop w ;

: KEEP-ALL ( value -- bool )
   {: name :}
   false ;

: WRITE-NONE ( ^writer value value -- ^writer )
   {: name v :} ;

public

\ As COPY-VALUE, but a member at any depth whose name the first body picks
\ goes, name and value, to the second, to write (comma, key, value) or omit.
: COPY-EDITED ( JSON:value ^JSON:writer [ JSON:value -- bool ] [ ^JSON:writer JSON:value JSON:value -- ^JSON:writer ] -- ^JSON:writer )
   {: v w pick edit :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   [: w v [: text pick edit COPY-WALK ;] WITH-CURSOR ;]
   [: text VEC:DELETE ;] finally ;

: COPY-VALUE ( JSON:value ^JSON:writer -- ^JSON:writer )
   [: KEEP-ALL ;] [: WRITE-NONE ;] COPY-EDITED ;

private

: COPY-MEMBER ( ^writer value value -- ^writer )
   {: name v :}
   WRITE-COMMA name [: WRITE-KEY ;] WITH-STRING  v swap COPY-VALUE ;

public

\ Each member of the object value, WRITE-COMMA before each.
: COPY-MEMBERS ( ^JSON:writer JSON:value -- ^JSON:writer )
   [: COPY-MEMBER ;] EACH-MEMBER ;

;package
