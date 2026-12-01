\ tsv.f - tab-separated text (package TSV). EACH-LINE checks that line 1 of
\ a text is the header given, then runs a quotation on each later line with
\ that line's fields in a vector, emptied before each line, and its number.
\ CONTRACT. An LF ends a line, and any text after the last LF is one more
\ line. There is no quoting: every other byte, a CR included, belongs to a
\ field. An empty text, a line 1 that differs from the header byte for byte,
\ and a later line whose field count differs from the header's throw
\ E-FIELDS, after the lines before it have run; line 1 never reaches the
\ quotation, so the first line it sees is numbered 2. Every text thrown
\ starts `<name>:<line>:<col>: `, the name being the source the caller
\ gives and col 1 but on a line 1 that differs from the header, where it
\ is the first differing field's.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state; the fields are
\ spans of the caller's text, in a vector EACH-LINE deletes on every exit.

require src/lib/error.f
require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/utf8-scalar.f
require src/lib/reason.f

package TSV
public
-10110 constant E-FIRST
-10119 constant E-LAST
-10110 s" a line whose tab-separated fields do not fit the expected header"
   ERROR:CODE E-FIELDS
private

\ Empties the vector, then pushes each field of the line.
: FIELDS ( str ^VEC:vector<str> -- )
   {: line:str v:^ :}
   v 0 VEC:RESIZE
   line STR:TAB [: v VEC:PUSH ! ;] STR:EACH-SPLIT ;

\ The line as far as a rejection shows it, and whether that cuts it.
: SHOWN ( str -- str bool )
   {: line:str :}
   line REASON:QUOTE-MOST UTF8:FIT {: k:n :}
   line STR:DATA k >str  k line STR:LEN < ;

\ The span from the offset to the end.
: FROM ( str n -- str )
   {: s:str off:n :}
   s off  s STR:LEN off -  STR:SLICE ;

\ The length of the two spans' common prefix.
: SAME-LEN ( str str -- n )
   {: s:str t:str :}
   0 begin dup s STR:LEN < over t STR:LEN < and while
      dup s STR:DATA + c@  over t STR:DATA + c@  <> if exit then
      1+
   repeat ;

\ The start of the first field where the two spans differ.
: FIELD-START ( str str -- n )
   {: s:str t:str :}
   s t SAME-LEN begin dup 0 > while
      dup 1- s STR:DATA + c@ STR:TAB = if exit then
      1-
   repeat ;

: PLACE ( str n n -- )
   {: name:str at:n col:n :}
   REASON:OPEN  name REASON:APPEND  s" :" REASON:APPEND  at col REASON:AT ;

\ Throws E-FIELDS for the text named first.
: REJECT-EMPTY ( str str -- )
   {: name:str head:str :}
   name 1 1 PLACE  REASON:EXPECTED
   s" the header " REASON:APPEND  head SHOWN REASON:QUOTE
   REASON:FOUND  s" an empty text" REASON:APPEND
   REASON:FIX  s" start the text with the header" REASON:APPEND
   E-FIELDS REASON:STOP ;

\ Throws E-FIELDS for the text named first, whose line 1 is the second
\ span, quoting both spans from the first field where they differ.
: REJECT-HEADER ( str str str -- )
   {: name:str line:str head:str :}
   line head FIELD-START {: off:n :}
   name 1 off 1+ PLACE  REASON:EXPECTED  s" the header's " REASON:APPEND
   head off FROM SHOWN REASON:QUOTE
   REASON:FOUND  line off FROM SHOWN REASON:QUOTE
   REASON:FIX  s" make line 1 the header" REASON:APPEND
   E-FIELDS REASON:STOP ;

\ Throws E-FIELDS for the line numbered n, the header's count first.
: REJECT ( str str n n n -- )
   {: name:str line:str at:n want:n found:n :}
   name at 1 PLACE  REASON:EXPECTED
   want FMT:INT$ REASON:APPEND
   s"  tab-separated fields, as the header has" REASON:APPEND
   REASON:FOUND  found FMT:INT$ REASON:APPEND
   s"  in " REASON:APPEND  line SHOWN REASON:QUOTE
   REASON:FIX  s" give the line one field per header name" REASON:APPEND
   E-FIELDS REASON:STOP ;

\ Splits the line numbered n, checks its count against the header's and
\ runs the quotation.
: VISIT ( str str ^VEC:vector<str> [ ^VEC:vector<str> n -- ] n n -- )
   {: name:str line:str v:^ q at:n want:n :}
   line v FIELDS
   v VEC:COUNT {: found:n :}
   found want <> if name line at want found REJECT then
   v at q execute ;

\ Runs the line numbered n that starts at the offset; answers the next
\ line's number and start.
: STEP ( n n str str ^VEC:vector<str> [ ^VEC:vector<str> n -- ] n -- n n )
   {: at:n off:n text:str name:str v:^ q want:n :}
   text STR:LF off STR:SPLIT-NEXT drop {: line:str next:n :}
   name line v q at want VISIT  at 1+  next ;

\ Runs the lines from line 2, which starts at the offset.
: ROWS ( str str ^VEC:vector<str> [ ^VEC:vector<str> n -- ] n n -- )
   {: text:str name:str v:^ q want:n off:n :}
   2 off begin
      dup text STR:LEN <
   while
      text name v q want STEP
   repeat
   2drop ;

public
\ Takes the text, the name of its source and the header, its names
\ separated by tabs.
: EACH-LINE ( str str str [ ^VEC:vector<str> n -- ] -- )
   {: text:str name:str head:str q :}
   text STR:LF 0 STR:SPLIT-NEXT drop {: line:str off:n :}
   text STR:LEN 0= if name head REJECT-EMPTY then
   line head STR:= 0= if name line head REJECT-HEADER then
   head STR:TAB STR:COUNT-CHAR 1+ {: want:n :}
   HEAP:ALLOCATOR 0 [type] str VEC:NEW {: v:^ :}
   [: text name v q want off ROWS ;] [: v VEC:DELETE ;] finally ;
;package
