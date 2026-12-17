\ tsv.f - tab-separated text (package TSV). EACH-LINE checks that line 1 of
\ a text is the header given, then runs a quotation on each later line with
\ that line's fields in a vector, emptied before each line, and its number.
\ READ-FILE runs EACH-LINE on the file at a path and a check that may refuse
\ a line, throwing the caller's error code.
\ WRITE-FIELD and WRITE-LINE-END append a line to a byte vector.
\ CONTRACT. An LF ends a line, and any text after the last LF is one more
\ line; a tab ends a field. In a field `\\`, `\t` and `\n` stand for a
\ backslash, a tab and an LF, and every byte but a backslash, a CR
\ included, for itself. Line 1 is compared with the header byte for byte,
\ escapes unread. An empty text, a line 1 that differs from the header, a
\ later line whose field count differs from the header's and a backslash
\ that starts none of the three escapes throw E-FIELDS, after the lines
\ before it have run; line 1 never reaches the quotation, so the first line
\ it sees is numbered 2.
\ Every E-FIELDS text starts `<name>:<line>:<col>: `, the name being the
\ source the caller gives and col that of the first differing field of a
\ line 1, of a bad escape's backslash, else 1.
\ READ-FILE throws the caller's code where EACH-LINE throws E-FIELDS, its
\ text unchanged, with `<path>: no such file` for a path that names nothing,
\ `<path>: ` and the caught code's text for a read that throws, and
\ `<path>:<line>: ` and the check's text for a line the check refuses.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state; a field is a span
\ of the caller's text or, where it holds an escape, of bytes EACH-LINE
\ appends to the caller's byte vector. A field lasts while the text lasts and
\ the vector's block neither moves nor shrinks; EACH-LINE may move it only
\ before line 2, so a later call on the same vector can end the fields of an
\ earlier one. A field READ-FILE lends lasts while its two vectors last and
\ their blocks neither move nor shrink. The vector of fields EACH-LINE
\ deletes on every exit.

require src/lib/error.f
require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/utf8-scalar.f
require src/lib/reason.f
require src/lib/fs.f

package TSV
public
-10110 constant E-FIRST
-10119 constant E-LAST
-10110 s" a line whose tab-separated fields do not fit the expected header or hold a bad escape"
   ERROR:CODE E-FIELDS
private

$5C constant BACKSLASH

\ Empties the vector, then pushes each field of the line.
: FIELDS ( str ^VEC:vector<str> -- )
   {: line:str v:^ :}
   v 0 VEC:RESIZE
   line STR:TAB [: v VEC:PUSH ! ;] STR:EACH-SPLIT ;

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
   s" the header " REASON:APPEND  head REASON:SHOWN REASON:QUOTE
   REASON:FOUND  s" an empty text" REASON:APPEND
   REASON:FIX  s" start the text with the header" REASON:APPEND
   E-FIELDS REASON:STOP ;

\ Throws E-FIELDS for the text named first, whose line 1 is the second
\ span, quoting both spans from the first field where they differ.
: REJECT-HEADER ( str str str -- )
   {: name:str line:str head:str :}
   line head FIELD-START {: off:n :}
   name 1 off 1+ PLACE  REASON:EXPECTED  s" the header's " REASON:APPEND
   head off FROM REASON:SHOWN REASON:QUOTE
   REASON:FOUND  line off FROM REASON:SHOWN REASON:QUOTE
   REASON:FIX  s" make line 1 the header" REASON:APPEND
   E-FIELDS REASON:STOP ;

\ Throws E-FIELDS for the line numbered n, the header's count first.
: REJECT ( str str n n n -- )
   {: name:str line:str at:n want:n found:n :}
   name at 1 PLACE  REASON:EXPECTED
   want FMT:INT$ REASON:APPEND
   s"  tab-separated fields, as the header has" REASON:APPEND
   REASON:FOUND  found FMT:INT$ REASON:APPEND
   s"  in " REASON:APPEND  line REASON:SHOWN REASON:QUOTE
   REASON:FIX  s" give the line one field per header name" REASON:APPEND
   E-FIELDS REASON:STOP ;

\ Throws E-FIELDS for the escape, at the column given of the line numbered n.
: REJECT-ESCAPE ( str n n str -- )
   {: name:str at:n col:n esc:str :}
   name at col PLACE  REASON:EXPECTED
   s" `\\`, `\t` or `\n`" REASON:APPEND
   REASON:FOUND  esc REASON:SHOWN REASON:QUOTE
   REASON:FIX  s" write a backslash as `\\`" REASON:APPEND
   E-FIELDS REASON:STOP ;

\ The byte an escape's letter stands for; -1 for any other.
: UNESCAPED ( n -- n )
   {: c:n :}
   c BACKSLASH = if BACKSLASH exit then
   c [char] t = if STR:TAB exit then
   c [char] n = if STR:LF exit then
   -1 ;

\ The byte after the offset, -1 when none.
: AFTER ( str n -- n )
   {: s:str j:n :}
   j 1+ s STR:LEN < if s STR:DATA j 1+ + c@ exit then
   -1 ;

\ The backslash at the offset and the whole character after it, if any.
: ESCAPE-AT ( str n -- str )
   {: s:str j:n :}
   j 1+ s STR:LEN = if s j 1 STR:SLICE exit then
   s j  s j 1+ UTF8:SUBPART-END j -  STR:SLICE ;

\ Appends the bytes the field stands for to the buffer and answers them; the
\ field starts at the offset of the line numbered n.
: DECODE-FIELD ( str str n n ^VEC:vector<u8> -- str )
   {: name:str s:str at:n off:n buf:^ :}
   buf VEC:COUNT {: start:n :}
   0 begin dup s STR:LEN < while
      {: j:n :}
      s STR:DATA j + c@ {: c:n :}
      c BACKSLASH = if
         s j AFTER UNESCAPED {: b:n :}
         b 0 < if
            name at off j + 1+  s j ESCAPE-AT  REJECT-ESCAPE
         then
         b >U8 buf VEC:PUSH c!  j 2 +
      else
         c buf VEC:PUSH c!  j 1+
      then
   repeat drop
   buf VEC:BYTES start FROM ;

\ Decodes the escaped fields of the line numbered n into the buffer.
: DECODE ( str n ^VEC:vector<str> ^VEC:vector<u8> -- )
   {: name:str at:n v:^ buf:^ :}
   0 v VEC:COUNT 0 ?do
      {: off:n :}
      v i VEC:AT @ {: s:str :}
      s BACKSLASH STR:COUNT-CHAR 0<> if
         name s at off buf DECODE-FIELD  v i VEC:AT !
      then
      off s STR:LEN + 1+
   loop drop ;

: VISIT ( str str ^VEC:vector<str> ^VEC:vector<u8> [ ^VEC:vector<str> n -- ] n n -- )
   {: name:str line:str v:^ buf:^ q at:n want:n :}
   line v FIELDS
   v VEC:COUNT {: found:n :}
   found want <> if name line at want found REJECT then
   name at v buf DECODE
   v at q execute ;

\ Runs the line numbered n that starts at the offset; answers the next
\ line's number and start.
: STEP ( n n str str ^VEC:vector<str> ^VEC:vector<u8> [ ^VEC:vector<str> n -- ] n -- n n )
   {: at:n off:n text:str name:str v:^ buf:^ q want:n :}
   text STR:LF off STR:SPLIT-NEXT drop {: line:str next:n :}
   name line v buf q at want VISIT  at 1+  next ;

\ Runs the lines from line 2, which starts at the offset.
: ROWS ( str str ^VEC:vector<str> ^VEC:vector<u8> [ ^VEC:vector<str> n -- ] n n -- )
   {: text:str name:str v:^ buf:^ q want:n off:n :}
   2 off begin
      dup text STR:LEN <
   while
      text name v buf q want STEP
   repeat
   2drop ;

\ The letter of the escape that writes the byte; 0 for a byte written as is.
: ESCAPE ( n -- n )
   {: b:n :}
   b BACKSLASH = if BACKSLASH exit then
   b STR:TAB = if [char] t exit then
   b STR:LF = if [char] n exit then
   0 ;

\ Throws the code with the text begun, `: ` and the reason.
: REFUSE ( str n -- )
   {: why:str code:n :}
   s" : " REASON:APPEND  why REASON:APPEND  code REASON:STOP ;

\ Appends the file at the path to the vector; a read that throws, or a path
\ that names nothing, throws the code.
: LOAD ( str n ^VEC:vector<u8> -- )
   {: path:str code:n file:^ :}
   [: path file FS:READ-FILE+ ;] catch {: c:n :}
   c REASON:CAUGHT$ {: why:str :}
   REASON:OPEN  path REASON:APPEND
   c 0<> if why code REFUSE then
   0= if s" no such file" code REFUSE then ;

\ Runs the check on the line numbered n; a text it answers throws the code.
: CHECK ( ^VEC:vector<str> n str n [ ^VEC:vector<str> n -- option<str> ] -- )
   {: v:^ at:n path:str code:n q :}
   v at q execute MATCH option
      none OF ENDOF
      some OF
         {: why:str :}
         REASON:OPEN  path REASON:APPEND  s" :" REASON:APPEND
         at FMT:INT$ REASON:APPEND  why code REFUSE
      ENDOF
   ;MATCH ;

public
\ Takes the text, the name of its source, the header, its names separated
\ by tabs, and the vector escaped fields are decoded into.
: EACH-LINE ( str str str ^VEC:vector<u8> [ &^VEC:vector<str> n -- ] -- )
   {: text:str name:str head:str buf:^ q :}
   text STR:LF 0 STR:SPLIT-NEXT drop {: line:str off:n :}
   text STR:LEN 0= if name head REJECT-EMPTY then
   line head STR:= 0= if name line head REJECT-HEADER then
   head STR:TAB STR:COUNT-CHAR 1+ {: want:n :}
   text BACKSLASH STR:COUNT-CHAR 0<> if
      buf  buf VEC:COUNT text STR:LEN +  VEC:RESERVE-N
   then
   HEAP:ALLOCATOR 0 [type] str VEC:NEW {: v:^ :}
   [: text name v buf q want off ROWS ;] [: v VEC:DELETE ;] finally ;

\ Takes the path, the header, the code, the file's vector, the decode vector
\ and the check, whose refusal text must not lie in FMT's buffer.
: READ-FILE ( str str n ^VEC:vector<u8> ^VEC:vector<u8> [ &^VEC:vector<str> n -- option<str> ] -- )
   {: path:str head:str code:n file:^ buf:^ q :}
   file VEC:COUNT {: start:n :}
   path code file LOAD
   file VEC:BYTES start FROM {: text:str :}
   [: text path head buf [: path code q CHECK ;] EACH-LINE ;] catch
   {: c:n :}
   c E-FIELDS = if c REASON:TEXT$ code REASON:THROW then
   c 0<> if c throw then ;

\ Appends the field, its backslashes, tabs and LFs escaped, then a tab.
: WRITE-FIELD ( str ^VEC:vector<u8> -- )
   {: s:str out:^ :}
   0 s STR:LEN 0 ?do
      {: from:n :}
      s STR:DATA i + c@ ESCAPE {: e:n :}
      e 0<> if
         s from i from - STR:SLICE out VEC:APPEND
         BACKSLASH out VEC:PUSH c!  e >U8 out VEC:PUSH c!  i 1+
      else from then
   loop
   {: from:n :}
   s from FROM out VEC:APPEND
   STR:TAB out VEC:PUSH c! ;

\ Ends the line of the fields WRITE-FIELD appended: their last tab becomes
\ an LF. A line has at least one field.
: WRITE-LINE-END ( ^VEC:vector<u8> -- )
   {: out:^ :}
   STR:LF  out out VEC:COUNT 1- VEC:AT c! ;
;package
