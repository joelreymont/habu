\ tsv.f - tab-separated text (package TSV). EACH-LINE runs a quotation on
\ each line, the header (line 1) first, with that line's fields in the
\ caller's vector, emptied before each line, and the line's number.
\ CONTRACT. An LF ends a line, and any text after the last LF is one more
\ line; an empty text has no lines. There is no quoting: every other byte, a
\ CR included, belongs to a field. A line whose field count differs from
\ line 1's throws E-FIELDS, after the lines before it have run, with the
\ text `L:1: expected H tab-separated fields, as the header has, found F in
\ <line>; fix`; the caller adds the path in front.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state, and the fields are
\ spans of the caller's text.

require src/lib/error.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/utf8-scalar.f
require src/lib/reason.f

package TSV
public
-10110 constant E-FIRST
-10119 constant E-LAST
-10110 s" a line whose tab-separated field count differs from the header's"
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

\ Throws E-FIELDS for the line numbered n, the header's count first.
: REJECT ( str n n n -- )
   {: line:str at:n want:n found:n :}
   REASON:OPEN  at 1 REASON:AT  REASON:EXPECTED
   want FMT:INT$ REASON:APPEND
   s"  tab-separated fields, as the header has" REASON:APPEND
   REASON:FOUND  found FMT:INT$ REASON:APPEND
   s"  in " REASON:APPEND  line SHOWN REASON:QUOTE
   REASON:FIX  s" give the line one field per header name" REASON:APPEND
   E-FIELDS REASON:STOP ;

\ Splits the line numbered n, checks its count against the header's (line 1
\ sets it) and runs the quotation; answers the header's count.
: VISIT ( str ^VEC:vector<str> [ ^VEC:vector<str> n -- ] n n -- n )
   {: line:str v:^ q at:n want:n :}
   line v FIELDS
   v VEC:COUNT {: found:n :}
   at 1 = if found else want then {: count:n :}
   found count <> if line at count found REJECT then
   v at q execute  count ;

\ Runs the line that starts at the offset; answers the header's count, the
\ next line's number and its start.
: STEP ( n n n str ^VEC:vector<str> [ ^VEC:vector<str> n -- ] -- n n n )
   {: want:n at:n off:n text:str v:^ q :}
   text STR:LF off STR:SPLIT-NEXT drop {: line:str next:n :}
   line v q at want VISIT  at 1+  next ;

public
\ Runs the quotation on each line with its fields in the vector and its
\ number.
: EACH-LINE ( str ^VEC:vector<str> [ ^VEC:vector<str> n -- ] -- )
   {: text:str v:^ q :}
   0 1 0 begin
      dup text STR:LEN <
   while
      text v q STEP
   repeat
   drop 2drop ;
;package
