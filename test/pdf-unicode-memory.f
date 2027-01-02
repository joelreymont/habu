\ Bounded ToUnicode source spelling and retained destination bytes.
\ Long destination/carry cases deliberately exercise permissive legacy inputs,
\ not the standard's 512-byte destination and last-byte increment limits.
\ A source code longer than four bytes is passed over in constant memory.
require src/lib/pdf-cmap.f
require src/lib/pdf.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/test/assert.f
package PDF-UNICODE-TEST
private
: REPEAT+ ( str n ^VEC:vector<u8> -- )
   {: bytes:str count:n v:^ :} count 0 ?do bytes v VEC:APPEND loop ;
: DECODED ( str n ^ARENA:arena ^ARENA:arena -- n )
   {: raw:str count:n scratch:^ owner:^ :}
   raw owner PDF-CMAP:PARSE {: cmap:^ :}
   scratch ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   cmap S\" \x01" 0 out PDF-CMAP:NEXT 1 T=
   out VEC:COUNT count T= count 0 ?do out i VEC:AT c@ 65 <> if PDF:E-SYNTAX throw then loop
   owner ARENA:PEAK ;
: DEST-PEAK ( str n ^ARENA:arena -- n )
   {: raw:str count:n scratch:^ :} ARENA:NEW {: owner:^ :}
   [: raw count scratch owner DECODED ;] [: owner ARENA:RELEASE ;] finally ;
: DEST-MAP ( n ^VEC:vector<u8> -- str )
   {: count:n v:^ :} v 0 VEC:RESIZE-N
   s" 1 begincodespacerange <00><7F> endcodespacerange 1 beginbfchar <01><" v VEC:APPEND
   s" 0041" count v REPEAT+ s" > endbfchar" v VEC:APPEND v VEC:BYTES ;
: BAD-SOURCE ( str -- n )
   {: raw:str :} ARENA:NEW {: owner:^ :}
   [: raw owner PDF-CMAP:PARSE drop owner ARENA:PEAK ;]
   [: owner ARENA:RELEASE ;] finally ;
: CASES ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: body:^ :}
   1 body DEST-MAP 1 a DEST-PEAK {: small:n :}
   32768 body DEST-MAP 32768 a DEST-PEAK dup ." destination owner peak bytes: " . small T=
   s" 1 begincodespacerange <0000000000><FFFFFFFF> endcodespacerange" BAD-SOURCE {: bad:n :}
   body 0 VEC:RESIZE-N s" 1 begincodespacerange <" body VEC:APPEND
   s" AA" 32768 body REPEAT+ s" ><FFFFFFFF> endcodespacerange" body VEC:APPEND
   body VEC:BYTES BAD-SOURCE dup ." malformed source owner peak bytes: " . bad T= ;
: CARRY ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   s" 1 begincodespacerange <00><7F> endcodespacerange 1 beginbfrange <01><02><0041FFFFFFFF> endbfrange" a PDF-CMAP:PARSE {: m:^ :}
   m S\" \x02" 0 out PDF-CMAP:NEXT 1 T= out VEC:BYTES S\" B\x00\x00" STR:= TTRUE ;
: RUN-IN ( ^ARENA:arena -- )
   {: a:^ :} a CASES a CARRY ;
: RUN ( -- )
   ARENA:NEW {: a:^ :} [: a RUN-IN ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
