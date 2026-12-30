\ dictionary-fixture.f - prepare the real dictionary to a requested remaining
\ capacity. Bulk source evaluation is merely cheaper setup; records are still
\ created by the ordinary interpreter, never forged or patched.
require src/core/exit-status.f
require src/lib/memory.f
package DICTIONARY-FIXTURE
private
1000 constant CHUNK-N
15 constant NAME-BYTES
create NAMES CHUNK-N NAME-BYTES * allot
: ENTRY ( n n -- ) {: k:n at:n :}
   NAME-BYTES 0 do s" create J000000 " str> drop i + c@ NAMES at NAME-BYTES * + i + c! loop
   k 6 0 do dup 10 mod s" 0123456789" str> drop + c@ NAMES at NAME-BYTES * 13 + i - + c! 10 / loop drop ;
: CHUNK ( n n -- ) {: first:n k:n :}
   k 0 ?do first i + i ENTRY loop NAMES k NAME-BYTES * >str evaluate-closed ;
public
: LEAVE-FREE ( n -- ) {: free:n :}
   ndict@ {: first:n :} DICT-CAP first - free - {: count:n :}
   free 0< count 0< or if s" dictionary fixture: insufficient free records" EXIT-STATUS:FAILURE die then
   count 0 ?do first i + count i - CHUNK-N min CHUNK CHUNK-N +loop
   DICT-CAP ndict@ - free <> if s" dictionary fixture: wrong free record count" EXIT-STATUS:FAILURE die then ;
;package
