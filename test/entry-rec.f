\ entry-rec.f - XREF:ENTRY-REC answers as a scan of the records does: the oldest
\ named record entering at an entry, -1 for none. Each check asks it for every
\ record's entry, a quotation's and one more, after appends, a does> word, an
\ EXPORT alias, and a caught failed text whose cut slots are appended again.
\ `compile,` of a quotation no named word enters is E-NAMELESS-WORD.

require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/hashmap.f

package ENTRY-REC-SOURCE
public
: SOURCE-WORD ( -- n ) 7 ;
;package

package ENTRY-REC-TEST
private
CAST: XT>N ( [ R -- S ] -- n )

: SCAN-TABLE ( n -- ^n ) cells HEAP:ALLOCATOR swap ALLOC:BYTES drop CELL-VIEW ;

: SCAN-FREE ( ^n -- ) HEAP:ALLOCATOR swap BYTE-VIEW ALLOC:FREE ;

\ The scan, from public words: per entry, the first named record entering at it.
\ firsts holds a record index plus 1 in its key's slot.
: SCAN-NOTE ( ^n ^n ^n n n -- ) {: keys:^ used:^ firsts:^ cap:n r:n :}
   r XREF-REC {: rec:^ :}
   rec XREF-NAME-LEN 0= if exit then
   keys used cap rec XREF-START HM:PROBE {: s:n :}
   used s cells + @ 0<> if exit then
   rec XREF-START keys s cells + !  -1 used s cells + !  r 1 + firsts s cells + ! ;

: SCAN-AT ( ^n ^n ^n n n -- n ) {: keys:^ used:^ firsts:^ cap:n xt:n :}
   keys used cap xt HM:PROBE {: s:n :}
   used s cells + @ 0= if -1 exit then
   firsts s cells + @ 1 - ;

variable MISSES

: SAME ( n n -- ) <> if 1 MISSES +! then ;

\ Every record's entry, a quotation's and extra answer as the scan does.
: CHECK ( n -- ) {: extra:n :}
   ndict@ 2 * 64 begin 2dup > while 2 * repeat nip {: cap:n :}
   cap SCAN-TABLE {: keys:^ :}  cap SCAN-TABLE {: used:^ :}  cap SCAN-TABLE {: firsts:^ :}
   ndict@ 0 ?do keys used firsts cap i SCAN-NOTE loop
   0 MISSES !
   ndict@ 0 ?do
      i XREF-REC XREF-START {: xt:n :}
      xt XREF:ENTRY-REC  keys used firsts cap xt SCAN-AT  SAME
   loop
   [: 1 + ;] XT>N {: q:n :}
   q XREF:ENTRY-REC  keys used firsts cap q SCAN-AT  SAME
   q XREF:ENTRY-REC  -1 SAME
   extra XREF:ENTRY-REC  keys used firsts cap extra SCAN-AT  SAME
   keys SCAN-FREE  used SCAN-FREE  firsts SCAN-FREE
   MISSES @ 0 T= ;

s" every record before this file's own" T-LABEL
-1 CHECK

: ONE ( -- n ) 1 ;
: TWO ( -- n ) 2 ;
s" records appended since the last answer" T-LABEL
-1 CHECK

: MAKER ( n -- ) create , does> ( -- n ) @ ;
5 MAKER FIVE
s" a word a does> definer made" T-LABEL
-1 CHECK
FIVE 5 T=

EXPORT ENTRY-REC-SOURCE:SOURCE-WORD
s" an EXPORT alias answers its source's record" T-LABEL
' SOURCE-WORD XT>N CHECK
ndict@ 1 - XREF-REC XREF-START  ' SOURCE-WORD XT>N  T=
' SOURCE-WORD XT>N XREF:ENTRY-REC  ndict@ 1 -  < TTRUE

variable CUT-NDICT
variable CUT-XT

public
\ Run inside the failed text, past its definition: the index takes the record
\ the failure cuts.
: CHECK-CUT ( -- )
   ndict@ CUT-NDICT !
   ndict@ 1 - XREF-REC XREF-START CUT-XT !
   -1 CHECK ;
private

s" a failed text's records while they live" T-LABEL
s" : CUT-WORD ( -- n ) 11 ; ENTRY-REC-TEST:CHECK-CUT 73 throw" TEST-EVAL:RC 73 T=
s" : AGAIN-WORD ( -- n ) 12 ;" evaluate-closed
s" the cut slots appended again by new code" T-LABEL
ndict@ CUT-NDICT @ T=
ndict@ 1 - XREF-REC XREF-START CUT-XT @ <> TTRUE
CUT-XT @ CHECK
CUT-XT @ XREF:ENTRY-REC -1 T=

: N>N ( -- EFFECT:type ) EFFECT:EMPTY EFFECT:N EFFECT:IN EFFECT:N EFFECT:OUT ;

: MAKE-NAMELESS ( str -- )
   N>N define-word
   [: 1 + ;] compile,
   postpone ; ;

: HAS ( str -- ) {: s:str :} REJECTION:BUFFER$ s STR:CONTAINS? TTRUE ;

: NAMELESS ( -- n ) [: s" NAMELESS-WORD" MAKE-NAMELESS ;] catch ;
s" compile, of a quotation no named word enters" T-LABEL
REJECTION:CAPTURE
NAMELESS 70 T=
s" error[E-NAMELESS-WORD]" HAS  REJECTION:BUFFER-OFF
;package

T-REPORT
