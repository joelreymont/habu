\ ndict-count.f - one load defines 200,000 words, and the first, the 131,073rd
\ and the last are each found by name at their own record.

require src/lib/test/assert.f
require src/habu/xref.f

package NDICT-COUNT-TEST

200000 constant WORDS
1000 constant CHUNK-WORDS             \ the words one evaluate defines
12 constant STRIDE                    \ the bytes of `: W000000 ; `
create TXT  CHUNK-WORDS STRIDE * allot

: DIGITS$ ( -- str ) s" 0123456789" ;

\ Writes `: W` and word k's six digits, then ` ; `, as entry at of TXT.
: ENTRY ( n n -- ) {: k:n at:n :}
   TXT at STRIDE * + {: d:^ :}
   s" : W000000 ; " {: s:str :}
   STRIDE 0 do  s STR:DATA i + c@  d i + c!  loop
   k  6 0 do  dup 10 mod DIGITS$ STR:DATA + c@  d 8 i - + c!  10 /  loop drop ;

: CHUNK ( n -- ) {: first:n :}
   CHUNK-WORDS 0 do  first i +  i ENTRY  loop
   TXT CHUNK-WORDS STRIDE * >str evaluate-closed ;

: FOUND-AT ( str n -- ) {: s:str at:n :}
   s XREF-FIND-CURRENT-INDEX at T= ;

public

: RUN ( -- )
   T-RESET
   ndict@ {: first:n :}
   WORDS 0 do  i CHUNK  CHUNK-WORDS +loop
   s" every definition has a record" T-LABEL
   ndict@ first - WORDS T=
   s" the first, the 131,073rd and the last are found by name" T-LABEL
   s" W000000" first FOUND-AT
   s" W131072" first 131072 + FOUND-AT
   s" W199999" first 199999 + FOUND-AT
   T-REPORT ;

;package

NDICT-COUNT-TEST:RUN
