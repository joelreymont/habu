\ check-public-api-test.f - CHECK's public word list is the checker's API.
\ A public word added without this list fails the test.

require src/lib/test/assert.f
require src/lib/string.f

package CHECK-PUBLIC-API-TEST

variable WID
variable SEEN
variable BAD

private

\ The frozen public names, one line each, sorted.
: EXPECTED$ ( -- str )
   s" DEFINITION
ENTRY!
FACTS-MISREADS
IMM-EFFECT
IMM-ENTRY
IMM-NONE
IMM-ROOTS
IMM-UNREAD
IMM-WRITES
MULTI-ERR-BEGIN
MULTI-ERR-END
RES-STEPS
SCOPE-CODE-KIND
SCOPE-ENTRIES!
SCOPE-WORD$
SCOPED
" ;

: NAME-SEEN? ( str -- bool ) {: want:str :}
   0 SEEN !
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec XREF-WORDLIST WID @ = IF
         rec XREF-NAME$ want STR:=CI IF -1 SEEN ! THEN
      THEN
   loop
   SEEN @ ;

: CHECK-LINE ( str -- ) {: line:str :}
   line STR:LEN 0<> IF
      line NAME-SEEN? 0= IF 1 BAD +! THEN
   THEN ;

: EACH-PUBLIC ( -- )
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec XREF-WORDLIST WID @ = IF
         1 SEEN +!
      THEN
   loop ;

public

: RUN ( -- )
   T-RESET
   s" CHECK is a package" T-LABEL
   s" CHECK" BOOT:NAMESPACE-WL XREF-FIND-WL MATCH nullable
      none OF 0 0= TTRUE ENDOF
      some OF XREF-PKG-PUBLIC WID ! 0 0= TTRUE ENDOF
   ;MATCH
   s" every frozen public word is still public" T-LABEL
   0 BAD !
   EXPECTED$ 10 ['] CHECK-LINE STR:EACH-SPLIT
   BAD @ 0= TTRUE
   s" the public list has not grown" T-LABEL
   0 SEEN !
   EACH-PUBLIC
   SEEN @ 16 = TTRUE
   T-REPORT ;

;package

CHECK-PUBLIC-API-TEST:RUN
