\ caught-text-keeps.f - the code a caught failed text keeps, and the created
\ record a definer's does> acts on after a motion retires records.

require src/core/exit-status.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/test/ending.f
require src/lib/test/subject.f
require src/lib/process.f
require src/lib/time.f

package CRECL-TEST

private

: REC ( str -- ^n )
   XREF-FIND MATCH nullable
      none OF s" caught-text-keeps: subject not found" EXIT-STATUS:FAILURE die ENDOF
      some OF ENDOF
   ;MATCH ;

: REC-START ( str -- n )
   REC XREF-START ;

: REC-INDEX ( str -- n )
   XREF-FIND-CURRENT-INDEX ;

: DEFINED? ( str -- bool )
   XREF-FIND MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

variable P-CP

: PLAIN-CASE ( -- )
   s" : CR-P1 ( -- n ) 1 ;" evaluate-closed
   cp@ P-CP !
   s" a failed text keeps the code of the words whose names it retires" T-LABEL
   s" : CR-P2 ( -- n ) 2 ; : CR-P3 ( -- n ) 3 ; 73 throw" TEST-EVAL:RC 0<> TTRUE
   cp@ P-CP @ > TTRUE
   s" CR-P2" DEFINED? TFALSE
   s" CR-P3" DEFINED? TFALSE
   s" CR-P1" DEFINED? TTRUE
   s" CR-P1" TEST-EVAL:N 1 T= ;

variable U-CP
variable U-NDICT

: REDEFINE-CASE ( -- )
   s" : CR-REUSE ( n -- n ) 1 + ; 73 throw" TEST-EVAL:RC 0<> TTRUE
   cp@ U-CP !
   ndict@ U-NDICT !
   s" a name a failed text defined is defined again in new code and a new record" T-LABEL
   s" : CR-REUSE ( n -- n ) 3 * ;" evaluate-closed
   s" CR-REUSE" REC-START U-CP @ >= TTRUE
   s" CR-REUSE" REC-INDEX U-NDICT @ T=

   s" a caller compiled after the new definition reaches its bytes" T-LABEL
   s" : CR-REUSE-CALL ( n -- n ) CR-REUSE ;" evaluate-closed
   s" 5 CR-REUSE-CALL" TEST-EVAL:N 15 T= ;

\ LASTC-CELL names the record the last create, variable or constant wrote, and
\ a definer's does> gives that record its action. A failed text retires the
\ records it made and an undefine retires one, so a definer run after either
\ must act on its own word, not a retired one. Each program runs in a child.
: LC-EXITS ( str n -- str str ) {: src:str want:n :}
   src TIME:FOREVER SUBJECT:RUN {: out:str err:str oc :}
   src out err oc want T-ENDING-EXITED=
   out err ;

: LC-PRINTS ( str str -- ) {: want:str :}
   0 LC-EXITS {: out:str err:str :}
   err STR:LEN 0 T=
   out want T$= ;

\ The program runs to the end and prints this; the definition it rejects reports
\ on stderr.
: LC-OUT-PRINTS ( str str -- ) {: want:str :}
   0 LC-EXITS drop {: out:str :}
   out want T$= ;

: LASTC-CASE ( -- )
   s" a definer after an evaluate that fails acts on its own word" T-LABEL
   S\" create CR-LC-KEEP 7 ,\n: CR-LC-TRY ( -- n ) [: s\" create CR-LC-GONE 5 , CR-LC-NO-SUCH-WORD\" evaluate-closed ;] catch ;\nCR-LC-TRY drop\n: CR-LC-BEHAVE ( -- ) create 8 , does> ( -- n ) @ ;\nCR-LC-BEHAVE CR-LC-NEW CR-LC-NEW .\n"
   S\" 8\n" LC-OUT-PRINTS

   s" a definer after a definition that fails acts on its own word" T-LABEL
   S\" create CR-LC-KEEP 7 ,\n: CR-LC-BEHAVE ( -- ) create 8 , does> ( -- n ) @ 1 + ;\n: CR-LC-TRY ( -- n ) [: s\" : CR-LC-BAD ( -- ) CR-LC-NO-SUCH-WORD ;\" evaluate-closed ;] catch ;\nCR-LC-TRY drop\nCR-LC-BEHAVE CR-LC-NEW CR-LC-NEW .\n"
   S\" 9\n" LC-OUT-PRINTS

   \ undefine retires a record in place: NDICT stays, the wordlist cell says so.
   s" a definer after an undefine acts on its own word" T-LABEL
   S\" create CR-LC-GONE 7 ,\nundefine CR-LC-GONE\n: CR-LC-BEHAVE ( -- ) create 8 , does> ( -- n ) @ 1 + ;\nCR-LC-BEHAVE CR-LC-NEW CR-LC-NEW . depth .\n"
   S\" 9\n0\n" LC-PRINTS

   s" so does one after an undefine whose body a compiled caller still reaches" T-LABEL
   S\" create CR-LC-GONE 7 ,\n: CR-LC-USE ( -- n ) CR-LC-GONE @ ;\nundefine CR-LC-GONE\n: CR-LC-BEHAVE ( -- ) create 8 , does> ( -- n ) @ 1 + ;\nCR-LC-BEHAVE CR-LC-NEW CR-LC-NEW . CR-LC-USE .\n"
   S\" 9\n7\n" LC-PRINTS ;

public

: RUN ( -- )
   T-RESET
   PLAIN-CASE
   REDEFINE-CASE
   LASTC-CASE
   T-REPORT ;

;package

CRECL-TEST:RUN
