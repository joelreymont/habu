\ subject-test.f - a failed SUBJECT:REJECTED? prints its child's stderr. Off on
\ Windows, where src/lib/test/subject.f does not load.
\ Run: bin/hb --load src/lib/test/subject-test.f

require src/lib/string.f
require src/lib/time.f
require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/test/ending.f
HB-TARGET-WINDOWS? 0= [if] require src/lib/test/subject.f [then]

package SUBJECT-TEST

HB-TARGET-WINDOWS? 0= [if]
\ The code is on the inner child's stderr only: no text holds it.
: SBT-SHOWN ( -- )
   s" a failed REJECTED? shows its child's stderr" T-LABEL
   s\" require src/lib/test/subject.f\ns\q SBT-NO-WORD\q 70 s\q absent\q SUBJECT:REJECTED? drop\n"
   {: src:str :}
   src TIME:FOREVER SUBJECT:RUN {: out:str err:str oc :}
   src out err oc EXIT-STATUS:SUCCESS T-ENDING-EXITED=
   out s" E-UNDEFINED" STR:CONTAINS? TTRUE ;
[then]
HB-TARGET-WINDOWS? [if]
: SBT-SHOWN ( -- ) ;
[then]

: SBT-RUN ( -- )
   T-RESET
   SBT-SHOWN
   T-REPORT ;

SBT-RUN

;package
