\ The complete C2 image authenticates the exact field-loan code entry.
require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/c2-memory.f
require src/habu/xref.f

package C2-FIELD-LOAN-KIND
private
: FIELD-ENTRY ( -- n )
   s" C2-MEM:WITH-FIELD" XREF-FIND MATCH nullable
      none OF s" field-loan entry missing" EXIT-STATUS:FAILURE die ENDOF
      some OF XREF-START ENDOF
   ;MATCH ;
public
: RUN ( -- )
   T-RESET
   s" the real field loan has scope kind 8" T-LABEL
   FIELD-ENTRY scope-kind? 8 T=
   T-REPORT
   s" c2-field-loan-kind: ok" type cr ;
;package

C2-FIELD-LOAN-KIND:RUN
