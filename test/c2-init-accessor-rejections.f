\ Generated initialized-field words keep their receiver and value boundaries
\ through ordinary source evaluation.
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/subject.f
require test/c2-init-accessors.f

package C2-INIT-ACCESSOR-REJECTIONS
private

: SRC$ ( str -- str )
   SB-RESET S\" require test/c2-init-accessors.f\n" SB-APPEND SB-APPEND SB$ ;

public

: RUN ( -- )
   T-RESET
   \ A declaration's rejection is thrown inside its transaction and rendered by
   \ the runner that wraps it before the code is rethrown, so it exits 70.
   s" an open-width field cannot derive initialized accessors" T-LABEL
   s" package C2IA STRUCTURE badwidth<a> DERIVE init FIELD value a FIELD tail n ;STRUCTURE ;package"
      70 s" error[E-BAD-DECLARATION]: bad structure declaration `badwidth`" SUBJECT:REJECTED? TTRUE
   s" invalid width reports the fixed-cell requirement" T-LABEL
   SUBJECT:ERR$ s" canonical fixed-cell record" STR:CONTAINS? TTRUE
   s" an accessor name a private word holds is rejected" T-LABEL
   s" package C2IA private : PO-A@ ( -- n ) 1 ; STRUCTURE po OPAQUE DERIVE init FIELD a n FIELD b n ;STRUCTURE ;package"
      70 s" error[E-BAD-DECLARATION]: bad structure declaration `po`" SUBJECT:REJECTED? TTRUE
   s" a getter requires its own initialized record" T-LABEL
   s" package C2IA : BAD ( mut-view<a,b,c,init<d,pair>> -- mut-view<a,b,c,init<d,pair>> n ) C2IA-SHELF:COUNT@ ; ;package" SRC$
      70 s" error[E-MISMATCH]: `C2IA-SHELF:COUNT@` takes mut-view<" SUBJECT:REJECTED? TTRUE
   s" a scoped field setter keeps the source scopes" T-LABEL
   s" package C2IA : BAD ( mut-view<a,b,c,init<d,shelf<a,b>>> read-view<e,g,u8> -- mut-view<a,b,c,init<d,shelf<a,b>>> ) C2IA-SHELF:SOURCE! ; ;package" SRC$
      70 s" error[E-NONPARAMETRIC-EFFECT]: declared type variables `a` and `e` are unified" SUBJECT:REJECTED? TTRUE
   s" a getter cannot return a raw pointer" T-LABEL
   s" package C2IA : BAD ( mut-view<a,b,c,init<d,shelf<a,b>>> -- mut-view<a,b,c,init<d,shelf<a,b>>> ^u8 ) C2IA-SHELF:SOURCE@ ; ;package" SRC$
      70 s" error[E-MISMATCH]: BAD ends with mut-view<a,b,c,init<d,shelf<a,b>>> read-view<a,b,u8> on the stack" SUBJECT:REJECTED? TTRUE
   T-REPORT
   s" c2-init-accessor-rejections: ok" type cr ;

;package

C2-INIT-ACCESSOR-REJECTIONS:RUN
