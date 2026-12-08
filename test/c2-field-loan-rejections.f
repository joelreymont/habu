\ Authenticated selection and the child field view cannot be forged or escaped.
require src/lib/test/assert.f
require src/lib/test/subject.f
require src/lib/c2-memory.f
require test/c2-field-loan-wrapper.f

package C2-FIELD-LOAN-REJECTIONS
private

: SRC$ ( str -- str )
   SB-RESET S\" require test/c2-field-loan-wrapper.f\n" SB-APPEND SB-APPEND SB$ ;

public

: RUN ( -- )
   T-RESET
   s" a raw byte span cannot select an initialized field" T-LABEL
   s" : FL-RAW ( ^u8 n -- ^u8 n ) [: ;] C2-MEM:WITH-FIELD inner ;" 70
   s" error[E-MISMATCH]: `inner` takes mut-view<a,b,c,init<d,e>>; the stack holds n" SUBJECT:REJECTED? TTRUE
   s" a shared view cannot select an initialized field" T-LABEL
   s" : FL-SHARED ( read-view<b,i,u8> -- read-view<b,i,u8> ) [: ;] C2-MEM:WITH-FIELD inner ;" 70
   s" error[E-MISMATCH]: `inner` takes mut-view<a,c,d,init<e,g>>; the stack holds read-view<b,i,u8>" SUBJECT:REJECTED? TTRUE
   s" only a member of the committed receiver schema is accepted" T-LABEL
   s" : FL-UNKNOWN ( mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> -- mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> ) [: ;] C2-MEM:WITH-FIELD absent ;" SRC$ 70
   s" error[E-UNKNOWN-FIELD]: the record has no field of this name" SUBJECT:REJECTED? TTRUE
   s" an outer scalar cannot be substituted for its Pair field" T-LABEL
   s" : FL-SCALAR-CB ( mut-view<b,j,c,init<i,C2-FIELD-LOAN-WRAPPER:pair>> -- mut-view<b,j,c,init<i,C2-FIELD-LOAN-WRAPPER:pair>> ) ; : FL-SCALAR ( mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> -- mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> ) [: FL-SCALAR-CB ;] C2-MEM:WITH-FIELD guard ;" SRC$ 70
   s" error[E-MISMATCH]: `guard` takes mut-view<b,i,a,init<i,c2-field-loan-wrapper:outer>>" SUBJECT:REJECTED? TTRUE
   s" a same-layout different record cannot be a field callback" T-LABEL
   S\" require test/c2-field-loan-other.f\n: FL-OTHER-CB ( mut-view<b,j,c,init<i,C2-FIELD-LOAN-REJECTIONS:other>> -- mut-view<b,j,c,init<i,C2-FIELD-LOAN-REJECTIONS:other>> ) ; : FL-OTHER ( mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> -- mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> ) [: FL-OTHER-CB ;] C2-MEM:WITH-FIELD inner ;" SRC$ 70
   s" error[E-MISMATCH]: `inner` takes mut-view<b,i,a,init<i,c2-field-loan-wrapper:outer>>" SUBJECT:REJECTED? TTRUE
   s" a parent cannot be duplicated across its field loan" T-LABEL
   s" : FL-PARENT-COPY ( mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> -- mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> ) dup [: ;] C2-MEM:WITH-FIELD inner swap drop ;" SRC$ 70
   s" error[E-C2-COPY]: exclusive value copied" SUBJECT:REJECTED? TTRUE
   s" a child view cannot escape its callback" T-LABEL
   s" : FL-ESCAPE ( mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> -- mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> ) [: dup ;] C2-MEM:WITH-FIELD inner ;" SRC$ 70
   s" error[E-LINEAR-COPY]: `c` is moved by stack words that may copy or drop it" SUBJECT:REJECTED? TTRUE
   s" a caught throw cannot reopen a stale initialized parent" T-LABEL
   s" : FL-STALE-THROW ( mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> n -- mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> n ) swap 1 throw ; : FL-STALE ( mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> -- mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> ) 0 ['] FL-STALE-THROW catch drop drop [: ;] C2-MEM:WITH-FIELD inner ;" SRC$ 70
   s" error[E-STALE-READ]: stale cell:" SUBJECT:REJECTED? TTRUE
   s" a caught throwing field callback cannot reuse its parent" T-LABEL
   s" : FL-CB-THROW ( mut-view<b,j,c,init<i,C2-FIELD-LOAN-WRAPPER:pair>> -- mut-view<b,j,c,init<i,C2-FIELD-LOAN-WRAPPER:pair>> ) 1 throw ; : FL-TAKE ( mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> -- mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> ) [: FL-CB-THROW ;] C2-MEM:WITH-FIELD inner ; : FL-CATCH ( mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> -- mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> ) [: FL-TAKE ;] catch drop C2--FIELD--LOAN--WRAPPER-OUTER:GUARD@ drop ;" SRC$ 70
   s" error[E-STALE-READ]: stale cell:" SUBJECT:REJECTED? TTRUE
   s" a does> clause cannot leave a field loan pending" T-LABEL
   s" : FL-CLAUSE ( -- ) create 0 , does> ( mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> -- mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> [ n -- n ] ) drop [: ;] C2-MEM:WITH-FIELD ;" SRC$ 70 s" error[E-MISSING-NAME]: `C2-MEM:WITH-FIELD` names the field it lends, and the definition ends first" SUBJECT:REJECTED? TTRUE
   s" the field keeps the parent's initialization lifetime" T-LABEL
   s" : FL-INIT ( mut-view<b,j,c,init<i,C2-FIELD-LOAN-WRAPPER:pair>> -- mut-view<b,j,c,init<j,C2-FIELD-LOAN-WRAPPER:pair>> ) ;" SRC$ 70
   s" error[E-NONPARAMETRIC-EFFECT]: declared type variables `i` and `j` are unified" SUBJECT:REJECTED? TTRUE
   s" scope entry tick cannot turn the field operation into a value" T-LABEL
   S\" require src/lib/c2-memory.f\n' C2-MEM:WITH-FIELD drop" 70
   s" error[E-UNSAFE]: `C2-MEM:WITH-FIELD` is a scoped entry, which only a checked definition may call" SUBJECT:REJECTED? TTRUE
   s" a scoped child view cannot be stored globally" T-LABEL
   s" TYPED-VARIABLE FL-GLOBAL mut-view<b,j,c,init<i,C2-FIELD-LOAN-WRAPPER:pair>>" SRC$ 70
   s" error[E-BAD-STORAGE]: the type of `FL-GLOBAL` may hold a linear value" SUBJECT:REJECTED? TTRUE
   T-REPORT
   s" c2-field-loan-rejections: ok" type cr ;
;package

C2-FIELD-LOAN-REJECTIONS:RUN
