\ Initialization admits only a complete, non-owning record and a live byte view.
require src/lib/test/assert.f
require src/lib/test/subject.f
require src/lib/c2-memory.f

package C2-INIT-REJECTIONS

: SRC$ ( str -- str )
   SB-RESET s\" require test/c2-init-types.f\n" SB-APPEND SB-APPEND SB$ ;

public

: RUN ( -- )
   T-RESET
   s" raw storage cannot initialize a scoped view" T-LABEL
   s" : C2-INIT-RAW ( ^u8 n c2irec -- ^u8 n ) [: ;] C2-MEM:WITH-INIT ;" SRC$
   70 s" error[E-MISMATCH]: `C2-MEM:WITH-INIT` takes mut-view<a,b,c,u8>; the stack holds n" SUBJECT:REJECTED? TTRUE
   s" a shared view cannot initialize a scoped view" T-LABEL
   s" : C2-INIT-SHARED ( read-view<p,q,u8> c2irec -- read-view<p,q,u8> ) [: ;] C2-MEM:WITH-INIT ;" SRC$
   70 s" error[E-MISMATCH]: `C2-MEM:WITH-INIT` takes mut-view<a,b,c,u8>; the stack holds read-view<p,q,u8>" SUBJECT:REJECTED? TTRUE
   s" an open record field cannot initialize storage" T-LABEL
   s" : C2-INIT-OPEN ( mut-view<p,l,a,u8> c2iopen<t> -- mut-view<p,l,a,u8> ) [: ;] C2-MEM:WITH-INIT ;" SRC$
   70 s" error[E-C2-INIT-RECORD]" SUBJECT:REJECTED? TTRUE
   s" a record containing unique authority cannot initialize storage" T-LABEL
   s" : C2-INIT-UNIQUE ( mut-view<p,l,a,u8> c2iopen<mut-view<p,l,b,u8>> -- mut-view<p,l,a,u8> ) [: ;] C2-MEM:WITH-INIT ;" SRC$
   70 s" error[E-C2-INIT-RECORD]" SUBJECT:REJECTED? TTRUE
   s" a stale record cannot initialize storage" T-LABEL
   s" : C2-INIT-STALE-THROW ( c2irec n -- c2irec n ) swap 1 throw ; : C2-INIT-STALE ( mut-view<p,l,a,u8> c2irec n -- mut-view<p,l,a,u8> ) ['] C2-INIT-STALE-THROW catch drop drop [: ;] C2-MEM:WITH-INIT ;" SRC$
   70 s" error[E-C2-INIT-RECORD]" SUBJECT:REJECTED? TTRUE
   s" opposing field widths cannot cancel to a fixed schema" T-LABEL
   s" : C2-INIT-SWAPPED ( mut-view<p,l,a,u8> c2iexchanged<c2irec,c2iempty> -- mut-view<p,l,a,u8> ) [: ;] C2-MEM:WITH-INIT ;" SRC$
   70 s" error[E-C2-INIT-RECORD]" SUBJECT:REJECTED? TTRUE
   s" a callback with an incompatible initialized element is rejected" T-LABEL
   s" : C2-INIT-BAD-CALLBACK ( mut-view<p,l,a,u8> c2irec -- mut-view<p,l,a,u8> ) [: 0 C2-MEM:MUT-BYTE@ ;] C2-MEM:WITH-INIT ;" SRC$
   70 s" error[E-MISMATCH]: `C2-MEM:WITH-INIT` takes mut-view<p,l,a,u8> c2irec [" SUBJECT:REJECTED? TTRUE
   s" the fresh initialization scope cannot escape as the parent scope" T-LABEL
   s" : C2-INIT-ESCAPE ( mut-view<p,l,a,u8> c2irec forall<i inside [l,c2irec],[ mut-view<p,i,a,init<i,c2irec>> -- read-view<p,i,u8> mut-view<p,i,a,init<i,c2irec>> ]> -- read-view<p,l,u8> mut-view<p,l,a,u8> ) C2-MEM:WITH-INIT ;" SRC$
   70 s" error[E-C2-SCOPE-ESCAPE]" SUBJECT:REJECTED? TTRUE
   T-REPORT
   s" c2-init-rejections: ok" type cr ;

;package

C2-INIT-REJECTIONS:RUN
