\ Checker rejections for the opaque table control and its element loans.
require src/lib/test/assert.f
require src/lib/test/subject.f
require src/lib/c2-memory.f
require test/c2-records-types.f

package C2-RECORDS-REJECTIONS
private

: SRC$ ( str -- str )
   SB-RESET S\" require test/c2-records-types.f\n" SB-APPEND SB-APPEND SB$ ;

public

: RUN ( -- )
   T-RESET
   s" a table control cannot be copied" T-LABEL
   s" : C2-TABLE-COPY ( records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,i,a,C2-RECORDS-TYPES:pair> ) dup drop ;" SRC$ 70
   s" error[E-C2-COPY]: exclusive value copied" SUBJECT:REJECTED? TTRUE
   s" a table control cannot be discarded" T-LABEL
   s" : C2-TABLE-DROP ( records<b,i,a,C2-RECORDS-TYPES:pair> -- ) drop ;" SRC$ 70
   s" error[E-C2-DROP]: exclusive value discarded" SUBJECT:REJECTED? TTRUE
   s" a table control cannot be held in an ordinary local" T-LABEL
   s" : C2-TABLE-LOCAL ( records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,i,a,C2-RECORDS-TYPES:pair> ) {: table :} table ;" SRC$ 70
   s" error[E-LINEAR-DROP]: a linear value is discarded here" SUBJECT:REJECTED? TTRUE
   s" the owner scope cannot be replaced" T-LABEL
   s" : C2-TABLE-OWNER ( records<b,i,a,C2-RECORDS-TYPES:pair> -- records<c,i,a,C2-RECORDS-TYPES:pair> ) ;" SRC$ 70
   s" error[E-BAD-SIGNATURE]: bad signature at ` records<b,i,a,C2-RECORDS-TYPES:pair> -- records<c,i,a,C2-RECORDS-TYPES:pair> `" SUBJECT:REJECTED? TTRUE
   s" the table's fixed initialization scope cannot be replaced" T-LABEL
   s" : C2-TABLE-INIT ( records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,j,a,C2-RECORDS-TYPES:pair> ) ;" SRC$ 70
   s" error[E-BAD-SIGNATURE]: bad signature at ` records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,j,a,C2-RECORDS-TYPES:pair> `" SUBJECT:REJECTED? TTRUE
   s" the table's allocation region cannot be replaced" T-LABEL
   s" : C2-TABLE-REGION ( records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,i,c,C2-RECORDS-TYPES:pair> ) ;" SRC$ 70
   s" error[E-BAD-SIGNATURE]: bad signature at ` records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,i,c,C2-RECORDS-TYPES:pair> `" SUBJECT:REJECTED? TTRUE
   s" another record type cannot be substituted" T-LABEL
   s" : C2-TABLE-VALUE ( records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,i,a,C2-RECORDS-TYPES:other> ) ;" SRC$ 70
   s" error[E-MISMATCH]: C2-TABLE-VALUE ends with records<b,i,a,c2-records-types:pair> on the stack; its signature promises records<b,i,a,c2-records-types:other>" SUBJECT:REJECTED? TTRUE
   s" the same record type remains usable" T-LABEL
   s" : C2-TABLE-VALUE-SAME ( records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,i,a,C2-RECORDS-TYPES:pair> ) ;" SRC$ 0 SUBJECT:EXITED? TTRUE
   s" an initialized record's view element stays exact" T-LABEL
   s" : C2-TABLE-BOX-CHANGE ( records<b,i,a,C2-RECORDS-TYPES:box<c,u8>> -- records<b,i,a,C2-RECORDS-TYPES:box<c,n>> ) ;" SRC$ 70
   s" error[E-MISMATCH]: C2-TABLE-BOX-CHANGE ends with records<b,i,a,c2-records-types:box<c,u8>> on the stack; its signature promises records<b,i,a,c2-records-types:box<c,n>>" SUBJECT:REJECTED? TTRUE
   s" the same initialized view element remains usable" T-LABEL
   s" : C2-TABLE-BOX-SAME ( records<b,i,a,C2-RECORDS-TYPES:box<c,u8>> -- records<b,i,a,C2-RECORDS-TYPES:box<c,u8>> ) ;" SRC$ 0 SUBJECT:EXITED? TTRUE
   s" a stored source view cannot change its owner identity" T-LABEL
   s" : C2-TABLE-SOURCE ( records<b,i,a,C2-RECORDS-TYPES:shelf<p,q,t,u>> -- records<b,i,a,C2-RECORDS-TYPES:shelf<r,q,t,u>> ) ;" SRC$ 70
   s" error[E-BAD-SIGNATURE]: bad signature at `C2-RECORDS-TYPES:shelf`" SUBJECT:REJECTED? TTRUE
   s" a table cannot be relabeled as a raw byte span" T-LABEL
   s" : C2-TABLE-RAW ( records<b,i,a,C2-RECORDS-TYPES:pair> -- ^u8 n ) ;" SRC$ 70
   s" error[E-MISMATCH]: C2-TABLE-RAW ends with records<b,i,a,c2-records-types:pair> on the stack; its signature promises ^u8 n" SUBJECT:REJECTED? TTRUE
   s" a table cannot be stored in a global" T-LABEL
   s" TYPED-VARIABLE C2-TABLE-GLOBAL records<b,i,a,C2-RECORDS-TYPES:pair>" SRC$ 70
   s" error[E-BAD-STORAGE]: the type of `C2-TABLE-GLOBAL` may hold a linear value" SUBJECT:REJECTED? TTRUE
   s" an extra table authority cannot leave its owner callback" T-LABEL
   s" : C2-TABLE-ESCAPE ( mut-view<b,l,a,u8> -- mut-view<b,l,a,u8> ) 1 1 2 C2--RECORDS--TYPES-PAIR:MAKE [: dup ;] C2-MEM:WITH-RECORDS ;" SRC$ 70
   s" error[E-LINEAR-COPY]: `c` is moved by stack words that may copy or drop it; `records<" SUBJECT:REJECTED? TTRUE
   s" an element view cannot be copied" T-LABEL
   s" : C2-ELEMENT-COPY ( mut-view<b,j,a,init<i,C2-RECORDS-TYPES:pair>> -- mut-view<b,j,a,init<i,C2-RECORDS-TYPES:pair>> ) dup drop ;" SRC$ 70
   s" error[E-C2-COPY]: exclusive value copied" SUBJECT:REJECTED? TTRUE
   s" a table cannot be used while an element loan is active" T-LABEL
   s" : C2-TABLE-ACTIVE ( records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,i,a,C2-RECORDS-TYPES:pair> ) dup 0 [: ;] C2-MEM:WITH-RECORD swap drop ;" SRC$ 70
   s" error[E-C2-COPY]: exclusive value copied" SUBJECT:REJECTED? TTRUE
   s" an element view cannot escape its loan callback" T-LABEL
   s" : C2-ELEMENT-ESCAPE ( records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,i,a,C2-RECORDS-TYPES:pair> ) 0 [: dup ;] C2-MEM:WITH-RECORD ;" SRC$ 70
   s" error[E-LINEAR-COPY]: `c` is moved by stack words that may copy or drop it; `mut-view<" SUBJECT:REJECTED? TTRUE
   s" an element loan cannot change the fixed init lifetime" T-LABEL
   s" : C2-ELEMENT-INIT ( mut-view<b,j,a,init<i,C2-RECORDS-TYPES:pair>> -- mut-view<b,j,a,init<j,C2-RECORDS-TYPES:pair>> ) ;" SRC$ 70
   s" error[E-NONPARAMETRIC-EFFECT]: declared type variables `i` and `j` are unified" SUBJECT:REJECTED? TTRUE
   s" a live byte view can open a record table" T-LABEL
   s" : C2-TABLE-LIVE ( mut-view<b,l,a,u8> -- mut-view<b,l,a,u8> ) 1 1 2 C2--RECORDS--TYPES-PAIR:MAKE [: ;] C2-MEM:WITH-RECORDS ;" SRC$ 0 SUBJECT:EXITED? TTRUE
   s" a caught throw cannot reopen a stale byte view as a table" T-LABEL
   s" : C2-TABLE-STALE-THROW ( mut-view<b,l,a,u8> n -- mut-view<b,l,a,u8> n ) swap 1 throw ; : C2-TABLE-STALE ( mut-view<b,l,a,u8> -- mut-view<b,l,a,u8> ) 0 ['] C2-TABLE-STALE-THROW catch drop drop 1 1 2 C2--RECORDS--TYPES-PAIR:MAKE [: ;] C2-MEM:WITH-RECORDS ;" SRC$ 70
   s" error[E-STALE-READ]: stale cell:" SUBJECT:REJECTED? TTRUE
   s" a live table can loan an element" T-LABEL
   s" : C2-ELEMENT-LIVE ( records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,i,a,C2-RECORDS-TYPES:pair> ) 0 [: ;] C2-MEM:WITH-RECORD ;" SRC$ 0 SUBJECT:EXITED? TTRUE
   s" a caught throw cannot loan from a stale table" T-LABEL
   s" : C2-ELEMENT-STALE-THROW ( records<b,i,a,C2-RECORDS-TYPES:pair> n -- records<b,i,a,C2-RECORDS-TYPES:pair> n ) swap 1 throw ; : C2-ELEMENT-STALE ( records<b,i,a,C2-RECORDS-TYPES:pair> -- records<b,i,a,C2-RECORDS-TYPES:pair> ) 0 ['] C2-ELEMENT-STALE-THROW catch drop drop 0 [: ;] C2-MEM:WITH-RECORD ;" SRC$ 70
   s" error[E-STALE-READ]: stale cell:" SUBJECT:REJECTED? TTRUE
   s" a cursor-scoped view cannot overwrite a longer-lived table field" T-LABEL
   s" : C2-CURSOR-STORE ( mut-view<b,j,a,init<i,C2-RECORDS-TYPES:shelf<p,q,t,u>>> read-view<p,j,u8> -- mut-view<b,j,a,init<i,C2-RECORDS-TYPES:shelf<p,q,t,u>>> ) C2--RECORDS--TYPES-SHELF:SOURCE! ;" SRC$ 70
   s" error[E-NONPARAMETRIC-EFFECT]: declared type variables `q` and `j` are unified" SUBJECT:REJECTED? TTRUE
   s" a normal trusted declaration cannot mint a table" T-LABEL
   \ The bad stored signature is rendered before its code is thrown, so it exits 70.
   s" TRUSTED: C2-TABLE-FORGE ( -- records<b,i,a,C2-RECORDS-TYPES:pair> ) 0 0 ;" SRC$ 70
   s" error[E-BAD-STORED-SIGNATURE]: the signature of `C2-TABLE-FORGE` cannot be recorded" SUBJECT:REJECTED? TTRUE
   T-REPORT
   s" c2-records-rejections: ok" type cr ;

;package

C2-RECORDS-REJECTIONS:RUN
