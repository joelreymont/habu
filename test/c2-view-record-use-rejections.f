\ A phantom element type must stay separate from a value or fetched cell.
require src/lib/test/assert.f
require src/lib/test/subject.f

package C2-VIEW-RECORD-USE-REJECTIONS
public

: SRC$ ( str -- str )
   SB-RESET S\" require test/c2-view-record-defs.f\n" SB-APPEND SB-APPEND SB$ ;

: CASES ( -- )
   s" captured generic cell effects accept a one-cell element" T-LABEL
   s" : C2V-OK ( n read-view<p,q,n> -- read-view<p,q,n> ) C2-VIEW-RECORD-GENERICS:DROP-ELEM ; : C2V-OK-FETCH ( ^n read-view<p,q,n> -- read-view<p,q,n> ) C2-VIEW-RECORD-GENERICS:FETCH-DROP ;" SRC$ 0 SUBJECT:EXITED? TTRUE
   s" captured generic cell effects reject a wide element" T-LABEL
   s" : C2V-BAD ( c2vpair read-view<p,q,c2vpair> -- read-view<p,q,c2vpair> ) C2-VIEW-RECORD-GENERICS:DROP-ELEM ;" SRC$ 70
   s" error[E-MISMATCH]: `t` in `DROP-ELEM`'s effect is one cell; `c2vpair` is 2 cells" SUBJECT:REJECTED? TTRUE
   s" captured generic fetch effects reject a wide element" T-LABEL
   s" : C2V-BAD ( ^c2vpair read-view<p,q,c2vpair> -- read-view<p,q,c2vpair> ) C2-VIEW-RECORD-GENERICS:FETCH-DROP ;" SRC$ 70
   s" error[E-MISMATCH]: `t` in `FETCH-DROP`'s effect is one cell; `c2vpair` is 2 cells" SUBJECT:REJECTED? TTRUE
   s" a defer cannot retain a narrower cell-copy implementation" T-LABEL
   s" defer C2V-COPY-T ( ^t ^t -- ) : C2V-COPY-CELL ( ^t ^t -- ) swap @ swap ! ; : C2V-INSTALL ( -- ) [: C2V-COPY-CELL ;] is C2V-COPY-T ; C2V-INSTALL : C2V-CALL-ONE ( ^n ^n -- ) C2V-COPY-T ;" 70
   s" error[E-CALLABLE-NARROW]: the callable works on fewer types than `C2V-COPY-T` runs on" SUBJECT:REJECTED? TTRUE
   s" a typed quotation cell over a type variable is rejected at its declaration" T-LABEL
   s" TYPED-VARIABLE C2V-SLOT [ ^t ^t -- ]" 70
   s" error[E-BAD-STORAGE]: the type of `C2V-SLOT` may hold a linear value" SUBJECT:REJECTED? TTRUE
   s" a defer accepts a fully generic pointer-only implementation" T-LABEL
   s" defer C2V-PASS-T ( ^t ^t -- ) : C2V-PASS ( ^t ^t -- ) 2drop ; : C2V-INSTALL ( -- ) [: C2V-PASS ;] is C2V-PASS-T ; C2V-INSTALL : C2V-CALL-ONE ( ^n ^n -- ) C2V-PASS-T ;" 0 SUBJECT:EXITED? TTRUE
   s" a defer cannot retain a fixed-row implementation as a generic row" T-LABEL
   s" defer C2V-D ( R -- R ) : C2V-INC ( n -- n ) 1+ ; : C2V-INSTALL ( -- ) [: C2V-INC ;] is C2V-D ; C2V-INSTALL : C2V-EMPTY ( -- ) C2V-D ;" 70
   s" error[E-CALLABLE-NARROW]: the callable works on fewer types than `C2V-D` runs on" SUBJECT:REJECTED? TTRUE
   s" a callable cell takes no narrower implementation" T-LABEL
   s" TYPED-VARIABLE C2V-SLOT [ -- ] : C2V-INC ( n -- n ) 1+ ; : C2V-INSTALL ( -- ) [: C2V-INC ;] C2V-SLOT ! ; C2V-INSTALL : C2V-EMPTY ( -- ) C2V-SLOT @ execute ;" 70
   s" error[E-MISMATCH]: `!` takes [ -- ] ^[ -- ]; the stack holds [ n -- n ] ^[ -- ]" SUBJECT:REJECTED? TTRUE
   s" generic row implementations still fit retained contracts" T-LABEL
   s" defer C2V-D ( R -- R ) : C2V-ID ( R -- R ) ; : C2V-INSTALL ( -- ) [: C2V-ID ;] is C2V-D ; C2V-INSTALL : C2V-EMPTY ( -- ) C2V-D ;" 0 SUBJECT:EXITED? TTRUE
   s" a retained contract admits 33 independent record field variables" T-LABEL
   s" require test/c2-retained-contract-wide.f" 0 SUBJECT:EXITED? TTRUE
   s" a pointer-only use keeps a wide view element phantom" T-LABEL
   s" : C2V-PTR-PASS ( ^t read-view<p,q,t> -- ^t read-view<p,q,t> ) ; : C2V-WIDE-PTR ( ^c2vpair read-view<p,q,c2vpair> -- ^c2vpair read-view<p,q,c2vpair> ) C2V-PTR-PASS ;" SRC$ 0 SUBJECT:EXITED? TTRUE
   s" generic view consumers retain their one-cell instances" T-LABEL
   s" : C2V-DROP-ELEM ( t read-view<p,q,t> -- read-view<p,q,t> ) swap drop ; : C2V-FETCH-DROP ( ^t read-view<p,q,t> -- read-view<p,q,t> ) swap @ drop ;" 0 SUBJECT:EXITED? TTRUE
   s" a physical input shared with a view element rejects a wide type" T-LABEL
   s" : C2V-DROP-ELEM ( t read-view<p,q,t> -- read-view<p,q,t> ) swap drop ; : C2V-BAD ( c2vpair read-view<p,q,c2vpair> -- read-view<p,q,c2vpair> ) C2V-DROP-ELEM ;" SRC$ 70
   s" error[E-MISMATCH]: `t` in `C2V-DROP-ELEM`'s effect is one cell; `c2vpair` is 2 cells" SUBJECT:REJECTED? TTRUE
   s" a physical input shared with a view element rejects in either order" T-LABEL
   s" : C2V-DROP-ELEM-REV ( read-view<p,q,t> t -- read-view<p,q,t> ) drop ; : C2V-BAD ( read-view<p,q,c2vpair> c2vpair -- read-view<p,q,c2vpair> ) C2V-DROP-ELEM-REV ;" SRC$ 70
   s" error[E-MISMATCH]: `t` in `C2V-DROP-ELEM-REV`'s effect is one cell; `c2vpair` is 2 cells" SUBJECT:REJECTED? TTRUE
   s" a fetched cell shared with a view element rejects a wide type" T-LABEL
   s" : C2V-FETCH ( ^t read-view<p,q,t> -- t read-view<p,q,t> ) swap @ swap ; : C2V-BAD ( ^c2vpair read-view<p,q,c2vpair> -- c2vpair read-view<p,q,c2vpair> ) C2V-FETCH ;" SRC$ 70
   s" error[E-MISMATCH]: `t` in `C2V-FETCH`'s effect is one cell; `c2vpair` is 2 cells" SUBJECT:REJECTED? TTRUE
   s" a discarded fetched cell still rejects a wide element type" T-LABEL
   s" : C2V-FETCH-DROP ( ^t read-view<p,q,t> -- read-view<p,q,t> ) swap @ drop ; : C2V-BAD ( ^c2vpair read-view<p,q,c2vpair> -- read-view<p,q,c2vpair> ) C2V-FETCH-DROP ;" SRC$ 70
   s" error[E-MISMATCH]: `t` in `C2V-FETCH-DROP`'s effect is one cell; `c2vpair` is 2 cells" SUBJECT:REJECTED? TTRUE
   s" a record's phantom element type does not widen" T-LABEL
   s" : C2V-WIDEN ( c2vtypedinner<p,q,u8> -- c2vtypedinner<p,q,n> ) ;" SRC$ 70
   s" error[E-MISMATCH]: C2V-WIDEN ends with c2vtypedinner<p,q,u8> on the stack; its signature promises c2vtypedinner<p,q,n>" SUBJECT:REJECTED? TTRUE ;

;package
