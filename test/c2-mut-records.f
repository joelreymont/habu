\ A mutable view owns one linear capability even when its element type is
\ linear. A record also owns each separate linear field it contains.

require src/lib/test/assert.f
require src/lib/test/subject.f
require src/lib/adt/option.f
require test/c2-mut-records-types.f

package MREC

: ONE-MAKE ( mut-view<p,q,a,u8> -- one<p,q,a,u8> ) MREC-ONE:MAKE ;
: ONE-UNMAKE ( one<p,q,a,u8> -- mut-view<p,q,a,u8> ) MREC-ONE:UNMAKE ;
: ONE-MOVE ( one<p,q,a,u8> n -- n one<p,q,a,u8> ) swap ;
: ONE-PHANTOM ( mut-view<p,q,a,tok> -- one<p,q,a,tok> ) MREC-ONE:MAKE ;
: ONE-PHANTOM-UNMAKE ( one<p,q,a,tok> -- mut-view<p,q,a,tok> ) MREC-ONE:UNMAKE ;

: MIXED-MAKE ( mut-view<p,q,a,u8> tok -- mixed<p,q,a,u8,tok> ) MREC-MIXED:MAKE ;
: MIXED-UNMAKE ( mixed<p,q,a,u8,tok> -- mut-view<p,q,a,u8> tok ) MREC-MIXED:UNMAKE ;
: MIXED-PHANTOM ( mut-view<p,q,a,tok> tok -- mixed<p,q,a,tok,tok> ) MREC-MIXED:MAKE ;
: MIXED-PHANTOM-UNMAKE ( mixed<p,q,a,tok,tok> -- mut-view<p,q,a,tok> tok ) MREC-MIXED:UNMAKE ;
: MIXED-MOVE ( mixed<p,q,a,tok,tok> n -- n mixed<p,q,a,tok,tok> ) swap ;

: TWO-MAKE ( mut-view<p,q,a,u8> mut-view<p,q,b,u8> -- two<p,q,a,u8,b,u8> ) MREC-TWO:MAKE ;
: TWO-UNMAKE ( two<p,q,a,u8,b,u8> -- mut-view<p,q,a,u8> mut-view<p,q,b,u8> ) MREC-TWO:UNMAKE ;
: TWO-MOVE ( two<p,q,a,u8,b,u8> n -- n two<p,q,a,u8,b,u8> ) swap ;

: READ-MAKE ( read-view<p,q,tok> -- borrowed<p,q,a,tok> ) MREC-BORROWED:MAKE ;
: READ-UNMAKE ( borrowed<p,q,a,tok> -- read-view<p,q,tok> ) MREC-BORROWED:UNMAKE ;
: READ-COPY ( borrowed<p,q,a,tok> -- borrowed<p,q,a,tok> borrowed<p,q,a,tok> ) dup ;
: READ-DROP ( borrowed<p,q,a,tok> -- ) drop ;

: NEST-MOVE ( option<one<p,q,a,u8>> n -- n option<one<p,q,a,u8>> ) swap ;

: SRC$ ( str -- str )
   SB-RESET s\" require test/c2-mut-records-types.f\n" SB-APPEND SB-APPEND SB$ ;

public

: CHECK ( -- )
   s" one view in a record cannot be copied" T-LABEL
   s" : MREC-ONE-DUP ( MREC:one<p,q,a,u8> -- MREC:one<p,q,a,u8> MREC:one<p,q,a,u8> ) dup ;" SRC$
   70 s" error[E-C2-COPY]" SUBJECT:REJECTED? TTRUE
   s" one view in a record cannot be dropped" T-LABEL
   s" : MREC-ONE-DROP ( MREC:one<p,q,a,u8> -- ) drop ;" SRC$
   70 s" error[E-C2-DROP]" SUBJECT:REJECTED? TTRUE
   s" phantom linear element does not permit record copying" T-LABEL
   s" : MREC-PHANTOM-DUP ( MREC:one<p,q,a,MREC:tok> -- MREC:one<p,q,a,MREC:tok> MREC:one<p,q,a,MREC:tok> ) dup ;" SRC$
   70 s" error[E-C2-COPY]" SUBJECT:REJECTED? TTRUE
   s" view and owned field remain separate obligations" T-LABEL
   s" : MREC-MIXED-DUP ( MREC:mixed<p,q,a,MREC:tok,MREC:tok> -- MREC:mixed<p,q,a,MREC:tok,MREC:tok> MREC:mixed<p,q,a,MREC:tok,MREC:tok> ) dup ;" SRC$
   70 s" error[E-C2-COPY]" SUBJECT:REJECTED? TTRUE
   s" both independent views remain owned" T-LABEL
   s" : MREC-TWO-DROP ( MREC:two<p,q,a,u8,b,u8> -- ) drop ;" SRC$
   70 s" error[E-C2-DROP]" SUBJECT:REJECTED? TTRUE
   s" independent views cannot be copied together" T-LABEL
   s" : MREC-TWO-DUP ( MREC:two<p,q,a,u8,b,u8> -- MREC:two<p,q,a,u8,b,u8> MREC:two<p,q,a,u8,b,u8> ) dup ;" SRC$
   70 s" error[E-C2-COPY]" SUBJECT:REJECTED? TTRUE
   s" two views remain separate after UNMAKE" T-LABEL
   s" : MREC-TWO-LOSE ( MREC:two<p,q,a,u8,b,u8> -- mut-view<p,q,a,u8> ) MREC-TWO:UNMAKE drop ;" SRC$
   70 s" error[E-C2-DROP]" SUBJECT:REJECTED? TTRUE
   s" two views cannot be duplicated after UNMAKE" T-LABEL
   s" : MREC-TWO-COPY ( MREC:two<p,q,a,u8,b,u8> -- mut-view<p,q,a,u8> mut-view<p,q,b,u8> mut-view<p,q,b,u8> ) MREC-TWO:UNMAKE dup ;" SRC$
   70 s" error[E-C2-COPY]" SUBJECT:REJECTED? TTRUE
   s" nested record cannot be copied" T-LABEL
   s" : MREC-NEST-DUP ( option<MREC:one<p,q,a,u8>> -- option<MREC:one<p,q,a,u8>> option<MREC:one<p,q,a,u8>> ) dup ;" SRC$
   70 s" error[E-C2-COPY]" SUBJECT:REJECTED? TTRUE
   s" nested record cannot be dropped" T-LABEL
   s" : MREC-NEST-DROP ( option<MREC:one<p,q,a,u8>> -- ) drop ;" SRC$
   70 s" error[E-C2-DROP]" SUBJECT:REJECTED? TTRUE
   s" an empty sum branch cannot absorb an owned record" T-LABEL
   s" : MREC-NEST-LOSE ( MREC:one<p,q,a,u8> -- option<MREC:one<p,q,a,u8>> ) OPTION:NONE ;" SRC$
   70 s" error[E-MISMATCH]" SUBJECT:REJECTED? TTRUE
   s" matching cannot discard a view held by a sum" T-LABEL
   s" : MREC-NEST-ARM-DROP ( option<MREC:one<p,q,a,u8>> -- n ) MATCH option none OF 0 ENDOF some OF drop 1 ENDOF ;MATCH ;" SRC$
   70 s" error[E-C2-DROP]" SUBJECT:REJECTED? TTRUE ;

;package

T-RESET
MREC:CHECK
T-REPORT
s" c2-mut-records: ok" type cr
