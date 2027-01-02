\ checker-rules-suite.f - one minimal accepted program and one
\ minimal rejected program for each checker rule, then an exhaustive
\ check that every E-* code named in src/core/render.f and
\ src/core/rejection.f has a triggering case here.
\
\ CHECK-QUIET-CANDIDATE! judges an accepted definition body.
\ evaluate-closed judges an accepted full text. A rejection runs in
\ a child, because some codes stop the process rather than throw.

require src/lib/prelude.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/time.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/test/assert.f
require src/lib/test/subject.f
require src/lib/adt/option.f
require src/lib/adt/result.f
require src/lib/c2-memory.f
require test/c2-init-types.f
require test/c2-field-loan-wrapper.f

package CHECKER-RULES

200000 BUFFER: FILE-BUF
TYPED-VARIABLE HIT-VEC ^VEC:vector<u8>
TYPED-VARIABLE CODE-VEC ^VEC:vector<u8>
variable START-NS
variable HIT-N

: HITS ( -- ^VEC:vector<u8> )
   HIT-VEC @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] u8 VEC:NEW HIT-VEC !
   then
   HIT-VEC @ ;

: CODES ( -- ^VEC:vector<u8> )
   CODE-VEC @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] u8 VEC:NEW CODE-VEC !
   then
   CODE-VEC @ ;

: ARM ( -- )
   REJECTION:CAPTURE  true REJECTION:JSON! ;

: DISARM ( -- )
   false REJECTION:JSON!  REJECTION:BUFFER-OFF ;

\ Append s and a newline onto v, once.
: BAG+ ( str ^VEC:vector<u8> -- ) {: s:str v:^ :}
   s v VEC:BYTES STR:CONTAINS? if exit then
   s v VEC:APPEND  10 >U8 v VEC:PUSH c! ;

\ The captured JSON names code.
: NAMED? ( str -- bool ) {: code:str :}
   SB-RESET  S\" \"code\":\"" SB-APPEND  code SB-APPEND
   S\" \"" SB-APPEND
   REJECTION:BUFFER$ SB$ STR:CONTAINS? ;

: HIT-CODE+ ( str -- ) {: code:str :}
   code NAMED? if
      code HITS BAG+
      HIT-N @ 1+ HIT-N !
   then ;

\ A child load is required: some rejections stop the process
\ rather than throw, so an in-process catch cannot hold them.
: REJECTS ( str str -- ) {: src:str code:str :}
   src T-LABEL
   src 70 SUBJECT:REJECTED {: err:str ok:bool :}
   ok TTRUE
   SB-RESET  s" error[" SB-APPEND  code SB-APPEND  s" ]" SB-APPEND
   err SB$ STR:CONTAINS? TTRUE
   code HITS BAG+
   HIT-N @ 1+ HIT-N ! ;

: REJECTS-RC ( str n str -- ) {: src:str rc:n code:str :}
   src T-LABEL
   src rc SUBJECT:REJECTED {: err:str ok:bool :}
   ok TTRUE
   SB-RESET  s" error[" SB-APPEND  code SB-APPEND  s" ]" SB-APPEND
   err SB$ STR:CONTAINS? TTRUE
   code HITS BAG+
   HIT-N @ 1+ HIT-N ! ;

: ACCEPTS ( str -- ) {: src:str :}
   src T-LABEL
   [: src evaluate-closed ;] catch 0 T= ;

: CAND-OK ( str -- ) {: src:str :}
   src T-LABEL
   src CHECK-QUIET-CANDIDATE! -1 T= ;

: CAND-BAD ( str str -- ) {: src:str code:str :}
   SB-RESET  s" : " SB-APPEND  src SB-APPEND  s"  ;" SB-APPEND
   SB$ code REJECTS ;

\ ---- one accepted and one rejected program per rule ----

: UNIFY ( -- )
   s" CR-U1 ( n -- n ) 1 +" CAND-OK
   s" CR-U2 ( n -- n ) drop" s" E-MISMATCH" CAND-BAD ;

: ROWS ( -- )
   s" CR-R1 ( n n -- n ) +" CAND-OK
   s" CR-R2 ( -- n ) +" s" E-INPUT-UNDERFLOW" CAND-BAD
   s" CR-R3 ( n -- n ) dup" s" E-MISMATCH" CAND-BAD ;

: PARAMETRIC ( -- )
   s" CR-P1 ( a -- a )" CAND-OK
   s" CR-P2 ( a -- a ) 1 +" s" E-NONPARAMETRIC-EFFECT"
   CAND-BAD ;

: WIDEN ( -- )
   s" CR-W1 ( u8 -- u16 )" CAND-OK
   s" CR-W2 ( u16 -- u8 )" s" E-MISMATCH" CAND-BAD
   s" CR-W3 ( idx -- idx )" CAND-OK
   s" CR-W4 ( idx -- len )" s" E-MISMATCH" CAND-BAD ;

: POINTERS ( -- )
   s" CR-PTR1 ( ^n -- n ) @" CAND-OK
   s" CR-PTR2 ( ^u8 -- n ) @" s" E-MISMATCH" CAND-BAD
   s" variable CR-RV : CR-PTR3 ( -- ) here CR-RV ! ;"
   s" E-RAW-CELL-PTR" REJECTS ;

: NOMINALS ( -- )
   s" ENUM cren VARIANT cra ;VARIANT VARIANT crb ;VARIANT ;ENUM : CR-E1 ( -- cren ) construct cren cra ;"
   ACCEPTS
   s" ENUM cren2 VARIANT cra ;VARIANT VARIANT crb ;VARIANT ;ENUM : CR-E2 ( cren2 -- n ) ;"
   s" E-MISMATCH" REJECTS
   S\" NEWTYPE crnt\n: CR-N1 ( crnt -- crnt ) ;"
   ACCEPTS
   S\" NEWTYPE crnt2\n: CR-N2 ( crnt2 -- n ) ;"
   s" E-MISMATCH" REJECTS
   s" SUMTYPE crms VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE : CR-S1 ( n -- n ) construct crms crok MATCH crms crok OF ENDOF crerr OF ENDOF ;MATCH ;"
   ACCEPTS
   s" SUMTYPE crms2 VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE SUMTYPE crmx VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE : CR-S2 ( crmx -- n ) MATCH crms2 crok OF ENDOF crerr OF ENDOF ;MATCH ;"
   s" E-MATCH-FAMILY-MISMATCH" REJECTS ;

: LINEAR ( -- )
   s" DEFLINEAR crtoka : CR-L1 ( crtoka -- crtoka ) ;"
   ACCEPTS
   s" DEFLINEAR crtokb : CR-L2 ( crtokb -- crtokb crtokb ) dup ;"
   s" E-LINEAR-COPY" REJECTS
   s" DEFLINEAR crtokc : CR-L3 ( crtokc -- ) drop ;"
   s" E-LINEAR-DROP" REJECTS ;

: QUOTES ( -- )
   s" CR-Q1 ( n [ n -- n ] -- n ) execute" CAND-OK
   s" : CR-Q2 ( -- [ -- ] ) 1 {: v :} [: v drop ;] ;"
   s" E-LOCAL-ESCAPE" REJECTS ;

: STALE ( -- )
   s" : CR-C1 ( -- n ) [: 1 ;] catch 0= if else drop 0 then ;"
   ACCEPTS
   s" : CR-BOOM ( ^u8 -- ) drop 1 throw ; : CR-C2 ( ^u8 -- n ) [: CR-BOOM ;] catch {: v code:n :} v c@ ;"
   s" E-STALE-READ" REJECTS ;

: DEFER-RULE ( -- )
   s" defer CR-D ( n -- n ) : CR-D1 ( -- ) [: 1 + ;] is CR-D ;"
   ACCEPTS
   s" : CR-Y ( -- ) ; : CR-D2 ( -- ) ['] CR-Y is CR-Y ;"
   s" E-NOT-DEFERRED" REJECTS ;

: DOES-RULE ( -- )
   s" : CR-MK ( n -- ) create , does> ( -- n ) @ ;"
   ACCEPTS
   s" : CR-P ( -- ) does> ( -- n ) @ ;"
   s" E-DOES-UNCREATED" REJECTS ;

: BORROW ( -- )
   s" : CR-LEND ( R str [ R &str -- S ] -- S ) execute ;"
   ACCEPTS
   s" : CR-B2 ( &str -- ) drop ;"
   s" E-BAD-SIGNATURE" REJECTS ;

: PACKAGES ( -- )
   s" package CRPK public : W ( -- n ) 1 ; ;package CRPK:W drop"
   ACCEPTS
   s" package CRPK2 : H ( -- n ) 1 ; public ;package CRPK2:H drop"
   s" E-UNDEFINED" REJECTS
   s" package CRSL public : W ( -- n ) 1 ; seal-package ;package CRSL:W drop"
   ACCEPTS
   s" package CRSL2 public : W ( -- ) ; seal-package ;package package CRSL2"
   s" E-SEALED-PACKAGE" REJECTS ;

: INTERPRET ( -- )
   s" 1 2 + drop" ACCEPTS
   s" dup" s" E-INPUT-UNDERFLOW" REJECTS ;

\ ---- one triggering case per E-* code ----

: MATCH-CODES ( -- )
   s" SUMTYPE crm1 VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE : CR-M1 ( crm1 -- n ) MATCH nofam crok OF ENDOF ;MATCH ;"
   s" E-MATCH-UNKNOWN-FAMILY" REJECTS
   s" : CR-M2 ( -- n ) MATCH span n OF ENDOF ;MATCH ;"
   s" E-MATCH-FAMILY-KIND" REJECTS
   s" SUMTYPE crm3 VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE : CR-M3 ( n -- n ) MATCH crm3 crok OF ENDOF crerr OF ENDOF ;MATCH ;"
   s" E-MATCH-SCRUTINEE" REJECTS
   s" SUMTYPE crm4 VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE : CR-M4 ( crm4 -- n ) MATCH crm4 nosuch OF ENDOF ;MATCH ;"
   s" E-MATCH-UNKNOWN-VARIANT" REJECTS
   s" SUMTYPE crm5 VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE : CR-M5 ( crm5 -- n ) MATCH crm5 crok OF ENDOF crok OF ENDOF crerr OF ENDOF ;MATCH ;"
   s" E-MATCH-DUPLICATE-VARIANT" REJECTS
   s" SUMTYPE crm6 VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE : CR-M6 ( crm6 -- n ) MATCH crm6 crok drop OF ENDOF crerr OF ENDOF ;MATCH ;"
   s" E-MATCH-MISSING-OF" REJECTS
   s" SUMTYPE crmt VARIANT cra n ;VARIANT VARIANT crb n ;VARIANT VARIANT crc n ;VARIANT ;SUMTYPE : CR-M7 ( crmt -- n ) MATCH crmt crb OF ENDOF ;MATCH ;"
   s" E-MATCH-NONEXHAUSTIVE" REJECTS
   s" : CR-M8 ( n -- n ) ;match ;"
   s" E-MATCH-STRAY" REJECTS
   s" SUMTYPE crm7 VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE : CR-M9 ( crm7 -- n ) MATCH crm7 crok OF ENDOF crerr OF ENDOF ;"
   s" E-MATCH-UNTERMINATED" REJECTS
   s" SUMTYPE crm8 VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE : CR-M10 ( crm8 -- n ) [: MATCH crm8 crok OF ENDOF crerr OF ENDOF ;MATCH ;] execute ;"
   s" E-MATCH-QUOTATION" REJECTS
   s" SUMTYPE crmp<a,b> VARIANT crok a ;VARIANT VARIANT crerr b ;VARIANT ;SUMTYPE : CR-M11 ( crmp<a,b> -- a ) MATCH crmp crok OF ENDOF crerr OF ENDOF ;MATCH ;"
   s" E-MATCH-OPEN-ARGS" REJECTS
   s" SUMTYPE mjoin VARIANT ok ^u8 ;VARIANT VARIANT err n ;VARIANT ;SUMTYPE : CR-M12 ( mjoin -- n ) MATCH mjoin ok OF ENDOF err OF ENDOF ;MATCH ;"
   s" E-MATCH-BRANCH-JOIN" REJECTS
   s" : CR-M13 ( n -- n ) construct nofam crok ;"
   s" E-CONSTRUCT-UNKNOWN-FAMILY" REJECTS
   s" : CR-M14 ( -- n ) construct span n ;"
   s" E-CONSTRUCT-FAMILY-KIND" REJECTS
   s" SUMTYPE crm9 VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE : CR-M15 ( n -- crm9 ) construct crm9 nosuch ;"
   s" E-CONSTRUCT-UNKNOWN-VARIANT" REJECTS
   s" SUMTYPE crm10 VARIANT crok n ;VARIANT VARIANT crerr n ;VARIANT ;SUMTYPE : CR-M16 ( n -- crm10 ) construct crm10 ;"
   s" E-CONSTRUCT-UNTERMINATED" REJECTS
   S\" require src/lib/adt/result.f ENUM lrd-pair<a> VARIANT two FIELD x n FIELD y n ;VARIANT VARIANT one FIELD v a ;VARIANT ;ENUM : CR-M17 ( -- n ) [: s\" ab\" RESULT:OK construct lrd-pair one ;] drop 1 2 + ;"
   s" E-CONSTRUCT-WIDE" REJECTS ;

: CORE-CODES ( -- )
   s" variable CR-XV : CR-X1 ( -- ) CR-XV @ execute ;"
   s" E-EXEC-OPAQUE-XT" REJECTS
   s" : CR-X2 ( -- n ) [: 1 1 throw ;] catch drop ;"
   s" E-MISMATCH" REJECTS
   s" defer CR-HOOK ( init<p,n> -- ) : CR-X3 ( -- ) [: drop ;] is CR-HOOK ;"
   s" E-SCOPED-STORAGE" REJECTS
   s" : CR-X4 ( mut-view<p,q,a,u8> -- mut-view<p,q,a,u8> mut-view<p,q,a,u8> ) dup ;"
   s" E-C2-COPY" REJECTS
   s" : CR-X5 ( mut-view<p,q,a,u8> -- ) drop ;"
   s" E-C2-DROP" REJECTS
   s" require test/c2-init-types.f : CR-X6 ( mut-view<p,l,a,u8> c2irec forall<i inside [l,c2irec],[ mut-view<p,i,a,init<i,c2irec>> -- read-view<p,i,u8> mut-view<p,i,a,init<i,c2irec>> ]> -- read-view<p,l,u8> mut-view<p,l,a,u8> ) C2-MEM:WITH-INIT ;"
   s" E-C2-SCOPE-ESCAPE" REJECTS
   s" require test/c2-init-types.f : CR-X7 ( mut-view<p,l,a,u8> c2iopen<t> -- mut-view<p,l,a,u8> ) [: ;] C2-MEM:WITH-INIT ;"
   s" E-C2-INIT-RECORD" REJECTS
   s" require test/c2-init-types.f : CR-X8 ( mut-view<p,l,a,u8> c2irec forall<i inside [l,c2iempty],[ mut-view<p,i,a,init<i,c2iempty>> -- mut-view<p,i,a,init<i,c2iempty>> ]> -- mut-view<p,l,a,u8> ) C2-MEM:WITH-INIT ;"
   s" E-C2-BINDER" REJECTS
   s" : CR-SAME ( x x -- ) 2drop ; defer CR-MKR ( -- fresh-region-a ) : CR-X9 ( -- ) CR-MKR CR-MKR CR-SAME ;"
   s" E-RIGID-REGION-MISMATCH" REJECTS
   s" : CR-SAME ( x x -- ) 2drop ; defer CR-MKE ( -- fresh-extent-a ) defer CR-MKF ( -- fresh-extent-b ) : CR-X10 ( -- ) CR-MKE CR-MKF CR-SAME ;"
   s" E-RIGID-EXTENT-MISMATCH" REJECTS
   s" : CR-SAME2 ( x x -- ) 2drop ; defer CR-MKG ( -- fresh-gen-a ) : CR-X11 ( -- ) CR-MKG CR-MKG CR-SAME2 ;"
   s" E-RIGID-STALE-GENERATION" REJECTS
   s" : CR-X12 ( fresh-region-a -- fresh-gen-a ) ;"
   s" E-RIGID-DOMAIN-CONFUSION" REJECTS
   s" : CR-DOWN dup 0 > IF 1 - RECURSE THEN ;"
   s" E-UNCHECKABLE" REJECTS
   s" : CR-X13 ( -- ) nosuch-word ;"
   s" E-UNDEFINED" REJECTS
   s" :" s" E-MISSING-NAME" REJECTS
   s" defer CR-NS"
   s" E-MISSING-SIGNATURE" REJECTS
   s" TYPED-VARIABLE CR-TV nosuch"
   s" E-BAD-STORAGE" REJECTS
   s" package CRP DEFLINEAR crtokr private CAST: CR-BAD ( crtokr -- n ) public ;package"
   s" E-CAST-LINEAR" REJECTS
   s" package CRP2 private CAST: CR->XT ( n -- xt ) public ;package"
   s" E-CAST-CLASS" REJECTS
   s" 7 0 /" s" E-DIV-ZERO" REJECTS
   s" 0 throw" s" E-THROW-ZERO" REJECTS
   s" DEFLINEAR crtokd : CR-X14 ( crtokd -- ) {: t :} t drop ;"
   s" E-LINEAR-LOCAL" REJECTS
   s" DEFLINEAR crtokm : CR-X15 ( crtokm ^crtokm -- ) ! ;"
   s" E-LINEAR-MEMORY" REJECTS
   s" : CR-X16 ( -- ) [: ;] [: 1 ;] finally ;"
   s" E-FINALLY-CLEANUP" REJECTS
   s" defer CR-DN ( c -- c ) : CR-K ( [ c -- c ] -- ) is CR-DN ;"
   s" E-CALLABLE-NARROW" REJECTS
   s" STRUCTURE wbx<t> DERIVE addr FIELD a t FIELD b t ;STRUCTURE : CR-X17 ( ^wbx<u32> n -- ^wbx<u32> ) record-at ;"
   s" E-RECORD-AT-LAYOUT" REJECTS
   s" require src/lib/adt/option.f 3 OPTION:SOME dup"
   s" E-LAYOUT-VALUE" REJECTS
   s" require src/lib/adt/option.f 3 OPTION:SOME depth drop"
   s" E-DEPTH-WIDE" REJECTS
   s" require test/c2-field-loan-wrapper.f : CR-X18 ( mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> -- mut-view<b,i,a,init<i,C2-FIELD-LOAN-WRAPPER:outer>> ) [: ;] C2-MEM:WITH-FIELD absent ;"
   s" E-UNKNOWN-FIELD" REJECTS
   s" : CR-X19 ( -- ) ['] ffi-call drop ;"
   s" E-CAP-TRUSTED" REJECTS
   S\" : CR-X20 ( -- ) s\" 1\" evaluate ;"
   s" E-UNSAFE" REJECTS
   s" : CR-IMM 1 ; immediate : CR-X21 ( -- ) CR-IMM drop ;"
   s" E-UNMODELED-IMMEDIATE" REJECTS
   s" : CR-X22 ( -- ) i drop ;"
   s" E-NO-LOOP" REJECTS
   s" defer CR-LD ( c -- c ) : CR-MKQ ( -- [ c -- c ] ) [: ;] ; : CR-X23 ( n -- ) CR-MKQ swap 0 ?do dup is CR-LD 3 over execute drop drop [: drop 5 ;] loop drop ;"
   s" E-LOOP-CARRIED" REJECTS
   s" : CR-X24 ( -- ) then ;"
   s" E-CONTROL-ORPHAN" REJECTS
   s" : CR-X25 ( -- ) 3 0 do [: j drop ;] drop loop ;"
   s" E-NO-OUTER-LOOP" REJECTS
   s" : CR-X26 ( -- ) 3 0 do 1 >r loop ;"
   s" E-LOOP-RETURN-DEPTH" REJECTS
   s" : CR-X27 ( -- ) true if else else then ;"
   s" E-ELSE-TWICE" REJECTS
   s" : CR-X28 ( -- ) 3 0 do exit loop ;"
   s" E-EXIT-IN-LOOP" REJECTS
   s" ENUM choice first second ;ENUM : CR-X29 ( choice -- ) 3 0 do dup MATCH choice first OF unloop ENDOF second OF ENDOF ;MATCH loop drop ;"
   s" E-UNLOOP-JOIN" REJECTS
   s" : CR-X30 ( -- ) true if 1 drop ;"
   s" E-CONTROL-OPEN" REJECTS
   s" : CR-X31 ( n -- n ) {: a -- b :} a ;"
   s" E-BAD-LOCAL-SHAPE" REJECTS
   s" : CR-X32 ( nosuch -- ) drop ;"
   s" E-UNKNOWN-SIGNATURE-TYPE" REJECTS
   s" : CR-X33 ( ^ -- ) drop ;"
   s" E-BARE-PTR-SIGNATURE" REJECTS
   s" : CR-X34 ( option<n,n> -- ) drop ;"
   s" E-WRONG-ARITY" REJECTS
   s" : CR-X35 ( n -- n n -- ) ;"
   s" E-BAD-SIGNATURE" REJECTS
   s" : CR-X36 ( -- ) A:B:C ;"
   s" E-BAD-QUALIFIED" REJECTS
   s" : CR-STOP ( -- ) 5 throw ; : CR-X37 ( -- n ) CR-STOP 0 ;"
   s" E-DEAD-CODE" REJECTS
   s" : CR-X38 ( -- ) r> drop ;"
   s" E-RETURN-STACK" REJECTS
   s" STRUCTURE crbad FIELD x nosuch ;STRUCTURE"
   s" E-BAD-DECLARATION" REJECTS
   s" package CRP3 private CAST: CR-ARI ( n n -- n ) public ;package"
   s" E-CAST-ARITY" REJECTS
   S\" package CRP4\nNEWTYPE crntf\npublic ;package\npackage CRQ private CAST: CR-FAM ( n -- CRP4:crntf ) public ;package"
   s" E-CAST-FAM" REJECTS
   s" CAST: CR->P ( n -- ^u8 )"
   s" E-CAST-MINT" REJECTS
   s" CAST: CR-SC ( init<p,n> -- n )"
   s" E-CAST-SCOPE" REJECTS
   s" package CRP5 DEFLINEAR crtokp private LINEAR: CR-PAY ( n -- n ) public ;package"
   s" E-LINEAR-PAYLOAD" REJECTS
   s" package CRQ2 DEFLINEAR crtokq ;package package CRP6 private LINEAR: CR-OWN ( n -- crtokq ) public ;package"
   s" E-LINEAR-OWNER" REJECTS
   s" package CRP7 DEFLINEAR crtoks public LINEAR: CR-SC2 ( n -- crtoks ) ;package"
   s" E-LINEAR-SCOPE" REJECTS
   s" : CR-WS ( forall<p,[ a -- ]> -- ) drop ; : CR-X39 [: CR-WS ;] ;"
   s" E-BINDER-PLACE" REJECTS ;

: LEX-CODES ( -- )
   S\" c\" aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\" drop"
   s" E-COUNTED-STRING-TOO-LONG" REJECTS
   s" 99999999999999999999999"
   s" E-LITERAL-RANGE" REJECTS
   s" char ab" s" E-CHAR-TOO-LONG" REJECTS
   S\" s\" \" included" s" E-PATH-RANGE" REJECTS
   s" DYNAMIC-BUFFER CR-BU u8 $7FFFFFFFFFFFFFFF CR-BU-RESERVE"
   71 s" E-MEM-MAP" REJECTS-RC
   s" : CR-DUP ( -- ) ; : CR-DUP ( -- ) ;"
   s" E-DUPLICATE-DEFINITION" REJECTS
   s" : CR-DT ( -- ) create does> ( -- ) does> ( -- ) ;"
   s" E-DOES-TWICE" REJECTS
   s" using A:B" s" E-USING-BAD-NAME" REJECTS
   s" package CRA public ;package using CRA using CRA using CRA using CRA using CRA using CRA using CRA using CRA using CRA using CRA using CRA using CRA using CRA using CRA using CRA using CRA using CRA"
   s" E-USING-OVERFLOW" REJECTS
   s" ( never closed" s" E-UNTERMINATED-COMMENT" REJECTS
   s" package CRU public ;package using CRU ;using ;using"
   s" E-USING-UNBALANCED" REJECTS
   s" package CRUA public : AW ( -- n ) 1 ; ;package using CRUA package CRUQ ;using ;package"
   s" E-USING-OUTER" REJECTS
   s" package CRAA public : W ( -- n ) 1 ; ;package package CRBB public : W ( -- n ) 2 ; ;package using CRAA using CRBB W drop"
   s" E-USING-AMBIGUOUS" REJECTS ;

\ ---- exhaustive E-* scan ----

: FILE$ ( str -- str ) {: path:str :}
   path FILE-BUF 200000 FS:READ-ALL FILE-BUF swap >str ;

: E-CHAR? ( n -- bool ) {: c:n :}
   c [char] A >=  c [char] Z <=  and
   c [char] 0 >=  c [char] 9 <=  and  or
   c [char] - =  or ;

\ Record every s" E-..." spelling in text.
: SCAN$ ( str -- ) {: t:str :}
   t STR:LEN 5 - 0 max 0 ?do
      t i 5 STR:SLICE S\" s\" E-" STR:= if
         i 3 + {: at:n :}
         at begin dup t STR:LEN <
            if dup t STR:DATA swap + c@ E-CHAR?
            else false then
         while 1+ repeat {: end:n :}
         t at end at - STR:SLICE CODES BAG+
      then
   loop ;

\ Codes this host cannot raise from a short load.
: UNTRIG? ( str -- bool ) {: c:str :}
   c s" E-DIVERGENT-BARRIER" STR:=
   c s" E-LINEAR-EFFECT" STR:= or
   c s" E-ZERO-WIDTH" STR:= or
   c s" E-SCOPE-TYPE" STR:= or
   c s" E-CALLBACK-NOT-GENERIC" STR:= or
   c s" E-DICTIONARY-FULL" STR:= or
   c s" E-ENTRY-AT-LOAD" STR:= or ;

: CHECK-CODE ( str -- ) {: code:str :}
   code STR:LEN 0= if exit then
   code UNTRIG? if
      HITS VEC:BYTES code STR:CONTAINS? 0= TTRUE
   else
      code T-LABEL
      HITS VEC:BYTES code STR:CONTAINS? TTRUE
   then ;

: EACH-CODE ( -- )
   CODES VEC:BYTES {: bag:str :}
   0 bag STR:LEN 0 ?do
      bag STR:DATA i + c@ 10 = if
         {: start:n :}
         bag start i start - STR:SLICE CHECK-CODE
         i 1+
      then
   loop
   dup bag STR:LEN < if
      {: start:n :}
      bag start bag STR:LEN start - STR:SLICE CHECK-CODE
   else drop then ;

: COVER ( -- )
   s" src/core/render.f" FILE$ SCAN$
   s" src/core/rejection.f" FILE$ SCAN$
   s" every defined E-* code is triggered or listed" T-LABEL
   EACH-CODE ;

\ PROP draws a small unification body: even cases certify, odd
\ cases reject, and the checker must agree.
TYPED-VARIABLE RULE-RUN PROP:config

: RULE-CASE? ( -- bool )
   2 PROP:RND% 0= if
      s" CR-G ( n -- n ) 1 +" CHECK-QUIET-CANDIDATE! -1 =
   else
      s" CR-G ( n -- n ) drop" CHECK-QUIET-CANDIDATE! 0 =
   then ;

: RULES ( -- )
   UNIFY ROWS PARAMETRIC WIDEN POINTERS NOMINALS
   LINEAR QUOTES STALE DEFER-RULE DOES-RULE BORROW PACKAGES
   INTERPRET
   MATCH-CODES CORE-CODES LEX-CODES
   COVER
   32 RULE-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED RULE-RUN PROP-CONFIG:SEED !
   s" generated unification bodies agree with the checker" T-LABEL
   RULE-RUN [: RULE-CASE? ;] PROP:CHECK TTRUE ;

public

: RUN ( -- )
   T-RESET
   TIME:MONO-NS START-NS !
   0 HIT-N !
   RULES
   s" checker-rules: " type
   START-NS @ TIME:ELAPSED-MS FMT:.INT
   s" ms, " type  HIT-N @ FMT:.INT
   s" rejection codes recorded" type cr
   T-REPORT ;

;package

CHECKER-RULES:RUN
