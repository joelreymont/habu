\ ptr-elem-test.f - a pointer's element type is part of the checker type.
\ `^u8` and `^n` are rejected for each other in both directions at every
\ place types meet, a family's argument under a pointer included; value widening
\ (u8 -> n) is unchanged. Each case is a whole definition certified by
\ CHECK-QUIET-CANDIDATE!, and each reject has a control differing only in the
\ element type, so rejecting all pointer traffic fails.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/adt/nullable.f
require src/lib/adt/result.f

package PTR-ELEM-TEST

\ ---- words the candidate definitions call ----------------------------------
public

: TAKE-U8 ( ^u8 -- n )   c@ ;
: TAKE-CELL ( ^n -- n )   @ ;
: TAKE-PP ( ^^u8 -- ^u8 )   @ ;
: TAKE-VAR ( ^a -- ^a ) ;
: WANT-U32 ( u32 -- n ) ;

STRUCTURE held<a> FIELD p ^a ;STRUCTURE
: TAKE-HELD ( held<n> -- n ) PTR--ELEM--TEST-HELD:UNMAKE @ ;

NEWTYPE tagged<a>
private
CAST: MINT ( ^a -- tagged<a> )
CAST: BARE ( tagged<a> -- ^a )
public
: >TAGGED ( ^a -- tagged<a> ) MINT ;
: TAGGED> ( tagged<a> -- ^a ) BARE ;
: TAKE-TAGGED ( tagged<n> -- n ) TAGGED> @ ;

STRUCTURE by-value<a> FIELD x a ;STRUCTURE
STRUCTURE two FIELD x n FIELD y n ;STRUCTURE
: FAM-FIRST ( by-value<a> a -- a ) nip ;
: FAM-LAST ( a by-value<a> -- a ) drop ;
: FAM-OPEN ( by-value<a> a -- a ) drop PTR--ELEM--TEST-BY--VALUE:UNMAKE ;
: WRAP ( u8 -- by-value<u8> ) PTR--ELEM--TEST-BY--VALUE:MAKE ;
: WRAP2 ( u8 -- by-value<by-value<u8>> ) WRAP PTR--ELEM--TEST-BY--VALUE:MAKE ;
: UNWRAP ( by-value<u8> -- u8 ) PTR--ELEM--TEST-BY--VALUE:UNMAKE ;
NEWTYPE handle

STRUCTURE feed<a> FIELD f [ a -- ] ;STRUCTURE
: RUN-FEED ( feed<i64> -- ) PTR--ELEM--TEST-FEED:UNMAKE -5 swap execute ;
: SHOW-U8 ( u8 -- ) drop ;
: MAKE-FEED ( -- feed<u8> ) [: SHOW-U8 ;] PTR--ELEM--TEST-FEED:MAKE ;
: MAKE-FEED-I64 ( -- feed<i64> ) [: drop ;] PTR--ELEM--TEST-FEED:MAKE ;

STRUCTURE feeder<a> FIELD f [ [ a -- ] -- ] ;STRUCTURE
: TAKE-I64 ( i64 -- ) drop ;
: RUN-FEEDER ( feeder<i64> -- ) PTR--ELEM--TEST-FEEDER:UNMAKE [: TAKE-I64 ;] swap execute ;
: FEED-5 ( [ u8 -- ] -- ) 5 swap execute ;
: MAKE-FEEDER ( -- feeder<u8> ) [: FEED-5 ;] PTR--ELEM--TEST-FEEDER:MAKE ;

STRUCTURE pass<a> FIELD f [ a -- a ] ;STRUCTURE

STRUCTURE ph<a> FIELD x n ;STRUCTURE
STRUCTURE op<b> FIELD q [ ph<b> -- ] ;STRUCTURE

private

\ Verdicts CHECK-QUIET-CANDIDATE! answers.
-1 constant CERTIFIED
0 constant REJECTED

: REJECTS ( str -- )
   CHECK-QUIET-CANDIDATE! REJECTED T= ;

: CERTIFIES ( str -- )
   CHECK-QUIET-CANDIDATE! CERTIFIED T= ;

\ ---- direct call ------------------------------------------------------------
: DIRECT ( -- )
   s" PE-PASS8-DIRECT ( ^n -- n ) TAKE-U8" REJECTS
   s" PE-PASSN-DIRECT ( ^u8 -- n ) TAKE-CELL" REJECTS
   s" PE-SAME8-DIRECT ( ^u8 -- n ) TAKE-U8" CERTIFIES
   s" PE-SAMEN-DIRECT ( ^n -- n ) TAKE-CELL" CERTIFIES ;

\ ---- qualified call ---------------------------------------------------------
\ A PKG:WORD call resolves through a different path than a bare call, so the
\ element check has to hold there too.
: QUALIFIED ( -- )
   s" PE-PASS8-QUAL ( ^n -- n ) PTR-ELEM-TEST:TAKE-U8" REJECTS
   s" PE-PASSN-QUAL ( ^u8 -- n ) PTR-ELEM-TEST:TAKE-CELL" REJECTS
   s" PE-SAME8-QUAL ( ^u8 -- n ) PTR-ELEM-TEST:TAKE-U8" CERTIFIES
   s" PE-SAMEN-QUAL ( ^n -- n ) PTR-ELEM-TEST:TAKE-CELL" CERTIFIES ;

\ ---- typed local ------------------------------------------------------------
: TYPED-LOCAL ( -- )
   s" PE-PASS8-LOCAL ( ^n -- n ) {: p:^ :} p TAKE-U8" REJECTS
   s" PE-PASSN-LOCAL ( ^u8 -- n ) {: p:^ :} p TAKE-CELL" REJECTS
   s" PE-SAME8-LOCAL ( ^u8 -- n ) {: p:^ :} p TAKE-U8" CERTIFIES
   s" PE-SAMEN-LOCAL ( ^n -- n ) {: p:^ :} p TAKE-CELL" CERTIFIES ;

\ ---- quotation reached through a call chain ---------------------------------
\ A quotation's effect is unified where it is executed; `catch` forces it to be
\ stack-preserving, so the pointer round-trips on the data stack.
: QUOTATION ( -- )
   s" PE-PASS8-QUOT ( ^n -- ^n ) [: dup TAKE-U8 drop ;] catch drop" REJECTS
   s" PE-PASSN-QUOT ( ^u8 -- ^u8 ) [: dup TAKE-CELL drop ;] catch drop" REJECTS
   s" PE-SAME8-QUOT ( ^u8 -- ^u8 ) [: dup TAKE-U8 drop ;] catch drop" CERTIFIES
   s" PE-SAMEN-QUOT ( ^n -- ^n ) [: dup TAKE-CELL drop ;] catch drop" CERTIFIES ;

\ ---- control-flow join -----------------------------------------------------
: JOIN ( -- )
   s" PE-JOIN-CONSUME ( ^u8 ^n bool -- n ) IF drop ELSE nip THEN TAKE-U8" REJECTS
   s" PE-JOIN-MIXED-OUT ( ^u8 ^n bool -- ^u8 ) IF drop ELSE nip THEN" REJECTS
   s" PE-JOIN-MIXED-OUT-N ( ^u8 ^n bool -- ^n ) IF drop ELSE nip THEN" REJECTS
   s" PE-JOIN-SAME ( ^u8 ^u8 bool -- n ) IF drop TAKE-U8 ELSE nip TAKE-U8 THEN" CERTIFIES
   s" PE-JOIN-SAME-OUT ( ^u8 ^u8 bool -- ^u8 ) IF drop ELSE nip THEN" CERTIFIES ;

\ ---- memory access through the wrong element -------------------------------
\ Cell `@` over a byte span is the width rule's rejection; byte `c@` over a cell
\ span is the pointee rule's.
: MEMORY-ACCESS ( -- )
   s" PE-CELL-FETCH-BYTES ( ^u8 -- n ) @" REJECTS
   s" PE-BYTE-FETCH-CELLS ( ^n -- n ) c@" REJECTS
   s" PE-BYTE-STORE-CELLS ( n ^n -- ) c!" REJECTS
   s" PE-BYTE-FETCH-BYTES ( ^u8 -- n ) c@" CERTIFIES
   s" PE-CELL-FETCH-CELLS ( ^n -- n ) @" CERTIFIES ;

\ ---- widening is a value rule, not a pointee rule --------------------------
\ Every concrete element pair stays distinct under a pointer, `n` and `cell`
\ included.
: WIDENING ( -- )
   s" PE-WIDEN-VALUE ( u8 -- n ) WANT-U32" CERTIFIES
   s" PE-WIDEN-VALUE-N ( u32 -- n ) TAKE-CELL drop 0" REJECTS
   s" PE-WIDEN-POINTEE-U32 ( ^u32 -- n ) TAKE-CELL" REJECTS
   s" PE-WIDEN-POINTEE-U8 ( ^u8 -- n ) TAKE-CELL" REJECTS
   s" PE-WIDEN-POINTEE-CELL ( ^cell -- n ) TAKE-CELL" REJECTS ;

\ ---- family argument --------------------------------------------------------
\ The checker cannot see what a NEWTYPE holds, so its argument pairs exactly.
\ An argument no value fills yet takes a nominal type.
: FAMILY-ARGUMENT ( -- )
   s" PE-HELD8 ( ^u8 -- n ) PTR--ELEM--TEST-HELD:MAKE TAKE-HELD" REJECTS
   s" PE-HELDN ( ^n -- n ) PTR--ELEM--TEST-HELD:MAKE TAKE-HELD" CERTIFIES
   s" PE-TAGGED8 ( ^u8 -- n ) >TAGGED TAKE-TAGGED" REJECTS
   s" PE-TAGGEDN ( ^n -- n ) >TAGGED TAKE-TAGGED" CERTIFIES
   s" PE-BY-VALUE ( by-value<u8> -- by-value<n> )" CERTIFIES
   s" PE-RESULT ( result<u8,n> -- result<n,n> )" CERTIFIES
   s" PE-FEED ( -- ) MAKE-FEED RUN-FEED" REJECTS   \ RUN-FEED would hand -5 to a [ u8 -- ] quotation
   s" PE-FEED-SAME ( -- ) MAKE-FEED-I64 RUN-FEED" CERTIFIES
   s" PE-FEED-WIDEN ( feed<u8> -- feed<i64> )" REJECTS
   s" PE-FEED-WIDEN-DIRECT ( [ u8 -- ] -- [ i64 -- ] )" REJECTS
   s" PE-FEED-NARROW ( feed<i64> -- feed<u8> )" CERTIFIES
   s" PE-FEED-NARROW-DIRECT ( [ i64 -- ] -- [ u8 -- ] )" CERTIFIES
   s" PE-FEED-FROM-N ( feed<n> -- feed<i64> )" CERTIFIES
   s" PE-FEED-FROM-N-DIRECT ( [ n -- ] -- [ i64 -- ] )" CERTIFIES
   s" PE-FEED-TO-N ( feed<i64> -- feed<n> )" CERTIFIES
   s" PE-FEED-TO-N-DIRECT ( [ i64 -- ] -- [ n -- ] )" CERTIFIES
   s" PE-FEEDER ( -- ) MAKE-FEEDER RUN-FEEDER" CERTIFIES
   s" PE-FEEDER-WIDEN ( feeder<u8> -- feeder<i64> )" CERTIFIES
   s" PE-FEEDER-WIDEN-DIRECT ( [ [ u8 -- ] -- ] -- [ [ i64 -- ] -- ] )" CERTIFIES
   s" PE-PASS-WIDEN ( pass<u8> -- pass<i64> )" REJECTS
   s" PE-PASS-WIDEN-DIRECT ( [ u8 -- u8 ] -- [ i64 -- i64 ] )" REJECTS
   s" PE-PASS-FROM-N ( pass<n> -- pass<i64> )" CERTIFIES
   s" PE-PASS-FROM-N-DIRECT ( [ n -- n ] -- [ i64 -- i64 ] )" CERTIFIES
   s" PE-OP-WIDEN ( op<u8> -- op<i64> )" REJECTS
   s" PE-OP-WIDEN-DIRECT ( [ ph<u8> -- ] -- [ ph<i64> -- ] )" REJECTS
   s" PE-OP-NARROW ( op<i64> -- op<u8> )" CERTIFIES
   s" PE-OP-NARROW-DIRECT ( [ ph<i64> -- ] -- [ ph<u8> -- ] )" CERTIFIES
   s" PE-NONE ( -- nullable<handle> ) NULLABLE:NONE" CERTIFIES ;

\ ---- a variable a by-value family also names -------------------------------
\ It takes a one-cell record whether the family comes first or last.
: FAMILY-VARIABLE ( -- )
   5 WRAP2 6 WRAP FAM-FIRST UNWRAP 6 T=
   7 WRAP 8 WRAP2 FAM-LAST UNWRAP 7 T=
   9 WRAP2 5 WRAP FAM-OPEN UNWRAP 9 T=
   REJECTION:CAPTURE
   s" PE-FAM-WIDE ( by-value<two> two -- two ) FAM-FIRST" CHECK-CANDIDATE! REJECTED T=
   REJECTION:BUFFER$ s" `a` in `FAM-FIRST`'s effect is one cell; `two` is 2 cells" STR:CONTAINS? TTRUE
   REJECTION:CAPTURE
   s" PE-FAM-FOUND ( by-value<two> by-value<u8> -- by-value<u8> ) FAM-FIRST" CHECK-CANDIDATE! REJECTED T=
   REJECTION:BUFFER$ s" `FAM-FIRST` takes by-value<by-value<u8>> by-value<u8>" STR:CONTAINS? TTRUE
   REJECTION:BUFFER-OFF ;

\ ---- unchanged behaviour ---------------------------------------------------
: UNCHANGED ( -- )
   s" PE-PP-SAME ( ^^u8 -- ^u8 ) TAKE-PP" CERTIFIES
   s" PE-PP-MIXED ( ^^n -- ^u8 ) TAKE-PP" REJECTS
   s" PE-PP-DEPTH ( ^u8 -- ^u8 ) TAKE-PP" REJECTS
   s" PE-VAR-FROM-U8 ( ^u8 -- ^u8 ) TAKE-VAR" CERTIFIES
   s" PE-VAR-FROM-N ( ^n -- ^n ) TAKE-VAR" CERTIFIES
   s" PE-BARE-N ( n -- n ) TAKE-U8" REJECTS
   s" PE-BARE-N-CELL ( n -- n ) TAKE-CELL" REJECTS ;

public

: RUN ( -- )
   T-RESET
   DIRECT
   QUALIFIED
   TYPED-LOCAL
   QUOTATION
   JOIN
   MEMORY-ACCESS
   WIDENING
   FAMILY-ARGUMENT
   FAMILY-VARIABLE
   UNCHANGED
   T-REPORT ;

RUN

;package
