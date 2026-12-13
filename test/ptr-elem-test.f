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
: TAG-FIRST ( a tagged<a> -- a ) drop ;
: TAG-LAST ( tagged<a> a -- a ) nip ;
: PTR-FIRST ( a ^a -- a ) drop ;
: PTR-LAST ( ^a a -- a ) nip ;
: PTR-FETCH ( a ^a -- a ) nip @ ;

STRUCTURE by-value<a> FIELD x a ;STRUCTURE
STRUCTURE two FIELD x n FIELD y n ;STRUCTURE
: FAM-FIRST ( by-value<a> a -- a ) nip ;
: FAM-LAST ( a by-value<a> -- a ) drop ;
: FAM-OPEN ( by-value<a> a -- a ) drop PTR--ELEM--TEST-BY--VALUE:UNMAKE ;
: WRAP ( u8 -- by-value<u8> ) PTR--ELEM--TEST-BY--VALUE:MAKE ;
: WRAP2 ( u8 -- by-value<by-value<u8>> ) WRAP PTR--ELEM--TEST-BY--VALUE:MAKE ;
: UNWRAP ( by-value<u8> -- u8 ) PTR--ELEM--TEST-BY--VALUE:UNMAKE ;
defer BY-FIRST ( a by-value<a> -- a )
defer BY-LAST ( by-value<a> a -- a )
defer SAME ( a -- a )
defer UNPACK ( by-value<a> -- a )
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

: PICK-A ( a a -- a ) drop ;
: PICK-OUT ( [ -- a ] [ -- a ] -- a ) drop execute ;
: FEED-BOTH ( a [ a -- ] [ a -- ] -- ) drop execute ;
: PICK-PTR ( a ^a a -- a ) 2drop ;
: PICK3 ( a a a -- a ) 2drop ;
: PICK-N ( n a a -- a ) drop nip ;
: KEEP-OUT ( a [ a -- ] -- a ) drop ;
: KEEP-IN ( [ a -- ] a [ a -- ] -- [ a -- ] ) 2drop ;
: KEEP3 ( u8 i64 i64 -- u8 ) 2drop ;
: KEEP-BY ( by-value<a> [ a -- ] -- by-value<a> ) drop ;
: BY-KEEP ( [ a -- ] by-value<a> -- by-value<a> ) nip ;
: FEED-KEEP ( [ a -- ] a -- [ a -- ] ) drop ;
: KEEP-FEED ( a [ a -- ] -- [ a -- ] ) nip ;
STRUCTURE fed<a> FIELD f [ a -- ] ;STRUCTURE
: KEEP-FED ( by-value<a> fed<a> -- by-value<a> ) drop ;
\ Its local is the variable PICK-A binds: KEEP3 makes it `u8`.
: NARROW {: v :} v v PICK-A v v KEEP3 ;
: KEEPF ( a a a -- [ a -- ] ) 2drop drop [: drop ;] ;
: U8V ( -- u8 ) 1 ;
: I64V ( -- i64 ) 1 ;
\ Its local is the variable PICK3 binds, which I64V then moves up.
: FOLLOW {: c :} I64V c U8V PICK3 drop ;

STRUCTURE ph<a> FIELD x n ;STRUCTURE
STRUCTURE op<b> FIELD q [ by-value<b> -- ] ;STRUCTURE

: KEEP-PTR ( ^a a -- ^a ) drop ;
variable RAW-CELL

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
\ The checker cannot see what a NEWTYPE's or a phantom argument stands for: it pairs exactly.
\ An argument no value fills yet takes a nominal type.
: FAMILY-ARGUMENT ( -- )
   s" PE-HELD8 ( ^u8 -- n ) PTR--ELEM--TEST-HELD:MAKE TAKE-HELD" REJECTS
   s" PE-HELDN ( ^n -- n ) PTR--ELEM--TEST-HELD:MAKE TAKE-HELD" CERTIFIES
   s" PE-TAGGED8 ( ^u8 -- n ) >TAGGED TAKE-TAGGED" REJECTS
   s" PE-TAGGEDN ( ^n -- n ) >TAGGED TAKE-TAGGED" CERTIFIES
   s" PE-PHANTOM ( ph<u8> -- ph<i64> )" REJECTS
   s" PE-BY-VALUE ( by-value<u8> -- by-value<n> )" CERTIFIES
   s" PE-RESULT ( result<u8,n> -- result<n,n> )" CERTIFIES
   s" PE-FEED ( -- ) MAKE-FEED RUN-FEED" REJECTS   \ RUN-FEED would hand -5 to a [ u8 -- ] quotation
   s" PE-FEED-SAME ( -- ) MAKE-FEED-I64 RUN-FEED" CERTIFIES
   s" PE-FEED-WIDEN ( feed<u8> -- feed<i64> )" REJECTS
   s" PE-FEED-WIDEN-DIRECT ( [ u8 -- ] -- [ i64 -- ] )" REJECTS
   s" PE-FEED-NARROW ( feed<i64> -- feed<u8> )" CERTIFIES
   s" PE-FEED-NARROW-DIRECT ( [ i64 -- ] -- [ u8 -- ] )" CERTIFIES
   s" PE-OUT-WIDEN-DIRECT ( [ -- u8 ] -- [ -- i64 ] )" CERTIFIES
   s" PE-OUT-NARROW-DIRECT ( [ -- i64 ] -- [ -- u8 ] )" REJECTS
   s" PE-OUT-WIDEN-POINTEE ( ^[ -- u8 ] -- ^[ -- i64 ] )" REJECTS
   s" PE-FEED-FROM-N ( feed<n> -- feed<i64> )" CERTIFIES
   s" PE-FEED-FROM-N-DIRECT ( [ n -- ] -- [ i64 -- ] )" CERTIFIES
   \ An n input is not proof of i64, even when a callable hides the use.
   s" PE-FEED-TO-N ( feed<i64> -- feed<n> )" REJECTS
   s" PE-FEED-TO-N-DIRECT ( [ i64 -- ] -- [ n -- ] )" REJECTS
   s" PE-FEED-TO-N-CAST ( n feed<i64> -- ) PTR--ELEM--TEST-FEED:UNMAKE {: f :} [: >I64 f execute ;] execute" CERTIFIES
   s" PE-FEED-TO-N-DIRECT-CAST ( n [ i64 -- ] -- ) {: f :} [: >I64 f execute ;] execute" CERTIFIES
   s" PE-FEEDER ( -- ) MAKE-FEEDER RUN-FEEDER" CERTIFIES
   s" PE-FEEDER-WIDEN ( feeder<u8> -- feeder<i64> )" CERTIFIES
   s" PE-FEEDER-WIDEN-DIRECT ( [ [ u8 -- ] -- ] -- [ [ i64 -- ] -- ] )" CERTIFIES
   s" PE-PASS-WIDEN ( pass<u8> -- pass<i64> )" REJECTS
   s" PE-PASS-WIDEN-DIRECT ( [ u8 -- u8 ] -- [ i64 -- i64 ] )" REJECTS
   \ The same rule applies to a callable's result, not just an input.
   s" PE-PASS-FROM-N ( pass<n> -- pass<i64> )" REJECTS
   s" PE-PASS-FROM-N-DIRECT ( [ n -- n ] -- [ i64 -- i64 ] )" REJECTS
   s" PE-PASS-FROM-N-CAST ( i64 pass<n> -- i64 ) PTR--ELEM--TEST-PASS:UNMAKE {: f :} [: f execute >I64 ;] execute" CERTIFIES
   s" PE-PASS-FROM-N-DIRECT-CAST ( i64 [ n -- n ] -- i64 ) {: f :} [: f execute >I64 ;] execute" CERTIFIES
   s" PE-OP-WIDEN ( op<u8> -- op<i64> )" REJECTS
   s" PE-OP-WIDEN-DIRECT ( [ by-value<u8> -- ] -- [ by-value<i64> -- ] )" REJECTS
   s" PE-OP-NARROW ( op<i64> -- op<u8> )" CERTIFIES
   s" PE-OP-NARROW-DIRECT ( [ by-value<i64> -- ] -- [ by-value<u8> -- ] )" CERTIFIES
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
   \ A one-cell `a` takes no record, whether the family's slot or the bare
   \ `a` meets it first.
   REJECTION:CAPTURE
   s" PE-SLOT-FIRST ( by-value<u8> by-value<by-value<u8>> -- by-value<u8> ) BY-FIRST" CHECK-CANDIDATE! REJECTED T=
   REJECTION:BUFFER$ s" `a` in `BY-FIRST`'s effect is one cell; `by-value<u8>` is a declared type" STR:CONTAINS? TTRUE
   REJECTION:CAPTURE
   s" PE-SLOT-LAST ( by-value<by-value<u8>> by-value<u8> -- by-value<u8> ) BY-LAST" CHECK-CANDIDATE! REJECTED T=
   REJECTION:BUFFER$ s" `a` in `BY-LAST`'s effect is one cell; `by-value<u8>` is a declared type" STR:CONTAINS? TTRUE
   REJECTION:CAPTURE
   s" PE-SLOT-BARE ( by-value<u8> -- by-value<u8> ) SAME" CHECK-CANDIDATE! REJECTED T=
   REJECTION:BUFFER$ s" `a` in `SAME`'s effect is one cell; `by-value<u8>` is a declared type" STR:CONTAINS? TTRUE
   REJECTION:CAPTURE
   s" PE-SLOT-ONLY ( by-value<by-value<u8>> -- by-value<u8> ) UNPACK" CHECK-CANDIDATE! REJECTED T=
   REJECTION:BUFFER$ s" `a` in `UNPACK`'s effect is one cell; `by-value<u8>` is a declared type" STR:CONTAINS? TTRUE
   s" PE-SLOT-FIRST-U8 ( u8 by-value<u8> -- u8 ) BY-FIRST" CERTIFIES
   s" PE-SLOT-LAST-U8 ( by-value<u8> u8 -- u8 ) BY-LAST" CERTIFIES
   \ A word that only moves `a` takes one whichever comes first, though a
   \ phantom slot names `a` too.
   s" PE-PHANTOM-FIRST ( by-value<u8> tagged<by-value<u8>> -- by-value<u8> ) TAG-FIRST" CERTIFIES
   s" PE-PHANTOM-LAST ( tagged<by-value<u8>> by-value<u8> -- by-value<u8> ) TAG-LAST" CERTIFIES
   s" PE-PTR-FIRST ( by-value<u8> ^by-value<u8> -- by-value<u8> ) PTR-FIRST" CERTIFIES
   s" PE-PTR-LAST ( ^by-value<u8> by-value<u8> -- by-value<u8> ) PTR-LAST" CERTIFIES
   \ A fetch through `^a` makes `a` one cell.
   REJECTION:CAPTURE
   s" PE-PTR-FETCH ( by-value<u8> ^by-value<u8> -- by-value<u8> ) PTR-FETCH" CHECK-CANDIDATE! REJECTED T=
   REJECTION:BUFFER$ s" `a` in `PTR-FETCH`'s effect is one cell; `by-value<u8>` is a declared type" STR:CONTAINS? TTRUE
   REJECTION:CAPTURE
   s" PE-FAM-FOUND ( by-value<two> by-value<u8> -- by-value<u8> ) FAM-FIRST" CHECK-CANDIDATE! REJECTED T=
   REJECTION:BUFFER$ s" `FAM-FIRST` takes by-value<by-value<u8>> by-value<u8>" STR:CONTAINS? TTRUE
   REJECTION:BUFFER-OFF ;

\ ---- a variable several arguments name --------------------------------------
\ The call's variable ends as a type every argument fits, in either order: the
\ widest value's, the narrowest a quotation takes, or the pointee's.
: SHARED-VARIABLE ( -- )
   s" PE-VALUE-TOP ( u8 i64 -- i64 ) PICK-A" CERTIFIES
   s" PE-VALUE-DEEP ( i64 u8 -- i64 ) PICK-A" CERTIFIES
   s" PE-VALUE-TOP-U8 ( u8 i64 -- u8 ) PICK-A" REJECTS
   s" PE-VALUE-DEEP-U8 ( i64 u8 -- u8 ) PICK-A" REJECTS
   s" PE-OUT-TOP ( [ -- u8 ] [ -- i64 ] -- i64 ) PICK-OUT" CERTIFIES
   s" PE-OUT-DEEP ( [ -- i64 ] [ -- u8 ] -- i64 ) PICK-OUT" CERTIFIES
   s" PE-OUT-DEEP-U8 ( [ -- i64 ] [ -- u8 ] -- u8 ) PICK-OUT" REJECTS
   s" PE-IN-TOP ( u8 [ i64 -- ] [ u8 -- ] -- ) FEED-BOTH" CERTIFIES
   s" PE-IN-DEEP ( u8 [ u8 -- ] [ i64 -- ] -- ) FEED-BOTH" CERTIFIES
   s" PE-IN-TOP-I64 ( i64 [ i64 -- ] [ u8 -- ] -- ) FEED-BOTH" REJECTS
   s" PE-IN-DEEP-I64 ( i64 [ u8 -- ] [ i64 -- ] -- ) FEED-BOTH" REJECTS
   s" PE-POINTEE-WIDER ( u8 ^i64 u8 -- i64 ) PICK-PTR" CERTIFIES
   s" PE-POINTEE-FIXES ( i64 ^u8 u8 -- i64 ) PICK-PTR" REJECTS
   s" PE-SPLIT ( i64 -- u8 ) NARROW" REJECTS
   \ Where a pair fits both ways the variable takes the type that takes more.
   s" PE-TAKES-MORE ( addr cell i64 -- cell ) PICK3" CERTIFIES
   \ A narrower value turns a variable a quotation's input bound, unless the
   \ callee returns it as a quotation's input.
   s" PE-TURN ( u8 [ i64 -- ] -- u8 ) KEEP-OUT" CERTIFIES
   s" PE-TURN-HELD ( [ i64 -- ] u8 [ i64 -- ] -- [ i64 -- ] ) KEEP-IN" CERTIFIES
   \ A generic quotation literal and a declared callable meet in either order.
   s" PE-BACK ( [ i64 -- u8 ] -- ) [: dup drop ;] swap PICK-A drop" CERTIFIES
   s" PE-BACK-TOP ( [ i64 -- u8 ] -- ) [: dup drop ;] PICK-A drop" CERTIFIES
   s" PE-BACK-LOCAL ( [ i64 -- u8 ] -- ) {: q :} [: dup drop ;] q PICK-A drop" CERTIFIES
   s" PE-BACK-LOCAL-TOP ( [ i64 -- u8 ] -- ) {: q :} q [: dup drop ;] PICK-A drop" CERTIFIES
   \ Moves that could go back and forth through `n` end.
   s" PE-ROUND ( [ -- n i64 u8 ] [ -- i64 u8 n ] [ -- u8 n i64 ] -- [ -- u8 n i64 ] ) PICK3" REJECTS
   \ Neither below the other, `addr` and `i64` climb to `cell` in every order.
   s" PE-CLIMB-1 ( cell i64 addr -- cell ) PICK3" CERTIFIES
   s" PE-CLIMB-2 ( cell addr i64 -- cell ) PICK3" CERTIFIES
   s" PE-CLIMB-3 ( i64 cell addr -- cell ) PICK3" CERTIFIES
   s" PE-CLIMB-4 ( i64 addr cell -- cell ) PICK3" CERTIFIES
   s" PE-CLIMB-5 ( addr cell i64 -- cell ) PICK3" CERTIFIES
   s" PE-CLIMB-6 ( addr i64 cell -- cell ) PICK3" CERTIFIES
   s" PE-CLIMB-U8 ( u8 i64 addr -- cell ) PICK3" CERTIFIES
   \ A turn follows where the outputs hold the variable: through a family, and
   \ the other way under a quotation's input; a family's argument turns too.
   s" PE-TURN-BY ( by-value<u8> [ i64 -- ] -- by-value<u8> ) KEEP-BY" CERTIFIES
   s" PE-BY-TURN ( [ i64 -- ] by-value<u8> -- by-value<u8> ) BY-KEEP" CERTIFIES
   s" PE-TURN-FEED ( [ i64 -- ] u8 -- [ i64 -- ] ) FEED-KEEP" CERTIFIES
   s" PE-FEED-TURN ( u8 [ i64 -- ] -- [ i64 -- ] ) KEEP-FEED" CERTIFIES
   s" PE-TURN-NEST ( by-value<by-value<u8>> fed<by-value<i64>> -- by-value<by-value<u8>> ) KEEP-FED" CERTIFIES
   \ In every order the variable climbs to the lowest type above the arguments
   \ that the literal fits: here `i64`, which `addr` does not fit.
   s" PE-LIT-1 ( u8 i64 -- [ addr -- ] ) {: p q :} p 300 q KEEPF" REJECTS
   s" PE-LIT-2 ( u8 i64 -- [ addr -- ] ) {: p q :} q 300 p KEEPF" REJECTS
   s" PE-LIT-I64 ( u8 i64 -- [ i64 -- ] ) {: p q :} q 300 p KEEPF" CERTIFIES
   \ A local or a quotation's input the call's variable binds follows its moves.
   s" PE-FOLLOW ( i64 -- ) FOLLOW" CERTIFIES
   s" PE-FOLLOW-SWAP ( -- [ i64 -- i64 ] ) [: I64V swap U8V PICK3 ;]" CERTIFIES
   s" PE-FOLLOW-TOP ( -- [ i64 -- i64 ] ) [: U8V I64V PICK3 ;]" CERTIFIES
   \ A move that fits after its try failed on a callable's tail leaves the
   \ rejection to the next pair, here `str` for the `[ -- n ]` `a` moved to.
   REJECTION:CAPTURE
   s" PE-MOVE-THEN ( str [ [ -- n ] -- ] [ [ R -- S ] -- ] -- ) FEED-BOTH" CHECK-CANDIDATE! REJECTED T=
   REJECTION:BUFFER$ s" `FEED-BOTH` takes [ -- n ]" STR:CONTAINS? TTRUE
   REJECTION:BUFFER-OFF ;

\ ---- a strict pointee pair moving the variable onto an unbound one --------
\ `a` takes the pointee's unbound variable, so each check ends.
: REBIND ( -- )
   s" PE-REBIND-CELL ( -- ) RAW-CELL RAW-CELL KEEP-PTR drop" REJECTS
   s" PE-REBIND-CELL-OK ( -- ) RAW-CELL 0 KEEP-PTR drop" CERTIFIES
   s" PE-REBIND-PARAM ( ^b -- ) dup KEEP-PTR drop" REJECTS
   s" PE-REBIND-PARAM-OK ( ^b b -- ) KEEP-PTR drop" CERTIFIES ;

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
   SHARED-VARIABLE
   REBIND
   UNCHANGED
   T-REPORT ;

RUN

;package
