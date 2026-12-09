\ A call or applied quotation whose inputs sit over other values: expected and
\ found show its own inputs and the cells that fill them, the inferred effect
\ the values below too. A family argument `r` is the float type, which a fresh
\ region does not fill; a type variable the call binds to `n` gets no note of it.
require src/lib/allocator.f
require src/lib/span.f
CHECK:MULTI-ERR-BEGIN
TYPED-VARIABLE PDC-V str
: PDC-STORE ( n -- n ) s" abcde" str> PDC-V ! ;
defer PDC-LEN ( str -- n )
: PDC-CALL ( n -- n n ) s" abc" str> PDC-LEN ;
: PDC-ONE ( -- n ) 1 PDC-LEN ;
: PDC-TWO ( n n -- ) 2drop ;
: PDC-WIDE ( n -- ) PDC-V @ PDC-TWO ;
defer PDC-REGION ( -- ALLOC:region<fresh-region-q> )
: PDC-IN-FLOAT ( ALLOC:region<r> -- ) drop ;
: PDC-FRESH ( -- ) PDC-REGION PDC-IN-FLOAT ;
: PDC-PAIR ( ALLOC:region<a> a -- ) drop drop ;
: PDC-BOUND ( -- ) PDC-REGION 5 PDC-PAIR ;
: PDC-BELOW ( n SPAN:span<n> -- n ) SPAN:BYTES SPAN:CELL-LEN ;
: PDC-EXEC ( n -- ) true [: + ;] execute 7 ;
: PDC-EXEC-TWO ( n n -- ) true [: + dup ;] execute ;
: PDC-CATCH ( n n -- ) true [: + ;] catch ;
: PDC-CATCH-EVEN ( n -- ) true [: 1 + ;] catch ;
: PDC-ZERO? ( n -- bool ) 0 = ;
: PDC-CATCH-KIND ( -- ) PDC-V [: PDC-ZERO? ;] catch ;
: PDC-FINALLY ( n n n -- ) true [: + ;] [: ;] finally ;
\ The input of PDC-OPTION has no fixed width, so the rows below it show as letters.
: PDC-OPTION ( option<a> -- n ) drop 5 ;
: PDC-OPEN ( n -- ) 5 PDC-OPTION 7 ;
: PDC-PASS ( -- ) PDC-V true [: over drop 1 + ;] execute ;
: PDC-PASS-CATCH ( -- ) PDC-V true [: over drop 1 + ;] catch ;
: PDC-KEEP ( n a -- a ) nip ;
: PDC-KEEPS ( -- ) true PDC-V PDC-KEEP ;
: PDC-SAME ( a a -- a ) drop ;
: PDC-SHARE ( -- ) PDC-V 5 PDC-SAME ;
: PDC-UNDER ( a n -- a ) drop ;
: PDC-LETTER ( a -- ) true PDC-UNDER ;
\ The quotation's `a` is the definition's: the ^a that does not fit says nothing of it.
: PDC-HELD ( a ^a [ a n -- a ] -- a ) {: x p q :} p 5 q execute ;
DEFLINEAR pdc-own
defer PDC-OWN ( -- pdc-own )
defer PDC-TWICE ( a n -- a a )
: PDC-LINEAR ( -- ) PDC-OWN true PDC-TWICE ;
STRUCTURE pdc-two FIELD x n FIELD y n ;STRUCTURE
defer PDC-2 ( -- pdc-two )
defer PDC-TURN ( a b c n -- c b a )
: PDC-SPLIT ( -- ) PDC-V PDC-2 true PDC-TURN ;
\ A store, fetch or atomic-cas rejected before it runs takes its inputs, a
\ record's two cells too; an earlier rejection is the one that shows the effect.
TYPED-VARIABLE PDC-N n
: PDC-STORED ( -- ) PDC-OWN true 1 + drop PDC-N ! ;
: PDC-SWAPPED ( n -- ) 5 PDC-OWN true 1 + drop PDC-N atomic-cas drop ;
STRUCTURE pdc-lin FIELD z pdc-own FIELD w n ;STRUCTURE
defer PDC-LIN ( -- pdc-lin )
defer PDC-LINP ( -- ^pdc-lin )
: PDC-LSTORED ( bool -- ) PDC-LIN true 1 + drop PDC-LINP ! ;
: PDC-LFETCHED ( str -- ) true 1 + drop PDC-LINP @ ;
defer PDC-2P ( -- ^pdc-two )
: PDC-BUMP2 ( pdc-two -- pdc-two ) drop PDC-2 7 throw ;
: PDC-STALE2 ( pdc-two -- ) ['] PDC-BUMP2 catch {: code:n :} true 1 + drop PDC-2P ! ;
: PDC-OWNED ( ^pdc-own -- ) true 1 + drop @ ;
: PDC-OLD ( -- ) true 1 + drop 5 PDC-OWN PDC-N atomic-cas ;
: PDC-STALE1 ( n -- ) [: drop 3 7 throw ;] catch {: code:n :} true 1 + drop PDC-N ! ;
: PDC-STALECAS ( n -- n ) 5 swap [: drop 3 7 throw ;] catch {: code:n :} true 1 + drop PDC-N atomic-cas ;
\ A rejected `is` takes the callable it judged.
defer PDC-DX ( [ -- ] -- )
: PDC-RUN2 ( n -- ) drop ;
: PDC-INST2 ( -- ) 5 ['] PDC-RUN2 is PDC-DX drop ;
: PDC-RUN ( [ -- ] -- ) execute ;
defer PDC-DR ( [ -- renders ] -- )
: PDC-INST ( -- ) ['] PDC-RUN is PDC-DR ;
\ A store over a non-pointer top takes a record's two cells for its value, and
\ a variable input above a fixed one takes the whole record.
: PDC-STORE2 ( pdc-two -- ) 5 ! ;
: PDC-STALE3 ( n pdc-two -- ) [: drop 3 7 throw ;] catch {: code:n :} true 1 + drop 5 ! drop ;
: PDC-KEEP2 ( -- ) true PDC-2 PDC-KEEP ;
\ A variable input below a fixed one that takes a record's top cell takes the
\ rest of the record.
defer PDC-F2 ( a n -- )
: PDC-PUT2 ( n pdc-two -- ) ! ;
: PDC-Y2 ( pdc-two -- ) PDC-F2 ;
\ A call whose quotations do not fit its row-polymorphic inputs.
: PDC-APPLY ( R [ R -- R ] -- R ) execute ;
: PDC-QPAIR ( -- n ) [: 1 die ;] [: drop [: ;] ;] PDC-APPLY execute 0 ;
CHECK:MULTI-ERR-END . cr
s" ok" type cr
