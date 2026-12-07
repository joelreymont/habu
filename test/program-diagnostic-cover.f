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
CHECK:MULTI-ERR-END . cr
s" ok" type cr
