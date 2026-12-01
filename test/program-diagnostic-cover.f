\ A call whose inputs sit over other values: each record shows the word's own
\ inputs and the cells that fill them, never the values below. A family
\ argument `r` is the float type, which a fresh region does not fill; a type
\ variable the call binds to `n` gets no note of it.
require src/lib/allocator.f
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
CHECK:MULTI-ERR-END . cr
s" ok" type cr
