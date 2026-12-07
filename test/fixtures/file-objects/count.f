\ count.f - a counter and a greeting the other fixture files use, LATER, which
\ reopen.f stores an xt into, MARKED, the cell reopen.f marks, and SPARE, which
\ mark.f stores an xt into.

package FILE-OBJECTS-COUNT
public
variable TALLY
defer LATER ( -- n )
variable MARKED
variable SPARE
: BUMP ( -- ) TALLY @ 1 + TALLY ! ;
: HI ( -- ) ." Hi" cr ;
;package

\ A package with no private wordlist: reopen.f gives it one.
: FILE-OBJECTS-LATE:ONE ( -- n ) 1 ;

\ Ends on a cell, so shape.f's data starts where count.f's ends.
align
