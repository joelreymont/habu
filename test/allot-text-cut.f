\ A negative allot into a text forgets it.
require src/lib/test/assert.f

package ALLOT-TEXT-CUT

\ here lands 3 bytes into the text's length cell.
: CUT-TEXT ( -- )
   s" a negative allot into a text forgets it" T-LABEL
   s" allot-text-cut" INTERN:TEXT CELL - 3 +
   here NULL-PTR - - allot
   s" allot-text-cut" INTERN:FIND 0 T=
   align ;

: RUN ( -- )
   T-RESET CUT-TEXT T-REPORT ;
RUN
;package
