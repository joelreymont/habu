\ buffer-reserved.f - fills a DYNAMIC-BUFFER and counts it in a variable at
\ top level: the build is rejected LINKER:E-BUFFER-RESERVED at ENDS's
\ declaration, since a build keeps the count and empties the buffer.

package FILE-OBJECTS-BUFFER-RESERVED
DYNAMIC-BUFFER ENDS n
variable N-KEYS
defer SEAM ( -- n )

: ADD+ ( n -- ) {: v:n :}
   N-KEYS @ 1+ ENDS-RESERVE
   v N-KEYS @ ENDS !
   1 N-KEYS +! ;
: SEVEN ( -- n ) 7 ;

: BIND ( -- ) [: SEVEN ;] is SEAM ;
BIND
5 ADD+

global
: MAIN ( -- )
   s" seam " type SEAM .
   s" count " type N-KEYS @ .
   s" last " type N-KEYS @ 1- ENDS @ .
   9 ADD+
   s" added, last " type N-KEYS @ 1- ENDS @ . ;
;package
