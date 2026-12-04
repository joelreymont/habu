\ buffer-released.f - buffer-reserved.f with its top level releasing ENDS and
\ zeroing the count: the build passes, and MAIN finds count 0 and adds one.

package FILE-OBJECTS-BUFFER-RELEASED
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
ENDS-RELEASE  0 N-KEYS !

global
: MAIN ( -- )
   s" seam " type SEAM .
   s" count " type N-KEYS @ .
   9 ADD+
   s" added, last " type N-KEYS @ 1- ENDS @ . ;
;package
