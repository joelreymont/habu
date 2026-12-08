\ nullable.f - SOME and NONE make a nullable<a>; MATCH is the only way to the
\ address.
\ STORAGE CLASS. None.

package NULLABLE

private
CAST: >NONE ( n -- nullable<a> )
CAST: >SOME ( ^a -- nullable<a> )

public
: SOME ( ^a -- nullable<a> ) >SOME ;
: NONE ( -- nullable<a> ) 0 >NONE ;

\ Whether it holds a value.
: SOME? ( nullable<a> -- bool )
   MATCH nullable none OF 0 0= 0= ENDOF some OF drop 0 0= ENDOF ;MATCH ;

;package
