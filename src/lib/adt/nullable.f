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

;package
