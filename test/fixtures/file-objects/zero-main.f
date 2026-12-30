\ computed zero throw through a compiled application
package FILE-OBJECTS-ZERO
private
: Z ( n -- ) throw ;
public
: RAISE ( -- ) s" " STR:LEN Z ;
;package
