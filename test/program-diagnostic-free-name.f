\ program-diagnostic-free-name.f - a rejected BADX in two multi-error loads, a
\ rejected and a good BADY in one, and a rejected BADV then a TYPED-VARIABLE.
package PROGRAM-DIAG-FREE-NAME
public
: START ( -- ) CHECK:MULTI-ERR-BEGIN ;
: FINISH ( -- n ) CHECK:MULTI-ERR-END ;
;package

PROGRAM-DIAG-FREE-NAME:START
: BADX ( n -- ) drop drop ;
PROGRAM-DIAG-FREE-NAME:FINISH .
PROGRAM-DIAG-FREE-NAME:START
: BADX ( n -- ) drop drop ;
PROGRAM-DIAG-FREE-NAME:FINISH .
PROGRAM-DIAG-FREE-NAME:START
: BADY ( n -- ) drop drop ;
: BADY ( n -- n ) 1+ ;
5 BADY .
PROGRAM-DIAG-FREE-NAME:FINISH .
PROGRAM-DIAG-FREE-NAME:START
: BADV ( n -- ) drop drop ;
TYPED-VARIABLE BADV n
PROGRAM-DIAG-FREE-NAME:FINISH .
s" ok" type cr
