\ fault-private.f - a qualified call of a private word of a package whose
\ public section declares an error code.
require src/lib/error.f

package RQC-PL
private
: HIDDEN ( n -- n ) 2 * ;
public
-9990 s" a probe fault" ERROR:FAULT E-RQC-PL
: SHOWN ( n -- n ) HIDDEN ;
;package

package RQC-CALLER
: RQC-Y ( n -- n ) RQC-PL:HIDDEN ;
;package
