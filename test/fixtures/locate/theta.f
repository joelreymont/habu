\ theta.f - LCF-THETA's LCF-TICK, used in one part and shadowed in another.

package LCF-THETA
: LCF-TICK ( -- ) ;

package LCF-NEAR
: LCF-TOCK ( -- ) LCF-TICK ;
;package

package LCF-OWN
: LCF-TICK ( -- ) ;
: LCF-TOCK ( -- ) LCF-TICK ;
;package
;package
