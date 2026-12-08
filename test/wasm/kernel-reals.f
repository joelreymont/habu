\ kernel-reals.f - the word a case text of test/wasm/kernel.f makes fma's three
\ doubles with.

require src/lib/ieee754.f

package WKERNEL-TEST
public

\ The doubles of three bit patterns.
: BITS>REALS ( n n n -- r r r ) {: x:n y:n z:n :}
   x IEEE754:BITS>F64 y IEEE754:BITS>F64 z IEEE754:BITS>F64 ;

;package
