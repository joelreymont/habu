\ alpha.f - LCF-ALPHA's LCF-SHOW and LCF-BETA's private homonym.

package LCF-ALPHA
public

\ Shows a number.
: LCF-SHOW ( n -- ) drop ;

: LCF-TWICE ( n -- ) dup LCF-SHOW LCF-SHOW ;
;package

package LCF-BETA

\ LCF-BETA's own.
: LCF-SHOW ( n -- ) drop ;
: LCF-RUN ( -- ) 1 LCF-SHOW ;
;package
