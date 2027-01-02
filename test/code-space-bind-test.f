\ code-space-bind-test.f - CODE-SPACE:FALSE-XT is bound before the first
\ FITS? call, and an unbound defer of that shape throws instead of answering.

require src/lib/test/assert.f

package CODE-SPACE-BIND-TEST

private

defer UNBOUND ( -- bool )

: FITS-SHORT? ( -- bool )
   s" ab" 1 0 CODE-SPACE:FITS? ;

: UNBOUND-THROWS? ( -- bool )
   ['] UNBOUND catch nip 0<> ;

public

: RUN ( -- )
   T-RESET
   s" bound FITS? accepts a short name" T-LABEL
   FITS-SHORT? TTRUE
   s" an unbound false defer throws" T-LABEL
   UNBOUND-THROWS? TTRUE
   T-REPORT ;

;package

CODE-SPACE-BIND-TEST:RUN
