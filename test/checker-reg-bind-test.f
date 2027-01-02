\ checker-reg-bind-test.f - CHECKER-REG:TS-AT-XT is bound before check-walk
\ parks a segment, and an unbound defer of that shape throws instead of answering.

require src/lib/test/assert.f

package CHECKER-REG-BIND-TEST

private

defer UNBOUND ( -- )

: UNBOUND-THROWS? ( -- bool )
   ['] UNBOUND catch 0<> ;

public

: RUN ( -- )
   T-RESET
   s" an unbound TS-AT defer throws" T-LABEL
   UNBOUND-THROWS? TTRUE
   T-REPORT ;

;package

CHECKER-REG-BIND-TEST:RUN
