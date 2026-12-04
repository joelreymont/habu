\ bignum-test.f - BIGNUM:COMPARE, BIGNUM:DIVIDE and MUL's trimmed product on
\ naturals built from literal limbs.
\ Run: bin/hb --load src/lib/bignum-test.f

require src/lib/test/assert.f
require src/lib/bignum.f

package BIGNUM-TEST
using BIGNUM

create A-BUF 8 BYTES allot
create B-BUF 8 BYTES allot
create Q-BUF 8 BYTES allot
create W-BUF 8 BYTES allot
: A ( -- ^n ) A-BUF CELL-VIEW ;
: B ( -- ^n ) B-BUF CELL-VIEW ;
: Q ( -- ^n ) Q-BUF CELL-VIEW ;
: W ( -- ^n ) W-BUF CELL-VIEW ;

\ Gives big a capacity of limbs and the value of one limb.
: FRESH ( n n ^n -- )
   {: limbs:n limb:n big:^ :}
   limbs big INIT  limb big SET ;
\ Appends a lower limb: big 2^32 + limb.
: LIMB+ ( n ^n -- )
   {: limb:n big:^ :}
   32 big SHL  limb big ADD ;
: LIMB ( ^n n -- n ) 2 + cells + @ ;

: COMPARES ( n -- )
   {: want:n :}
   A B COMPARE want T=  B A COMPARE want negate T= ;

: COMPARE-CASES ( -- )
   s" compare: equal" T-LABEL
   8 $12 A FRESH  7 A LIMB+  8 $12 B FRESH  7 B LIMB+  0 COMPARES
   s" compare: more limbs is larger" T-LABEL
   8 1 A FRESH  0 A LIMB+  8 $FFFFFFFF B FRESH  1 COMPARES
   s" compare: top limb differs" T-LABEL
   8 5 A FRESH  9 A LIMB+  8 4 B FRESH  9 B LIMB+  1 COMPARES
   s" compare: lowest limb differs" T-LABEL
   8 5 A FRESH  9 A LIMB+  3 A LIMB+
   8 5 B FRESH  9 B LIMB+  2 B LIMB+  1 COMPARES
   s" compare: zero and zero" T-LABEL
   8 0 A FRESH  8 0 B FRESH  0 COMPARES
   s" compare: one and zero" T-LABEL
   8 1 A FRESH  8 0 B FRESH  1 COMPARES
   s" compare: a natural times zero and zero" T-LABEL
   8 5 A FRESH  9 A LIMB+  0 A MUL  8 0 B FRESH  0 COMPARES ;

\ A / B into Q, W the work: checks the flag, Q and the remainder in A.
: DIVIDES ( bool n n -- )
   {: rest:bool quot:n rem:n :}
   A B Q W DIVIDE bool>n rest bool>n T=
   Q BIGNUM:CELL quot T=  A BIGNUM:CELL rem T= ;

: SMALL-CASES ( -- )
   s" divide: exact" T-LABEL
   8 Q INIT  8 W INIT
   8 91 A FRESH  8 7 B FRESH  false 13 0 DIVIDES
   s" divide: inexact" T-LABEL
   8 100 A FRESH  8 7 B FRESH  true 14 2 DIVIDES
   s" divide: num below den" T-LABEL
   8 6 A FRESH  8 1 B FRESH  0 B LIMB+  true 0 6 DIVIDES
   s" divide: num zero" T-LABEL
   8 0 A FRESH  8 7 B FRESH  false 0 0 DIVIDES
   s" divide: den one" T-LABEL
   8 $DEADBEEF A FRESH  5 A LIMB+  8 1 B FRESH
   false $DEADBEEF00000005 0 DIVIDES ;

\ (3^90 + 12345) / (7^15 + 1), limbs from python3 -I divmod.
: NUM ( n ^n -- )
   {: limbs:n big:^ :}
   limbs $6431 big FRESH  $2DFEEE1A big LIMB+  $F5788CFE big LIMB+
   $C3176D34 big LIMB+  $C11FB522 big LIMB+ ;
: DEN ( -- ) 8 $451 B FRESH  $60B7A438 B LIMB+ ;

: CHECK-WIDE ( -- )
   Q @ 4 T=  Q 0 LIMB $BE7AE2B9 T=  Q 1 LIMB $36E66BC7 T=
   Q 2 LIMB $3438F019 T=  Q 3 LIMB $17 T=
   A @ 2 T=  A BIGNUM:CELL $415EAC098AA T= ;

\ num, q and work each at exactly the limbs they reach.
: WIDE-CASES ( -- )
   s" divide: multi-limb quotient" T-LABEL
   8 A NUM  DEN  8 Q INIT  8 W INIT
   A B Q W DIVIDE TTRUE  CHECK-WIDE
   s" divide: at the capacity edge" T-LABEL
   5 A NUM  DEN  4 Q INIT  5 W INIT
   A B Q W DIVIDE TTRUE  CHECK-WIDE
   s" divide: work one limb short" T-LABEL
   5 A NUM  DEN  4 Q INIT  4 W INIT
   [: A B Q W DIVIDE drop ;] E-LIMBS TTHROWS
   s" divide: quotient one limb short" T-LABEL
   5 A NUM  DEN  3 Q INIT  5 W INIT
   [: A B Q W DIVIDE drop ;] E-LIMBS TTHROWS ;

public

: RUN ( -- )
   T-RESET COMPARE-CASES SMALL-CASES WIDE-CASES ;

;package

BIGNUM-TEST:RUN
T-REPORT
