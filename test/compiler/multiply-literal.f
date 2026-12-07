\ multiply-literal.f - `*` by a literal, a shift when the literal is a power of
\ two, answers what `*` answers with both operands in registers.
require src/lib/test/assert.f

package MULTIPLY-LITERAL-TEST

1 63 lshift constant LEAST

\ The quotations multiply by the literal v as the top and as the second operand.
: ONE ( n n [ n -- n ] [ n -- n ] -- )
   {: x:n v:n top second :}
   x top execute x v * T=
   x second execute x v * T= ;

: PRODUCTS ( n [ n -- n ] [ n -- n ] -- )
   {: v:n top second :}
   0 v top second ONE
   1 v top second ONE
   -1 v top second ONE
   $123456789ABCDEF v top second ONE
   LEAST v top second ONE
   LEAST 1- v top second ONE ;

: VALUES ( -- )
   0 [: 0 * ;] [: 0 swap * ;] PRODUCTS
   1 [: 1 * ;] [: 1 swap * ;] PRODUCTS
   2 [: 2 * ;] [: 2 swap * ;] PRODUCTS
   3 [: 3 * ;] [: 3 swap * ;] PRODUCTS
   16 [: 16 * ;] [: 16 swap * ;] PRODUCTS
   -8 [: -8 * ;] [: -8 swap * ;] PRODUCTS
   $100000000 [: $100000000 * ;] [: $100000000 swap * ;] PRODUCTS
   $4000000000000000 [: $4000000000000000 * ;]
   [: $4000000000000000 swap * ;] PRODUCTS
   LEAST [: $8000000000000000 * ;] [: $8000000000000000 swap * ;] PRODUCTS ;

\ The multiplicand's register is also another entry's: that one keeps its value.
: KEPT ( n -- n n ) dup 8 * ;

T-RESET
VALUES
5 KEPT 40 T= 5 T=
T-REPORT
;package
