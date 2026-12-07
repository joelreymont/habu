\ test-bearer.f - BEARER's bounds moved out of the way of tests that do not test
\ them, never for production: a token or key set a starved host answers late
\ still comes. A test calls NO-BOUNDS before its first request.
\ STORAGE CLASS. PROCESS-WIDE: BEARER's own cells, which NO-BOUNDS writes.

require src/lib/net/bearer.f

\ Defined into TEST-BEARER so BEARER's public surface gains nothing.
package BEARER
: TEST-BEARER:NO-BOUNDS ( -- )
   $7FFFFFFF KEYS-TIMEOUT-MS !       \ 24 days, the most CURL:TIMEOUT! takes
   $7FFFFFFF TOKEN-TIMEOUT-MS ! ;
;package
