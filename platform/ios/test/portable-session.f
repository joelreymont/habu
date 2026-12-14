\ The same checked Wasm instance must retain its data across calls.
variable VISITS
: TWICE ( n -- n ) 2 * ;
: MAIN ( -- ) 1 VISITS +! VISITS @ TWICE . ;
