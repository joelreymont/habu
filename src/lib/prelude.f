\ prelude.f - checked boolean, flag, unsigned-order and float-stack
\ conveniences core leaves out. Core only; load early.
\ It is the one sanctioned global surface (docs/forth.md package-first rule): its
\ words are called bare across the tree, so it is not packaged; a PRELUDE:
\ qualifier would break those calls.
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state.

: true  ( -- bool ) 0 0= ;
: false ( -- bool ) 0 0= 0= ;
: 0<>   ( n -- bool ) 0 <> ;
\ True is -1 and false 0, as `true` and `0=` produce.
: bool>n ( bool -- n ) if -1 else 0 then ;
\ Unsigned order: flipping both sign bits maps it onto signed order.
: U< ( n n -- bool )
   $8000000000000000 xor swap $8000000000000000 xor swap < ;

: fdrop ( r -- ) drop ;
: fdup  ( r -- r r ) dup ;
: fover ( r r -- r r r ) over ;
