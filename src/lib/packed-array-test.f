require src/lib/packed-array.f
require src/lib/property.f
require src/lib/string.f

package PACKED-ARRAY-TEST
private
TYPED-VARIABLE CONFIG PROP:config
128 constant MAX-ITEMS
MAX-ITEMS 8 * 2 + constant MAX-WIRE
create WIRE MAX-WIRE allot
create MODEL MAX-ITEMS cells allot
CAST: CELLS-AT ( ^u8 -- ^n )
variable CHECKS
: CHECK ( bool -- ) 0= if s" packed lane differs from byte oracle" PROP:FAIL then 1 CHECKS +! ;
: CELL ( n -- ^n ) cells MODEL + CELLS-AT ;
: RANDOM-CELL ( -- n ) PROP:RND 33 lshift PROP:RND 2 lshift or 4 PROP:RND% or ;
: MODEL-MASK ( n -- n ) 0 swap 0 ?do 2 * 1+ loop ;
: DRAW ( n n -- n ) {: width:n pattern:n :}
   pattern 0= if 0 exit then
   pattern 1 = if width MODEL-MASK exit then
   pattern 2 = if RANDOM-CELL width MODEL-MASK and exit then
   pattern 3 = if 0 width 1- max 0 swap PROP:BETWEEN 1 swap lshift width MODEL-MASK and exit then
   2 PROP:RND% 0<> if RANDOM-CELL width MODEL-MASK and else 0 then ;
: EXPECT ( n n str -- ) {: count:n width:n wire:str :}
   count 0 ?do
      i width wire PACKED-ARRAY:AT i CELL @ = CHECK
      \ The independent oracle addresses each individual bit.
      width 0 ?do
         j width * i + {: bit:n :}
         wire STR:DATA bit 8 / + c@ bit 7 and rshift 1 and
         j CELL @ i rshift 1 and = CHECK
      loop
   loop
   wire STR:LEN 8 * count width * ?do
      wire STR:DATA i 8 / + c@ i 7 and rshift 1 and 1 = CHECK
   loop
   WIRE c@ 165 = CHECK WIRE wire STR:LEN 1+ + c@ 90 = CHECK ;
: TRIAL ( n n n -- ) {: count:n width:n pattern:n :}
   count width * 7 + 8 / {: size:n :}
   count width PACKED-ARRAY:BYTES size = CHECK
   165 WIRE c! 90 WIRE size 1+ + c!
   size 0 ?do 255 WIRE i 1+ + c! loop
   WIRE 1+ size >str {: wire:str :}
   count 0 ?do width pattern DRAW {: value:n :}
      value i CELL ! value i width wire PACKED-ARRAY:PUT
   loop
   count width wire EXPECT
   count 0 > if 12 0 do
      count PROP:RND% {: at:n :} width 2 DRAW {: value:n :}
      value at CELL ! value at width wire PACKED-ARRAY:PUT
      count width wire EXPECT
   loop then ;
: CASE-OK? ( -- bool )
   MAX-ITEMS 1+ PROP:RND% 65 PROP:RND% 5 PROP:RND% TRIAL true ;
: INVALID ( -- )
   [: -1 8 PACKED-ARRAY:BYTES drop ;] catch PACKED-ARRAY:E-BOUNDS = CHECK
   [: $7FFFFFFFFFFFFFFF 64 PACKED-ARRAY:BYTES drop ;] catch PACKED-ARRAY:E-BOUNDS = CHECK
   [: $7FFFFFFFFFFFFFFF 1 WIRE 1 >str PACKED-ARRAY:AT drop ;] catch PACKED-ARRAY:E-BOUNDS = CHECK
   [: 1 65 PACKED-ARRAY:BYTES drop ;] catch PACKED-ARRAY:E-BOUNDS = CHECK
   [: 0 1 WIRE 0 >str PACKED-ARRAY:AT drop ;] catch PACKED-ARRAY:E-BOUNDS = CHECK
   [: 2 0 1 WIRE 1 >str PACKED-ARRAY:PUT ;] catch PACKED-ARRAY:E-VALUE = CHECK
   [: -1 8 WIRE 1 >str PACKED-ARRAY:AT drop ;] catch PACKED-ARRAY:E-BOUNDS = CHECK
   0 PACKED-ARRAY:WIDTH 0= CHECK -1 PACKED-ARRAY:WIDTH 64 = CHECK
   64 0 do 1 i lshift PACKED-ARRAY:WIDTH i 1+ = CHECK loop
   0 WIRE c! 0 WIRE 1+ c!
   5 0 3 WIRE 2 >str PACKED-ARRAY:PUT
   7 1 3 WIRE 2 >str PACKED-ARRAY:PUT
   2 2 3 WIRE 2 >str PACKED-ARRAY:PUT
   WIRE c@ 189 = CHECK WIRE 1+ c@ 0= CHECK
   $8000000000000000 0 64 WIRE 8 >str PACKED-ARRAY:PUT
   0 64 WIRE 8 >str PACKED-ARRAY:AT $8000000000000000 = CHECK ;
: RUN ( -- )
   20261226 1 PROP:RUN-RESET INVALID
   65 0 do 1 i 1 TRIAL 9 i 2 TRIAL 128 i 4 TRIAL loop
   100 CONFIG PROP-CONFIG:COUNT ! 20261226 CONFIG PROP-CONFIG:SEED !
   CONFIG ['] CASE-OK? PROP:CHECK 0= if -1 throw then
   s" packed array checks=" type CHECKS @ . cr ;
RUN
;package
