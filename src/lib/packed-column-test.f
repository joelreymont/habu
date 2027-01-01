require src/lib/packed-column.f
require src/lib/property.f
require src/lib/string.f

package PACKED-COLUMN-TEST
private
TYPED-VARIABLE CONFIG PROP:config
512 constant MAX-ROWS
create MODEL MAX-ROWS cells allot
create WIRE MAX-ROWS 8 * 11 + allot
CAST: CELLS-AT ( ^u8 -- ^n )
variable CHECKS
: CHECK ( bool -- ) 0= if s" packed column differs from signed-cell oracle" PROP:FAIL then 1 CHECKS +! ;
: ROW ( n -- ^n ) cells MODEL + CELLS-AT ;
: RANDOM-CELL ( -- n ) PROP:RND 33 lshift PROP:RND 2 lshift or 4 PROP:RND% or ;
: FILL ( n n -- ) {: rows:n shape:n :}
   RANDOM-CELL {: base:n :}
   rows 0 ?do
      shape case
         0 of base endof
         1 of RANDOM-CELL endof
         2 of base i + endof
         3 of 100 PROP:RND% base + endof
         4 of i 2 mod 0= if $8000000000000000 else $7FFFFFFFFFFFFFFF then endof
         5 of i 3 mod 1- endof
         6 of i 2 mod 0= if base else 0 then endof
         RANDOM-CELL swap
      endcase i ROW !
   loop ;
: ORACLE-SIZE ( n -- n ) {: rows:n :}
   rows 0= if 9 exit then
   0 ROW @ 0 ROW @ rows 1 ?do {: lo:n hi:n :}
      i ROW @ {: v:n :} lo v min hi v max
   loop swap - {: delta:n :}
   0 64 0 do delta i rshift 1 and 0<> if drop i 1+ then loop
   rows * 7 + 8 / 9 + ;
: TRIAL ( n n -- ) {: rows:n shape:n :}
   rows shape FILL
   rows ORACLE-SIZE {: size:n :}
   0 ROW rows PACKED-COLUMN:SIZE size = CHECK
   165 WIRE c! 90 WIRE size 1+ + c!
   0 ROW rows WIRE 1+ size >str PACKED-COLUMN:PACK size = CHECK
   WIRE c@ 165 = CHECK WIRE size 1+ + c@ 90 = CHECK
   WIRE 1+ size >str {: wire:str :} rows wire PACKED-COLUMN:VERIFY
   rows 0 ?do i rows wire PACKED-COLUMN:AT i ROW @ = CHECK loop ;
: CASE-OK? ( -- bool ) MAX-ROWS 1+ PROP:RND% 7 PROP:RND% TRIAL true ;
: INVALID ( -- )
   [: 0 ROW 2 WIRE 1 >str PACKED-COLUMN:PACK drop ;] catch PACKED-COLUMN:E-COLUMN = CHECK
   [: 0 0 WIRE 9 >str PACKED-COLUMN:AT drop ;] catch PACKED-COLUMN:E-COLUMN = CHECK
   9 0 do 0 WIRE i + c! loop 65 WIRE 8 + c!
   [: 1 WIRE 9 >str PACKED-COLUMN:VERIFY ;] catch PACKED-COLUMN:E-COLUMN = CHECK ;
: RUN ( -- )
   20261226 1 PROP:RUN-RESET INVALID
   7 0 do 0 i TRIAL 1 i TRIAL 2 i TRIAL 127 i TRIAL 512 i TRIAL loop
   100 CONFIG PROP-CONFIG:COUNT ! 20261226 CONFIG PROP-CONFIG:SEED !
   CONFIG ['] CASE-OK? PROP:CHECK 0= if -1 throw then
   s" packed column checks=" type CHECKS @ . cr ;
RUN
;package
