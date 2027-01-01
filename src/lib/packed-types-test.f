require src/lib/packed-types.f
require src/lib/property.f
require src/lib/string.f

package PACKED-TYPES-TEST
private
TYPED-VARIABLE CONFIG PROP:config
create INPUT PACKED-TYPES:MAX-COUNT allot
create WIRE PACKED-TYPES:MAX-COUNT 3 + allot
create SCRATCH PACKED-TYPES:SCRATCH-BYTES allot
variable CHECKS
: CHECK ( bool -- ) 0= if s" type directory disagrees with uncompressed oracle" PROP:FAIL then 1 CHECKS +! ;
: FILL ( n n -- ) {: count:n shape:n :}
   255 PROP:RND% 1+ {: constant:n :}
   count 0 ?do
      shape case
         0 of constant endof
         1 of 256 PROP:RND% endof
         2 of 4 PROP:RND% 17 * endof
         3 of i 197 / 255 and endof
         4 of i 5 mod endof
         5 of i 257 mod 0= if 255 else 0 then endof
         6 of i 2 mod 0<> if 204 else 181 then endof
         7 of i 255 and endof
         256 PROP:RND% swap
      endcase >U8 INPUT i + c!
   loop ;
: ORACLE ( u8 n n -- n ) {: wanted:u8 first:n last:n :}
   0 last first ?do INPUT i + c@ wanted = if 1+ then loop ;
: TRIAL ( n n -- ) {: count:n shape:n :}
   count shape FILL
   165 WIRE c! 90 WIRE count 2 + + c!
   INPUT count >str WIRE 1+ count 1+ >str SCRATCH PACKED-TYPES:PACK {: size:n :}
   size count 1+ <= CHECK WIRE c@ 165 = CHECK WIRE count 2 + + c@ 90 = CHECK
   WIRE 1+ size >str {: wire:str :} count wire PACKED-TYPES:VERIFY
   count 0 ?do i count wire PACKED-TYPES:AT INPUT i + c@ = CHECK loop
   50 0 do
      count 1+ PROP:RND% {: first:n :} first count PROP:BETWEEN {: last:n :}
      256 PROP:RND% >U8 {: wanted:u8 :}
      wanted first last count wire PACKED-TYPES:RANK wanted first last ORACLE = CHECK
   loop ;
: CASE-OK? ( -- bool )
   PACKED-TYPES:MAX-COUNT 1+ PROP:RND% 8 PROP:RND% TRIAL true ;
: EXPECT-MODE ( n n n -- ) {: count:n mode:n size:n :}
   INPUT count >str WIRE count 1+ >str SCRATCH PACKED-TYPES:PACK size = CHECK
   WIRE c@ mode = CHECK count WIRE size >str PACKED-TYPES:VERIFY ;
: MODES ( -- )
   4096 0 FILL 4096 0 2 EXPECT-MODE
   512 7 FILL 512 1 513 EXPECT-MODE
   4096 6 FILL 4096 2 516 EXPECT-MODE
   4096 0 do i 1024 / >U8 INPUT i + c! loop 4096 3 13 EXPECT-MODE
   25 0 do i 12 >= if 2 else 1 then >U8 INPUT i + c! loop
   24 2 7 EXPECT-MODE 25 3 7 EXPECT-MODE ;
: INVALID ( -- )
   [: 1 WIRE 0 >str PACKED-TYPES:VERIFY ;] catch PACKED-TYPES:E-TYPES = CHECK
   [: 0 0 WIRE 1 >str PACKED-TYPES:AT drop ;] catch PACKED-TYPES:E-TYPES = CHECK
   9 WIRE c! [: 1 WIRE 1 >str PACKED-TYPES:VERIFY ;] catch PACKED-TYPES:E-TYPES = CHECK
   3 WIRE c! 1 WIRE 1+ c! 0 WIRE 2 + c! 4 WIRE 3 + c!
   [: 2 WIRE 4 >str PACKED-TYPES:VERIFY ;] catch PACKED-TYPES:E-TYPES = CHECK
   2 WIRE c! 2 WIRE 1+ c! 7 WIRE 2 + c! 8 WIRE 3 + c! 9 WIRE 4 + c! 3 WIRE 5 + c!
   [: 1 WIRE 6 >str PACKED-TYPES:VERIFY ;] catch PACKED-TYPES:E-TYPES = CHECK
   [: INPUT 2 >str WIRE 2 >str SCRATCH PACKED-TYPES:PACK drop ;] catch PACKED-TYPES:E-TYPES = CHECK
   [: INPUT 4097 >str WIRE 4098 >str SCRATCH PACKED-TYPES:PACK drop ;] catch PACKED-TYPES:E-TYPES = CHECK
   1 WIRE c! 7 WIRE 1+ c!
   [: 7 1 0 1 WIRE 2 >str PACKED-TYPES:RANK drop ;] catch PACKED-TYPES:E-TYPES = CHECK
   2 WIRE c! 1 WIRE 1+ c! 7 WIRE 2 + c! 7 WIRE 3 + c! 0 WIRE 4 + c!
   [: 1 WIRE 5 >str PACKED-TYPES:VERIFY ;] catch PACKED-TYPES:E-TYPES = CHECK
   3 WIRE c! 2 WIRE 1+ c! 0 WIRE 2 + c! 1 WIRE 3 + c! 1 WIRE 4 + c! 0 WIRE 5 + c! 2 WIRE 6 + c!
   [: 1 WIRE 7 >str PACKED-TYPES:VERIFY ;] catch PACKED-TYPES:E-TYPES = CHECK ;
: RUN ( -- )
   20261226 1 PROP:RUN-RESET INVALID MODES
   8 0 do 0 i TRIAL 1 i TRIAL 2 i TRIAL 128 i TRIAL 4095 i TRIAL 4096 i TRIAL loop
   100 CONFIG PROP-CONFIG:COUNT ! 20261226 CONFIG PROP-CONFIG:SEED !
   CONFIG ['] CASE-OK? PROP:CHECK 0= if -1 throw then
   s" packed type checks=" type CHECKS @ . cr ;
RUN
;package
