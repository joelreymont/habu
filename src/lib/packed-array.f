\ Fixed-width bit lanes, addressed directly. Bytes are least-significant
\ bits first; cell values are bit patterns, including the full signed range.
\ No hidden allocation, padding or machine-endian dependency. The caller
\ supplies the lane count; width zero has no physical bytes to bound it.
require src/lib/string.f
require src/lib/le.f

package PACKED-ARRAY
public
-113940 s" packed array bounds or width is invalid" ERROR:CODE E-BOUNDS
-113941 s" value does not fit the packed width" ERROR:CODE E-VALUE
: MASK ( n -- n ) {: width:n :}
   width 0< width 64 > or if E-BOUNDS throw then
   width 64 = if -1 exit then 1 width lshift 1- ;
: WIDTH ( n -- n )
   0 swap begin dup 0<> while 1 rshift swap 1+ swap repeat drop ;
: BYTES ( n n -- n ) {: count:n width:n :}
   count 0< width 0< or width 64 > or if E-BOUNDS throw then
   count $7FFFFFFFFFFFFFFF 7 - 64 / > if E-BOUNDS throw then
   count width * 7 + 8 / ;
private
: BIT ( n n str -- n ) {: index:n width:n data:str :}
   index 0< index $7FFFFFFFFFFFFFFF 7 - 64 / >= or if E-BOUNDS throw then
   index 1+ width BYTES data STR:LEN > if E-BOUNDS throw then
   index width * ;
: TAIL ( ^u8 n n -- n ) {: start:^u8 off:n width:n :}
   0 start off 0 begin {: value:n p:^u8 shift:n done:n :}
      done width >= if value exit then
      8 shift - width done - min {: take:n :}
      p c@ shift rshift take MASK and done lshift value or
      p 1+ 0 done take +
   again ;
public
: AT ( n n str -- n ) {: index:n width:n data:str :}
   index width data BIT {: bit:n :}
   width 0= if 0 exit then
   bit 8 / {: at:n :} bit 7 and {: shift:n :}
   data STR:DATA at + {: p:^u8 :}
   data STR:LEN at - 8 >= if
      p LE:U64@ shift rshift {: value:n :}
      width shift + 64 > if
         p 8 + c@ 64 shift - lshift value or
      else value then width MASK and exit
   then p shift width TAIL ;
\ Write an arbitrary lane, preserving every adjacent lane and unused bit.
: PUT ( n n n str -- ) {: value:n index:n width:n data:str :}
   value width MASK and value <> if E-VALUE throw then
   index width data BIT {: bit:n :}
   data STR:DATA bit 8 / + bit 7 and 0
   begin {: p:^u8 shift:n done:n :}
      done width >= if exit then
      8 shift - width done - min {: take:n :}
      take MASK {: mask:n :}
      p c@ mask shift lshift invert and
      value done rshift mask and shift lshift or >U8 p c!
      p 1+ 0 done take +
   again ;
;package
