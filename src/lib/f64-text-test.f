\ f64-text-test.f - PARSE, FORMAT, PARSE-F32 and FORMAT-F32 against exact
\ answers.
\ PARSE-F32's tests catch: a decimal rounded to binary64 and then again to
\ binary32, which misreads one just past a binary32 halfway point at 26 digits,
\ past 800 digits or beside 2^-150, and one just below halfway to 2^128; a
\ halfway decimal not rounded to even; overflow before, or not at, halfway to
\ 2^128; 2^-150 and its neighbours misrounded to the least subnormal or zero;
\ zero's sign lost; nine digits of a binary32 not reading back to it; and a
\ disagreement with PARSE narrowed where rounding twice cannot differ.
\ FORMAT-F32's tests catch binary64's digits for a binary32; a binary64 cut
\ short instead of rounded to the nearest binary32; the gap below a power of
\ two taken as wide as above; an equally close pair of shortest decimals not
\ resolved to the even digit; a misplaced point or wrong zeros at either end
\ of binary32's range; a NaN or an overflow formatted; and an answer
\ PARSE-F32 does not read back.
require src/lib/string.f
require src/lib/f64-text.f
require src/lib/test/assert.f
require src/lib/ieee754.f
require src/lib/adt/result.f
require src/lib/fmt.f
require src/lib/property.f
require src/lib/float32.f

package F64-TEXT-TEST
using F64-TEXT
using IEEE754
using result

create OUTPUT MAX-BYTES allot

: FORMAT-OK ( r -- n )
   OUTPUT MAX-BYTES FORMAT MATCH result
      ok OF ENDOF err OF drop s" format answered err" T-FAIL-AS 0 ENDOF
   ;MATCH ;

: PARSE-OK ( str -- r )
   PARSE MATCH result
      ok OF ENDOF err OF drop s" parse answered err" T-FAIL-AS 0 BITS>F64 ENDOF
   ;MATCH ;
: PARSE-BITS ( str -- n ) PARSE-OK F64>BITS ;

: EXPECT ( n str -- ) {: bits:n expected:str :}
   bits BITS>F64 FORMAT-OK {: actual:n :}
   OUTPUT actual >str expected STR:= TTRUE
   OUTPUT actual >str PARSE-OK F64>BITS bits T= ;

\ In LONG: head, then count zeros, then tail.
create LONG 8192 allot
: PADDED ( str n str -- str )
   {: head:str count:n tail:str :}
   head STR:DATA LONG head STR:LEN BYTE-COPY
   count 0 ?do $30 LONG head STR:LEN i + + c! loop
   tail STR:DATA LONG head STR:LEN count + + tail STR:LEN BYTE-COPY
   LONG head STR:LEN count + tail STR:LEN + >str ;

\ In LONG: count nines, then tail.
: NINES ( n str -- str ) {: count:n tail:str :}
   count 0 ?do $39 LONG i + c! loop
   tail STR:DATA LONG count + tail STR:LEN BYTE-COPY LONG count tail STR:LEN + >str ;

: ERROR-CODE ( result<r,fault> -- n )
   MATCH result
      ok OF drop 0 ENDOF
      err OF MATCH fault
         malformed OF 1 ENDOF trailing OF 2 ENDOF nonfinite OF 3 ENDOF
         capacity OF 4 ENDOF runtime OF 5 ENDOF
      ;MATCH ENDOF
   ;MATCH ;

: FORMAT-ERROR ( result<n,fault> -- n )
   MATCH result
      ok OF drop 0 ENDOF
      err OF MATCH fault
         malformed OF 1 ENDOF trailing OF 2 ENDOF nonfinite OF 3 ENDOF
         capacity OF 4 ENDOF runtime OF 5 ENDOF
      ;MATCH ENDOF
   ;MATCH ;

\ The bits PARSE answers, or -1, a NaN it never answers, on err.
: PARSED ( str -- n )
   PARSE MATCH result ok OF F64>BITS ENDOF err OF drop -1 ENDOF ;MATCH ;

\ SIG x 10^SIG-POWER is the value FORMAT wrote, SIG without leading or
\ trailing zeros; SIG-LEN is 0 for zero.
create SIG MAX-BYTES allot
variable SIG-LEN
variable SIG-POWER

: SIG+ ( u8 -- ) {: c:u8 :}
   SIG-LEN @ 0= c $30 = and if exit then
   c SIG SIG-LEN @ + c!  SIG-LEN @ 1+ SIG-LEN ! ;

: SPLIT ( str -- ) {: text:str :}
   0 SIG-LEN !  0 SIG-POWER !
   text STR:LEN 0 ?do
      text STR:DATA i + c@ dup $2E = if
         drop text STR:LEN i - 1- negate SIG-POWER !
      else dup $2D = if drop else SIG+ then then
   loop
   begin SIG-LEN @ 0 > if SIG SIG-LEN @ 1- + c@ $30 = else false then while
      SIG-LEN @ 1- SIG-LEN !  SIG-POWER @ 1+ SIG-POWER !
   repeat ;

: DRAW-FIELD ( n -- n ) {: top:n :}
   4 PROP:RND% {: kind:n :}
   kind 0= if 0 exit then  kind 1 = if 1 exit then
   kind 2 = if top 1- exit then
   top PROP:RND% ;

: DRAW-MANTISSA ( n -- n ) {: bits:n :}
   4 PROP:RND% {: kind:n :}
   kind 0= if 0 exit then  kind 1 = if 1 exit then
   kind 2 = if 1 bits lshift 1- exit then
   1 bits lshift PROP:RND% ;

\ None, a few, or up to 999, past the significant digits PARSE keeps.
: DRAW-ZEROS ( -- n )
   3 PROP:RND% dup 0= if exit then
   1 = if 4 PROP:RND% else 1000 PROP:RND% then ;

\ Digit at of the zeros before SIG, SIG and the zeros after it.
: DIGIT-AT ( n n -- n ) {: at:n lead:n :}
   at lead - {: k:n :}
   k 0 >= k SIG-LEN @ < and if SIG k + c@ else $30 then ;

: EXPONENT+ ( n -- ) {: e:n :}
   e 0= 2 PROP:RND% 0= and if exit then
   2 PROP:RND% 0= if $65 else $45 then PROP:BUF-C+
   e 0 < if $2D PROP:BUF-C+ else 2 PROP:RND% 0<> if $2B PROP:BUF-C+ then then
   3 PROP:RND% 0 ?do $30 PROP:BUF-C+ loop
   e abs FMT:INT$ PROP:BUF+ ;

\ In PROP's buffer, SIG x 10^power spelled with a drawn sign, zeros on either
\ side, the point anywhere and an exponent that moves it back.
: RESPELL ( n bool -- ) {: power:n neg:bool :}
   PROP:BUF-RESET
   neg if $2D PROP:BUF-C+ else 2 PROP:RND% 0<> if $2B PROP:BUF-C+ then then
   DRAW-ZEROS SIG-LEN @ 0= if 1 max then DRAW-ZEROS {: lead:n trail:n :}
   lead SIG-LEN @ + trail + {: len:n :}
   len 1+ PROP:RND% {: frac:n :}
   len 0 ?do
      len i - frac = if $2E PROP:BUF-C+ then
      i lead DIGIT-AT PROP:BUF-C+
   loop
   frac 0= if 2 PROP:RND% 0<> if $2E PROP:BUF-C+ then then
   power trail - frac + EXPONENT+ ;

500 constant PROPERTY-CASES
2000 constant F32-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config

: NOTE-SPELLING ( str -- )
   s" spelling " PROP:NOTE  PROP:BUF$ PROP:NOTE  s"  of " PROP:NOTE  PROP:NOTE ;

\ SIG's power, or for zero any exponent.
: DRAWN-POWER ( -- n )
   SIG-LEN @ 0= if
      2 PROP:RND% 0<> if -1000 1000 PROP:BETWEEN else 0 then
   else SIG-POWER @ then ;

\ Every spelling of a finite double's shortest digits reads back to it.
: SPELLING-OK? ( -- bool )
   2 PROP:RND% 63 lshift  2047 DRAW-FIELD 52 lshift or
   52 DRAW-MANTISSA or {: bits:n :}
   bits BITS>F64 FORMAT-OK {: len:n :}
   OUTPUT len >str {: text:str :}
   text SPLIT DRAWN-POWER bits 0 < RESPELL
   text NOTE-SPELLING
   text PARSED bits =  PROP:BUF$ PARSED bits =  and ;

\ The binary32 PARSE-F32 answers, or -1, which no binary32 is, on err.
: F32-BITS ( str -- n )
   PARSE-F32 MATCH result
      ok OF F32:NARROW ENDOF err OF drop -1 ENDOF
   ;MATCH ;

\ SIG cut to its first nine digits, which pin a binary32.
: NINE-DIGITS ( -- )
   SIG-LEN @ 9 <= if exit then
   SIG-POWER @ SIG-LEN @ 9 - + SIG-POWER !  9 SIG-LEN ! ;

\ Every spelling of nine digits of a finite binary32 reads back to it: they
\ lie within a part in 10^8 of it, less than half its last place.
: F32-SPELLING-OK? ( -- bool )
   2 PROP:RND% 31 lshift  255 DRAW-FIELD 23 lshift or
   23 DRAW-MANTISSA or {: bits:n :}
   bits F32:WIDEN FORMAT-OK {: len:n :}
   OUTPUT len >str {: text:str :}
   text SPLIT NINE-DIGITS DRAWN-POWER bits $80000000 and 0<> RESPELL
   text NOTE-SPELLING
   PROP:BUF$ F32-BITS bits = ;

\ Whether binary64 pattern d lies halfway between two binary32 values: its
\ significand's `cut` bits below binary32's last place are one half.
: F32-HALFWAY? ( n -- bool ) {: d:n :}
   d 52 rshift $7FF and {: e:n :}
   e 0= if false exit then
   d $FFFFFFFFFFFFF and 1 52 lshift or {: sig:n :}
   897 e - 0 max 29 + {: cut:n :}
   cut 53 > if false exit then
   sig 1 cut lshift 1- and  1 cut 1- lshift = ;

\ In PROP's buffer, a signed decimal of up to 30 digits from 10^-80 to 10^70.
: DRAW-DECIMAL ( -- )
   PROP:BUF-RESET
   2 PROP:RND% 0<> if $2D PROP:BUF-C+ then
   30 PROP:RND% 1+ 0 ?do 10 PROP:RND% $30 + PROP:BUF-C+ loop
   $65 PROP:BUF-C+  -80 40 PROP:BETWEEN FMT:INT$ PROP:BUF+ ;

\ Rounding to binary64 first changes no binary32 unless it lands halfway.
: NARROWS-ALIKE? ( -- bool )
   DRAW-DECIMAL PROP:BUF$ {: text:str :}
   s" decimal " PROP:NOTE  text PROP:NOTE
   text PARSED {: d:n :}
   d F32-HALFWAY? if true exit then
   d BITS>F64 F32:NARROW  text F32-BITS = ;

\ 2^-150, halfway below the least subnormal, in all its digits.
: TWO-150 ( -- str )
   s" 70064923216240853546186479164495806564013097093825" 0
   s" 7885878534141944895541342930300743319094181060791015625e-150" PADDED ;

: F32-CASES-RUN ( -- )
   s" 1.00000005960464477539062499" F32-BITS $3F800000 T=
   s" 1.000000059604644775390625" F32-BITS $3F800000 T=
   s" 1.0000000596046447753906251" F32-BITS $3F800001 T=
   s" 1.000000059604644775390625" 800 s" 1" PADDED F32-BITS $3F800001 T=
   s" 3.4028234663852886e38" F32-BITS $7F7FFFFF T=
   s" 340282356779733661637539395458142568447" F32-BITS $7F7FFFFF T=
   s" 340282356779733661637539395458142568448" F32-BITS $7F800000 T=
   s" -1e9999" F32-BITS $FF800000 T=
   s" 1.4e-45" F32-BITS 1 T=  s" 7e-46" F32-BITS 0 T=
   s" 7.1e-46" F32-BITS 1 T=  TWO-150 F32-BITS 0 T=
   s" 70064923216240853546186479164495806564013097093825" 0
   s" 78858785341419448955413429303007433190941810607910156251e-151" PADDED
   F32-BITS 1 T=
   s" 0" F32-BITS 0 T=  s" -0" F32-BITS $80000000 T=
   s" -inf" PARSE-F32 ERROR-CODE 3 T=  s" 1x" PARSE-F32 ERROR-CODE 2 T= ;

\ FORMAT-F32 of value is expected, which reads back to binary32 pattern bits.
: EXPECT-NARROWED ( r n str -- ) {: value:r bits:n expected:str :}
   value OUTPUT MAX-BYTES FORMAT-F32 MATCH result
      ok OF ENDOF err OF drop s" format-f32 answered err" T-FAIL-AS 0 ENDOF
   ;MATCH {: actual:n :}
   OUTPUT actual >str expected STR:= TTRUE
   OUTPUT actual >str F32-BITS bits T= ;

\ FORMAT-F32 of binary32 pattern bits is expected, which reads back to bits.
: EXPECT-F32 ( n str -- ) {: bits:n expected:str :}
   bits F32:WIDEN bits expected EXPECT-NARROWED ;

: F32-FORMAT-RUN ( -- )
   0 s" 0" EXPECT-F32 $80000000 s" -0" EXPECT-F32
   $3DCCCCCD s" 0.1" EXPECT-F32
   \ Cut short, not rounded, binary64's -1/3 is $BEAAAAAA: -0.3333333.
   $BFD5555555555555 BITS>F64 $BEAAAAAB s" -0.33333334" EXPECT-NARROWED
   \ With the gap below 2^25 as wide as above, 33554430: 2^25's predecessor.
   $4C000000 s" 33554432" EXPECT-F32
   \ 1048576.25 is as close to 1048576.2 as to 1048576.3; both read back to it.
   $49800002 s" 1048576.2" EXPECT-F32
   $7F7FFFFF s" 34028235" 31 s" " PADDED EXPECT-F32
   $00800000 s" 0." 37 s" 11754944" PADDED EXPECT-F32
   $007FFFFF s" 0." 37 s" 11754942" PADDED EXPECT-F32
   1 s" 0." 44 s" 1" PADDED EXPECT-F32
   $7FC00000 F32:WIDEN OUTPUT MAX-BYTES FORMAT-F32 FORMAT-ERROR 3 T=
   $48078287F49C4A1D BITS>F64 OUTPUT MAX-BYTES FORMAT-F32 FORMAT-ERROR 3 T=
   $5A OUTPUT c! 0.5 OUTPUT 2 FORMAT-F32 FORMAT-ERROR 4 T= OUTPUT c@ $5A T= ;

\ Hundreds of digits, and significands past 18 digits.
: LONG-CASES ( -- )
   s" 1" 400 s" e9223372036854775807" PADDED PARSE ERROR-CODE 3 T=
   s" 123456789012345678901234567890e-29" PARSE-BITS $3FF3C0CA428C59FB T= ;

: RUN ( -- )
   T-RESET
   0 s" 0" EXPECT $8000000000000000 s" -0" EXPECT
   $3FF0000000000000 s" 1" EXPECT $BFF8000000000000 s" -1.5" EXPECT
   $4090000000000000 s" 1024" EXPECT $3FB999999999999A s" 0.1" EXPECT
   $3EE4F8B588E368F1 s" 0.00001" EXPECT
   $39E0000000000000 s" 0.000000000000000000000000000006310887241768095" EXPECT
   $430C6BF526340002 s" 1000000000000000.2" EXPECT
   $C30C6BF526340002 s" -1000000000000000.2" EXPECT
   1 s" 0." 323 s" 5" PADDED EXPECT
   $10000000000000 s" 0." 307 s" 22250738585072014" PADDED EXPECT
   $7FEFFFFFFFFFFFFF s" 17976931348623157" 292 s" " PADDED EXPECT
   $4340000000000000 s" 9007199254740992" EXPECT
   $433FFFFFFFFFFFFF s" 9007199254740991" EXPECT
   $4340000000000001 s" 9007199254740994" EXPECT
   $4024000000000000 s" 10" EXPECT $3FE0000000000000 s" 0.5" EXPECT
   $4049000000000000 s" 50" EXPECT $401A000000000000 s" 6.5" EXPECT
   $401A9374BC6A7EFA s" 6.644" EXPECT
   $4310000000000001 s" 1125899906842624.2" EXPECT
   $4310000000000003 s" 1125899906842624.8" EXPECT
   s" -1e-9999" PARSE-OK F64>BITS $8000000000000000 T=
   s" 1.00000000000000011102230246251565404236316680908203125"
   PARSE-BITS $3FF0000000000000 T=
   s" 1.00000000000000011102230246251565404236316680908203126"
   PARSE-BITS $3FF0000000000001 T=
   s" 2.4703282292062327e-324" PARSE-OK F64>BITS 0 T=
   s" 2.4703282292062328e-324" PARSE-OK F64>BITS 1 T=
   s" 1e9999" PARSE ERROR-CODE 3 T=
   s" NaN" PARSE ERROR-CODE 3 T= s" -infinity" PARSE ERROR-CODE 3 T=
   s" " PARSE ERROR-CODE 1 T= s" ." PARSE ERROR-CODE 1 T=
   s" 1e+" PARSE ERROR-CODE 1 T= s"  1" PARSE ERROR-CODE 1 T=
   s" 1x" PARSE ERROR-CODE 2 T= s" 1 " PARSE ERROR-CODE 2 T=
   s" 1.7976931348623158e308" PARSE-BITS $7FEFFFFFFFFFFFFF T=
   s" 1.7976931348623159e308" PARSE ERROR-CODE 3 T=
   s" 1e309" PARSE ERROR-CODE 3 T=
   s" 2.2250738585072011e-308" PARSE-BITS $000FFFFFFFFFFFFF T=
   s" 2.2250738585072012e-308" PARSE-BITS $0010000000000000 T=
   s" 9007199254740993" PARSE-BITS $4340000000000000 T=
   s" 9007199254740993.0000000000000000000000001" PARSE-BITS
   $4340000000000001 T=
   s" 1.00000000000000011102230246251565404236316680908203125" 800 s" 1"
   PADDED PARSE-BITS $3FF0000000000001 T=
   s" 1e999999999999999999999" PARSE ERROR-CODE 3 T=
   s" 1e-999999999999999999999" PARSE-BITS 0 T=
   800 s" e-1123" NINES PARSE-BITS 2 T= 800 s" e-1122" NINES PARSE-BITS $14 T=
   800 s" e-1100" NINES PARSE-BITS $01A56E1FC2F8F359 T=
   800 s" e-1130" NINES PARSE-BITS 0 T=
   800 s" e-492" NINES PARSE-BITS $7FE1CCF385EBC8A0 T=
   800 s" e-490" NINES PARSE ERROR-CODE 3 T=
   308 s" " NINES PARSE-BITS $7FE1CCF385EBC8A0 T=
   309 s" " NINES PARSE ERROR-CODE 3 T=
   s" 1e-323" PARSE-BITS 2 T= s" 3e-324" PARSE-BITS 1 T=
   LONG-CASES
   $5A OUTPUT c! 1.5 OUTPUT 2 FORMAT FORMAT-ERROR 4 T= OUTPUT c@ $5A T=
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" f64 spellings" T-LABEL  PROPERTY-RUN [: SPELLING-OK? ;] PROP:CHECK TTRUE
   s" f32 cases" T-LABEL  F32-CASES-RUN
   s" f32 format" T-LABEL  F32-FORMAT-RUN
   F32-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   s" f32 spellings" T-LABEL
   PROPERTY-RUN [: F32-SPELLING-OK? ;] PROP:CHECK TTRUE
   s" f32 narrowing" T-LABEL
   PROPERTY-RUN [: NARROWS-ALIKE? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR
   T-REPORT ;

RUN
;using
;using
;using
;package
