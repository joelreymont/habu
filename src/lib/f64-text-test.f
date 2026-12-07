require src/lib/string.f
require src/lib/f64-text.f
require src/lib/test/assert.f
require src/lib/ieee754.f
require src/lib/adt/result.f
require src/lib/fmt.f
require src/lib/property.f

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

: DRAW-FIELD ( -- n )
   4 PROP:RND% {: kind:n :}
   kind 0= if 0 exit then  kind 1 = if 1 exit then  kind 2 = if 2046 exit then
   2047 PROP:RND% ;

: DRAW-MANTISSA ( -- n )
   4 PROP:RND% {: kind:n :}
   kind 0= if 0 exit then  kind 1 = if 1 exit then
   kind 2 = if $FFFFFFFFFFFFF exit then
   $10000000000000 PROP:RND% ;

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
TYPED-VARIABLE PROPERTY-RUN PROP:config

\ Every spelling of a finite double's shortest digits reads back to it; zero
\ takes any exponent.
: SPELLING-OK? ( -- bool )
   2 PROP:RND% 63 lshift  DRAW-FIELD 52 lshift or  DRAW-MANTISSA or {: bits:n :}
   bits BITS>F64 FORMAT-OK {: len:n :}
   OUTPUT len >str {: text:str :}
   text SPLIT
   SIG-LEN @ 0= if
      2 PROP:RND% 0<> if -1000 1000 PROP:BETWEEN else 0 then
   else SIG-POWER @ then
   bits 0 < RESPELL
   s" spelling " PROP:NOTE  PROP:BUF$ PROP:NOTE  s"  of " PROP:NOTE  text PROP:NOTE
   text PARSED bits =  PROP:BUF$ PARSED bits =  and ;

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
   T-LABEL-CLEAR
   T-REPORT ;

RUN
;using
;using
;using
;package
