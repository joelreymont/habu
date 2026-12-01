\ Run: bin/hb --load src/lib/decimal-test.f

require src/lib/string.f
require src/lib/decimal.f
require src/lib/json.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/test/assert.f
require src/lib/json/read.f
require src/lib/reason.f
require src/lib/allocator.f
require src/lib/error.f

package DECIMAL-TEST
private

TYPED-VARIABLE READER-SPACE JSON:cursor
TYPED-VARIABLE DECODED ^VEC:vector<u8>
TYPED-VARIABLE X ^DECIMAL:number
TYPED-VARIABLE Y ^DECIMAL:number
TYPED-VARIABLE GROWTHLESS ALLOC:allocator
1048577 constant LONG-ZEROS
create LONG-SRC 1048600 allot

: SOME= ( option<i64> i64 -- )
   {: want:i64 :}
   MATCH option
      none OF false TTRUE ENDOF
      some OF want T= ENDOF
   ;MATCH ;

: NONE? ( option<i64> -- )
   MATCH option
      none OF true TTRUE ENDOF
      some OF drop false TTRUE ENDOF
   ;MATCH ;

: EXACT= ( str i64 -- )
   {: s:str want:i64 :}
   s DECIMAL:EXACT want SOME= ;

: EXACT-NONE ( str -- )
   DECIMAL:EXACT NONE? ;

: INTEGER= ( str i64 -- )
   {: s:str want:i64 :}
   s DECIMAL:INTEGER want SOME= ;

: INTEGER-NONE ( str -- )
   DECIMAL:INTEGER NONE? ;

: PRIORITY ( str -- option<i64> )
   {: s:str :}
   s DECIMAL:INTEGER MATCH option
      none OF s DECIMAL:EXACT ENDOF
      some OF OPTION:SOME ENDOF
   ;MATCH ;

: STRING= ( str i64 -- )
   {: s:str want:i64 :}
   READER-SPACE s JSON:READ-INIT
   JSON:READ-NEXT JSON:T-STR T=
   DECODED @ JSON:READ-STR PRIORITY want SOME=
   JSON:READ-NEXT JSON:T-END T=
   JSON:READ-CLOSE ;

: BAD-DECIMAL-LEN ( -- )
   s" 1" STR:DATA -1 >str DECIMAL:EXACT drop ;

: BAD-DECIMAL-PTR ( -- )
   NULL-PTR 1 >str DECIMAL:EXACT drop ;

: LONG-CANCELLATION ( -- )
   48 LONG-SRC c!
   46 LONG-SRC 1+ c!
   LONG-ZEROS 0 ?do 48 LONG-SRC 2 i + + c! loop
   s" 1e1048578" {: suffix:str :}
   suffix STR:DATA LONG-SRC 2 LONG-ZEROS + + suffix STR:LEN BYTE-COPY
   LONG-SRC 2 LONG-ZEROS + suffix STR:LEN + >str 1 EXACT= ;

: CASES ( -- )
   s" 1e2" 100 EXACT=
   s" 100.0" 100 EXACT=
   s" 1.5e1" 15 EXACT=
   s" 1.05e1" EXACT-NONE
   s" +.5e1" 5 EXACT=
   s" 1." 1 EXACT=
   s" -0.000e999999999999999999999" 0 EXACT=
   s" 0e-999999999999999999999" 0 EXACT=
   s" 1e999999999999999999999" EXACT-NONE
   s" 1e-999999999999999999999" EXACT-NONE
   LONG-CANCELLATION
   s" 9007199254740993" 9007199254740993 EXACT=
   s" 9223372036854775807" STR:MAX-I64 EXACT=
   s" -9223372036854775808" STR:MIN-I64 EXACT=
   s" 9223372036854775808" EXACT-NONE
   s" -9223372036854775809" EXACT-NONE
   s" 9.223372036854775807e18" STR:MAX-I64 EXACT=
   s" -9.223372036854775808e18" STR:MIN-I64 EXACT=
   s" 9.223372036854775808e18" EXACT-NONE
   s" 0001_2.0_0e+1" 120 EXACT=
   s" 1e1_0" 10000000000 EXACT=
   s" 1__2" EXACT-NONE
   s" 1_.0" EXACT-NONE
   s" 1._0" EXACT-NONE
   s" 1e_2" EXACT-NONE
   s" 1e2_" EXACT-NONE
   s"  1" EXACT-NONE
   s" 1 " EXACT-NONE
   s" 0x10" EXACT-NONE
   s" NaN" EXACT-NONE
   s" inf" EXACT-NONE
   s" +" EXACT-NONE
   s" ." EXACT-NONE
   s" 1e" EXACT-NONE
   s" 1__2" 12 INTEGER=
   s" +00012" 12 INTEGER=
   s" -9223372036854775808" STR:MIN-I64 INTEGER=
   s" 9223372036854775808" INTEGER-NONE
   s" 1_" INTEGER-NONE
   s" _1" INTEGER-NONE
   s" 1.0" INTEGER-NONE
   s" 1e2" INTEGER-NONE
   s\" \"1__2\"" 12 STRING=
   s\" \"1.5e1\"" 15 STRING=
   [: BAD-DECIMAL-LEN ;] DECIMAL:E-SOURCE TTHROWSQ
   [: BAD-DECIMAL-PTR ;] DECIMAL:E-SOURCE TTHROWSQ ;

\ X's value is the text, as TEXT+ writes it.
: X= ( str -- )
   {: want:str :}
   DECODED @ 0 VEC:RESIZE
   X @ DECODED @ DECIMAL:TEXT+
   DECODED @ VEC:BYTES want T$= ;

: SET= ( str str -- )
   {: s:str want:str :}
   s X @ DECIMAL:SET  want X= ;

: SUM= ( str str str -- )
   {: a:str b:str want:str :}
   a X @ DECIMAL:SET  b Y @ DECIMAL:SET
   X @ Y @ DECIMAL:ADD  want X= ;

: SAME= ( str str bool -- )
   {: a:str b:str want:bool :}
   a X @ DECIMAL:SET  b Y @ DECIMAL:SET
   X @ Y @ DECIMAL:SAME? bool>n  want bool>n T= ;

\ The text is rejected and X keeps its value.
: REJECTED ( str -- )
   {: s:str :}
   s" 7.25" X @ DECIMAL:SET
   [: s X @ DECIMAL:SET ;] DECIMAL:E-TEXT TTHROWSQ
   s" 7.25" X= ;

: REASON= ( -- )
   [: s" 1,5" X @ DECIMAL:SET ;] DECIMAL:E-TEXT TTHROWSQ
   DECIMAL:E-TEXT REASON:TEXT$
   s" 1:2: `1,5`: expected a digit, `.`, an exponent or the end, found `,`; write an optional sign, digits with an optional `.` and an optional exponent, such as `-12.5e-3`"
   T$=
   REASON:RELEASE ;

\ The exponent is past its cap, so the count found is only a bound.
: CAPPED-REASON ( -- )
   [: s" 1e99999999999" X @ DECIMAL:SET ;] DECIMAL:E-TEXT TTHROWSQ
   DECIMAL:E-TEXT REASON:TEXT$
   s" 1:1: `1e99999999999`: expected at most 131072 integer digits, found more than 131072; write at most 131072 integer digits"
   T$=
   REASON:RELEASE ;

\ GROWTHLESS: heap blocks that never grow.
: GRANT ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   HEAP:ALLOCATOR len ALLOC:BYTES drop ;

: DENY ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ block:^ old:n new:n :}
   E-MEM-SIZE throw ;

: RELEASE ( ^u8 ^u8 -- )
   {: st:^ p:^ :}
   HEAP:ALLOCATOR p ALLOC:FREE ;

\ A growth the allocator rejects leaves the first number as it was.
: REJECTED-GROWTH ( -- )
   GROWTHLESS DECIMAL:NEW {: z:^ :}
   s" 1" z DECIMAL:SET  s" 0.5" Y @ DECIMAL:SET
   [: z Y @ DECIMAL:ADD ;] E-MEM-SIZE TTHROWSQ
   DECODED @ 0 VEC:RESIZE
   z DECODED @ DECIMAL:TEXT+
   DECODED @ VEC:BYTES s" 1" T$=
   z DECIMAL:DELETE ;

: SELF-SUM ( -- )
   s" 123456789012345678.9" X @ DECIMAL:SET
   X @ X @ DECIMAL:ADD
   s" 246913578024691357.8" X= ;

: NUMBER-CASES ( -- )
   s" 999999999999999999" s" 1" s" 1000000000000000000" SUM=
   s" 1.5" s" -2.25" s" -0.75" SUM=
   s" 1.25" s" -1.25" s" 0.00" SUM=
   s" 5" s" 0.001" s" 5.001" SUM=
   s" 9999999999999999999999999999999999999999" s" 1"
   s" 10000000000000000000000000000000000000000" SUM=
   s" 1000000000000000000000000000000000000000000000000000000"
   s" -999999999999999999999999999999999999999999999999999999" s" 1" SUM=
   s" 123456789012345678901234567890" s" 0.0000000000000000001"
   s" 123456789012345678901234567890.0000000000000000001" SUM=
   s" 0.001" s" 5" s" 5.001" SUM=
   s" -1.5" s" -2.25" s" -3.75" SUM=
   s" -1000000000000000000000000000000000000001"
   s" 1000000000000000000000000000000000000002" s" 1" SUM=
   s" 1.5e20" s" 150000000000000000000" SET=
   s" 9.259e-05" s" 0.00009259" SET=
   s" 1.5E3" s" 1500" SET=
   SELF-SUM
   s" 1.50" s" 1.5" true SAME=
   s" -0" s" 0.000" true SAME=
   s" 1.5" s" -1.5" false SAME=
   s" 10" s" 1" false SAME=
   s" 999999999999999999" s" 999999999999999999.0" true SAME=
   s" 1000000000000000000000000000000000000001"
   s" 1000000000000000000000000000000000000002" false SAME=
   s" 123456789012345678901234567890.5"
   s" 123456789012345678901234567890.50" true SAME=
   s" 1,5" REJECTED  s" 1e" REJECTED  s" ." REJECTED  s" " REJECTED
   s" 1e-16384" REJECTED  s" 1e131072" REJECTED
   REASON=  CAPPED-REASON
   REJECTED-GROWTH
   s" -12.340" s" -12.340" SET= ;

public
: RUN ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW DECODED !
   HEAP:ALLOCATOR DECIMAL:NEW X !
   HEAP:ALLOCATOR DECIMAL:NEW Y !
   NULL-PTR [: GRANT ;] [: DENY ;] [: RELEASE ;] GROWTHLESS ALLOC:INIT
   CASES
   NUMBER-CASES
   X @ DECIMAL:DELETE
   Y @ DECIMAL:DELETE
   DECODED @ VEC:DELETE ;
;package

T-RESET
DECIMAL-TEST:RUN
T-REPORT
s" decimal-test: ok" type cr
