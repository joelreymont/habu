\ Run: bin/hb --load src/lib/number-test.f

require src/lib/string.f
require src/lib/number.f
require src/lib/json.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/test/assert.f
require src/lib/json/read.f
require src/lib/reason.f
require src/lib/allocator.f
require src/lib/error.f
require src/lib/fmt.f
require src/lib/property.f
require src/lib/test/counting-allocator.f

package NUMBER-TEST
private

TYPED-VARIABLE READER-SPACE JSON:cursor
TYPED-VARIABLE DECODED ^VEC:vector<u8>
TYPED-VARIABLE X ^NUMBER:number
TYPED-VARIABLE Y ^NUMBER:number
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
   s NUMBER:EXACT want SOME= ;

: EXACT-NONE ( str -- )
   NUMBER:EXACT NONE? ;

: INTEGER= ( str i64 -- )
   {: s:str want:i64 :}
   s NUMBER:INTEGER want SOME= ;

: INTEGER-NONE ( str -- )
   NUMBER:INTEGER NONE? ;

: PRIORITY ( str -- option<i64> )
   {: s:str :}
   s NUMBER:INTEGER MATCH option
      none OF s NUMBER:EXACT ENDOF
      some OF OPTION:SOME ENDOF
   ;MATCH ;

: STRING= ( str i64 -- )
   {: s:str want:i64 :}
   READER-SPACE s JSON:READ-INIT
   JSON:READ-NEXT JSON:T-STR T=
   DECODED @ JSON:READ-STR PRIORITY want SOME=
   JSON:READ-NEXT JSON:T-END T=
   JSON:READ-CLOSE ;

: LONG-CANCELLATION ( -- )
   48 LONG-SRC c!
   46 LONG-SRC 1+ c!
   LONG-ZEROS 0 ?do 48 LONG-SRC 2 i + + c! loop
   s" 1e1048578" {: suffix:str :}
   suffix STR:DATA LONG-SRC 2 LONG-ZEROS + + suffix STR:LEN BYTE-COPY
   LONG-SRC 2 LONG-ZEROS + suffix STR:LEN + >str 1 EXACT= ;

: CASES ( -- )
   s" -0.000e999999999999999999999" 0 EXACT=
   s" 0e-999999999999999999999" 0 EXACT=
   s" 1e999999999999999999999" EXACT-NONE
   s" 1e-999999999999999999999" EXACT-NONE
   LONG-CANCELLATION
   s" 9223372036854775807" STR:MAX-I64 EXACT=
   s" -9223372036854775808" STR:MIN-I64 EXACT=
   s" 9223372036854775808" EXACT-NONE
   s" -9223372036854775809" EXACT-NONE
   s" 9.223372036854775807e18" STR:MAX-I64 EXACT=
   s" -9.223372036854775808e18" STR:MIN-I64 EXACT=
   s" 9.223372036854775808e18" EXACT-NONE
   s"  1" EXACT-NONE
   s" 1 " EXACT-NONE
   s" 0x10" EXACT-NONE
   s" NaN" EXACT-NONE
   s" inf" EXACT-NONE
   s" -9223372036854775808" STR:MIN-I64 INTEGER=
   s" 9223372036854775808" INTEGER-NONE
   s\" \"1__2\"" 12 STRING=
   s\" \"1.5e1\"" 15 STRING= ;

\ X's value is the text, as TEXT+ writes it.
: X= ( str -- )
   {: want:str :}
   DECODED @ 0 VEC:RESIZE
   X @ DECODED @ NUMBER:TEXT+
   DECODED @ VEC:BYTES want T$= ;

\ X takes Y's sign, scale and digits, its longer limbs cut.
: COPIED ( -- )
   s" 1234567890123456789012345678901234567890" X @ NUMBER:SET
   s" -12.340" Y @ NUMBER:SET  Y @ X @ NUMBER:COPY  s" -12.340" X= ;

: SET= ( str str -- )
   {: s:str want:str :}
   s X @ NUMBER:SET  want X= ;

: MADE ( -- )
   s" -12.340" HEAP:ALLOCATOR NUMBER:FROM {: z:^ :}
   DECODED @ 0 VEC:RESIZE
   z DECODED @ NUMBER:TEXT+
   DECODED @ VEC:BYTES s" -12.340" T$=
   z NUMBER:DELETE ;

: MADE-REJECTED ( -- )
   0 ALLOC-TEST:TAKEN !  0 ALLOC-TEST:FREED !
   [: s" 1,5" ALLOC-TEST:COUNTING NUMBER:FROM drop ;] NUMBER:E-TEXT TTHROWSQ
   ALLOC-TEST:TAKEN @ 0 > TTRUE
   ALLOC-TEST:TAKEN @ ALLOC-TEST:FREED @ T= ;

: SUM= ( str str str -- )
   {: a:str b:str want:str :}
   a X @ NUMBER:SET  b Y @ NUMBER:SET
   X @ Y @ NUMBER:ADD  want X= ;

: SAME= ( str str bool -- )
   {: a:str b:str want:bool :}
   a X @ NUMBER:SET  b Y @ NUMBER:SET
   X @ Y @ NUMBER:SAME? bool>n  want bool>n T= ;

: SIGN= ( str n -- )
   {: s:str want:n :}
   s X @ NUMBER:SET  X @ NUMBER:SIGN want T= ;

: NEGATED= ( str str -- )
   {: a:str want:str :}
   a X @ NUMBER:SET  X @ NUMBER:NEGATE  want X= ;

: I64= ( str i64 -- )
   {: s:str want:i64 :}
   s X @ NUMBER:SET  X @ NUMBER:>I64 want SOME= ;

: I64-NONE ( str -- )
   X @ NUMBER:SET  X @ NUMBER:>I64 NONE? ;

: NEGATED-ZERO-I64 ( -- )
   s" 0" X @ NUMBER:SET  X @ NUMBER:NEGATE
   X @ NUMBER:>I64 0 SOME= ;

: ROUNDED-I64 ( -- )
   s" 7.6" X @ NUMBER:SET  X @ 0 NUMBER:ROUND
   X @ NUMBER:>I64 8 SOME= ;

: I64-CASES ( -- )
   s" 0" 0 I64=  NEGATED-ZERO-I64  s" 1" 1 I64=  s" -1" -1 I64=
   s" 9223372036854775807" STR:MAX-I64 I64=
   s" -9223372036854775808" STR:MIN-I64 I64=
   s" 9223372036854775808" I64-NONE  s" -9223372036854775809" I64-NONE
   s" 1.5" I64-NONE  s" 2.000" 2 I64=
   s" 1000000000000000000000000000000000000000" I64-NONE
   ROUNDED-I64 ;

: PRODUCT= ( str str str -- )
   {: a:str b:str want:str :}
   a X @ NUMBER:SET  b Y @ NUMBER:SET
   X @ Y @ NUMBER:MUL  want X= ;

: QUOTIENT= ( str str n str -- )
   {: a:str b:str places:n want:str :}
   a X @ NUMBER:SET  b Y @ NUMBER:SET
   X @ Y @ places NUMBER:DIV  want X= ;

: ROUNDED= ( str n str -- )
   {: a:str places:n want:str :}
   a X @ NUMBER:SET
   X @ places NUMBER:ROUND  want X= ;

: CEILED= ( str n str -- )
   {: a:str places:n want:str :}
   a X @ NUMBER:SET
   X @ places NUMBER:CEIL  want X= ;

: TRIMMED= ( str str -- )
   {: a:str want:str :}
   a X @ NUMBER:SET
   X @ NUMBER:TRIM-SCALE  want X= ;

\ MUL adds the factors' scales; the trimmed product drops the zeros.
: TRIMMED-PRODUCT ( -- )
   s" 43183.0" X @ NUMBER:SET  s" 1.00" Y @ NUMBER:SET
   X @ Y @ NUMBER:MUL  s" 43183.000" X=
   X @ NUMBER:TRIM-SCALE  s" 43183" X= ;

: CEILED-QUOTIENT= ( str str n str -- )
   {: a:str b:str places:n want:str :}
   a X @ NUMBER:SET  b Y @ NUMBER:SET
   X @ Y @ places NUMBER:DIV-CEIL  want X= ;

: SQUARE ( -- )
   s" 123456789012345678.9" X @ NUMBER:SET
   X @ X @ NUMBER:MUL
   s" 15241578753238836750190519987501905.21" X= ;

: SELF-QUOTIENT ( [ ^NUMBER:number ^NUMBER:number n -- ] -- )
   {: w :}
   s" 123456789012345678.9" X @ NUMBER:SET
   X @ X @ 4 w execute  s" 1.0000" X= ;

\ A zero divisor is rejected and X keeps its value.
: DIVISOR-REJECTED ( [ ^NUMBER:number ^NUMBER:number n -- ] -- )
   {: w :}
   s" 7.25" X @ NUMBER:SET  s" 0" Y @ NUMBER:SET
   [: X @ Y @ 2 w execute ;] NUMBER:E-DIVISOR TTHROWSQ
   s" 7.25" X= ;

\ A quotient's place count outside 0 through 16383 is rejected and X keeps
\ its value.
: DIV-PLACES-REJECTED ( n [ ^NUMBER:number ^NUMBER:number n -- ] -- )
   {: n:n w :}
   s" 7.25" X @ NUMBER:SET  s" 2" Y @ NUMBER:SET
   [: X @ Y @ n w execute ;] NUMBER:E-SCALE TTHROWSQ
   s" 7.25" X= ;

\ A place count outside 0 through 16383 is rejected and X keeps its value.
: PLACES-REJECTED ( n [ ^NUMBER:number n -- ] -- )
   {: n:n w :}
   s" 7.25" X @ NUMBER:SET
   [: X @ n w execute ;] NUMBER:E-SCALE TTHROWSQ
   s" 7.25" X= ;

\ A product of 18000 decimals is rejected and X keeps its value.
: SCALE-REJECTED ( -- )
   s" 1e-9000" X @ NUMBER:SET  s" 1e-9000" Y @ NUMBER:SET
   [: X @ Y @ NUMBER:MUL ;] NUMBER:E-SCALE TTHROWSQ
   X @ Y @ NUMBER:SAME? TTRUE ;

\ A product of 16000 decimals is within the limit.
: SCALE-ADMITTED ( -- )
   s" 1e-8000" X @ NUMBER:SET  s" 1e-8000" Y @ NUMBER:SET
   X @ Y @ NUMBER:MUL
   s" 1e-16000" Y @ NUMBER:SET
   X @ Y @ NUMBER:SAME? TTRUE ;

131072 constant MOST-WHOLE

\ v gains n copies of the digit.
: REPEATED ( ^VEC:vector<u8> u8 n -- )
   {: v:^ ch:u8 k:n :}
   k 0 ?do ch v VEC:PUSH c! loop ;

\ A sum past 131072 whole digits is rejected and X keeps its value; one at
\ the limit, or with an operand at it, is not.
: SUM-OVERFLOW ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v 0 VEC:RESIZE  v 57 MOST-WHOLE REPEATED
   v VEC:BYTES X @ NUMBER:SET  s" 1" Y @ NUMBER:SET
   [: X @ Y @ NUMBER:ADD ;] NUMBER:E-OVERFLOW TTHROWSQ
   v VEC:BYTES X=
   s" -1" Y @ NUMBER:SET  X @ Y @ NUMBER:ADD
   v 0 VEC:RESIZE  v 57 MOST-WHOLE 1- REPEATED  v 56 1 REPEATED
   v VEC:BYTES X=
   v 0 VEC:RESIZE  v 57 MOST-WHOLE 1- REPEATED
   v VEC:BYTES X @ NUMBER:SET  s" 1" Y @ NUMBER:SET
   X @ Y @ NUMBER:ADD
   v 0 VEC:RESIZE  v 49 1 REPEATED  v 48 MOST-WHOLE 1- REPEATED
   v VEC:BYTES X=
   \ 131076 digits fill 7282 limbs of 18 exactly.
   v 0 VEC:RESIZE  v 57 MOST-WHOLE REPEATED  s" .9999" v VEC:APPEND
   v VEC:BYTES X @ NUMBER:SET  s" 0.0001" Y @ NUMBER:SET
   [: X @ Y @ NUMBER:ADD ;] NUMBER:E-OVERFLOW TTHROWSQ
   v VEC:BYTES X= ;

\ A product past 131072 whole digits is rejected and X keeps its value.
: MUL-OVERFLOW ( -- )
   s" 1e65536" X @ NUMBER:SET  s" 1e65536" Y @ NUMBER:SET
   [: X @ Y @ NUMBER:MUL ;] NUMBER:E-OVERFLOW TTHROWSQ
   X @ Y @ NUMBER:SAME? TTRUE
   s" 1e65535" X @ NUMBER:SET  X @ Y @ NUMBER:MUL
   s" 1e131071" Y @ NUMBER:SET  X @ Y @ NUMBER:SAME? TTRUE ;

\ A quotient past 131072 whole digits only once rounded up is rejected and X
\ keeps its value.
: CEIL-OVERFLOW ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v 0 VEC:RESIZE  v 57 MOST-WHOLE REPEATED  s" .1" v VEC:APPEND
   v VEC:BYTES X @ NUMBER:SET  s" 1" Y @ NUMBER:SET
   [: X @ Y @ 0 NUMBER:DIV-CEIL ;] NUMBER:E-OVERFLOW TTHROWSQ
   v VEC:BYTES X= ;

\ A quotient past 131072 whole digits is rejected and X keeps its value.
: DIV-OVERFLOW ( [ ^NUMBER:number ^NUMBER:number n -- ] -- )
   {: w :}
   s" 1e131071" X @ NUMBER:SET  s" 0.1" Y @ NUMBER:SET
   [: X @ Y @ 0 w execute ;] NUMBER:E-OVERFLOW TTHROWSQ
   s" 1e131071" Y @ NUMBER:SET  X @ Y @ NUMBER:SAME? TTRUE
   s" 1" Y @ NUMBER:SET  X @ Y @ 0 w execute
   s" 1e131071" Y @ NUMBER:SET  X @ Y @ NUMBER:SAME? TTRUE ;

\ A round up past 131072 whole digits is rejected and X keeps its value; one
\ to 131072 whole digits is not, nor one at 131072 that a digit below nine
\ absorbs.
: ROUND-OVERFLOW ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v 0 VEC:RESIZE  v 57 MOST-WHOLE REPEATED  s" .5" v VEC:APPEND
   v VEC:BYTES X @ NUMBER:SET  REASON:RELEASE
   [: X @ 0 NUMBER:ROUND ;] NUMBER:E-OVERFLOW TTHROWSQ
   NUMBER:E-OVERFLOW REASON:TEXT$
   s" expected at most 131072 whole digits, found 131073; round to more places"
   T$=
   REASON:RELEASE
   v VEC:BYTES X=
   v VEC:BYTES X @ NUMBER:SET
   [: X @ 0 NUMBER:CEIL ;] NUMBER:E-OVERFLOW TTHROWSQ
   v VEC:BYTES X=
   v 0 VEC:RESIZE  v 57 MOST-WHOLE 1- REPEATED  s" .5" v VEC:APPEND
   v VEC:BYTES X @ NUMBER:SET  X @ 0 NUMBER:ROUND
   v 0 VEC:RESIZE  v 49 1 REPEATED  v 48 MOST-WHOLE 1- REPEATED
   v VEC:BYTES X=
   v 0 VEC:RESIZE  v 56 1 REPEATED  v 57 MOST-WHOLE 1- REPEATED
   s" .5" v VEC:APPEND
   v VEC:BYTES X @ NUMBER:SET  X @ 0 NUMBER:ROUND
   v 0 VEC:RESIZE  v 57 1 REPEATED  v 48 MOST-WHOLE 1- REPEATED
   v VEC:BYTES X= ;

: OVERFLOW-REJECTED ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: v SUM-OVERFLOW  v CEIL-OVERFLOW  v ROUND-OVERFLOW ;] [: v VEC:DELETE ;]
   finally
   MUL-OVERFLOW
   ['] NUMBER:DIV DIV-OVERFLOW  ['] NUMBER:DIV-CEIL DIV-OVERFLOW ;

\ The text is rejected and X keeps its value.
: REJECTED ( str -- )
   {: s:str :}
   s" 7.25" X @ NUMBER:SET
   [: s X @ NUMBER:SET ;] NUMBER:E-TEXT TTHROWSQ
   s" 7.25" X= ;

: REASON= ( -- )
   [: s" 1,5" X @ NUMBER:SET ;] NUMBER:E-TEXT TTHROWSQ
   NUMBER:E-TEXT REASON:TEXT$
   s" 1:2: `1,5`: expected a digit, `.`, an exponent or the end, found `,`; write an optional sign, digits with an optional `.` and an optional exponent, such as `-12.5e-3`"
   T$=
   REASON:RELEASE ;

\ The exponent is past its cap, so the count found is only a bound.
: CAPPED-REASON ( -- )
   [: s" 1e99999999999" X @ NUMBER:SET ;] NUMBER:E-TEXT TTHROWSQ
   NUMBER:E-TEXT REASON:TEXT$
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
   GROWTHLESS NUMBER:NEW {: z:^ :}
   s" 1" z NUMBER:SET  s" 0.5" Y @ NUMBER:SET
   [: z Y @ NUMBER:ADD ;] E-MEM-SIZE TTHROWSQ
   DECODED @ 0 VEC:RESIZE
   z DECODED @ NUMBER:TEXT+
   DECODED @ VEC:BYTES s" 1" T$=
   z NUMBER:DELETE ;

: SELF-SUM ( -- )
   s" 123456789012345678.9" X @ NUMBER:SET
   X @ X @ NUMBER:ADD
   s" 246913578024691357.8" X= ;

60 constant MOST-COLUMNS
40 constant MOST-SCALE

: COLUMN-MORE? ( ^VEC:vector<u8> -- bool )
   VEC:COUNT MOST-COLUMNS <  24 PROP:MORE?  and ;

\ Digit columns, least significant first.
TYPED-VARIABLE A ^VEC:vector<u8>
TYPED-VARIABLE B ^VEC:vector<u8>
TYPED-VARIABLE R ^VEC:vector<u8>
TYPED-VARIABLE REST ^VEC:vector<u8>
\ The operands' and the wanted texts.
TYPED-VARIABLE X$ ^VEC:vector<u8>
TYPED-VARIABLE Y$ ^VEC:vector<u8>
TYPED-VARIABLE WANT$ ^VEC:vector<u8>
TYPED-VARIABLE GOT$ ^VEC:vector<u8>
\ A quotient and a bound on it.
TYPED-VARIABLE Q ^NUMBER:number
TYPED-VARIABLE W ^NUMBER:number

: BYTES ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

: PUT ( n ^VEC:vector<u8> -- ) swap >U8 swap VEC:PUSH c! ;

: EMPTY ( ^VEC:vector<u8> -- ) 0 VEC:RESIZE ;

\ Nines and zeros come up more than other digits: carries run on nines.
: DIGIT ( -- n )
   14 PROP:RND% dup 9 > if 11 > if 0 else 9 then then ;

: COLUMN ( ^VEC:vector<u8> n -- u8 )
   {: v:^ at:n :}
   at 0 <  at v VEC:COUNT >=  or if 0 else v at VEC:AT c@ then >U8 ;

\ The highest nonzero column, -1 for zero.
: TOP ( ^VEC:vector<u8> -- n )
   {: v:^ :}
   v VEC:COUNT begin
      1- dup 0 >= if v over COLUMN 0= else false then
   0= until ;

\ The zero columns below the first nonzero one, at most n.
: LOW-ZEROS ( ^VEC:vector<u8> n -- n )
   {: v:^ most:n :}
   0 begin dup most < if v over COLUMN 0= else false then while 1+ repeat ;

\ The number's text as NUMBER writes it: the columns from n up, n decimals.
: SPELL ( ^VEC:vector<u8> n n bool ^VEC:vector<u8> -- )
   {: v:^ from:n scale:n neg:bool out:^ :}
   v TOP {: top:n :}
   neg  top from >=  and if 45 out PUT then
   top from scale + < if 48 out PUT else
      from scale +  top do v i COLUMN 48 + out PUT -1 +loop
   then
   scale 0= if exit then
   46 out PUT
   from  from scale + 1-  do v i COLUMN 48 + out PUT -1 +loop ;

\ One column of a + b = r by column addition; the carry in and out.
: SUM-COLUMN ( n n n -- n )
   {: carry:n x:n y:n :}
   x A @ PUT  y B @ PUT
   x y + carry + dup 10 mod R @ PUT  10 / ;

\ How many low columns stay zero, so the operands' scales can differ.
: ZEROED ( -- n )
   3 PROP:RND% 0= if 0 else 30 PROP:RND% then ;

\ The column above which an operand is zero, so a difference can lose limbs.
: ENDED ( -- n )
   3 PROP:RND% 0= if MOST-COLUMNS else MOST-COLUMNS PROP:RND% then ;

: DIGIT-IN ( n n -- n )
   {: from:n to:n :}
   A @ VEC:COUNT {: at:n :}
   at from >=  at to <  and if DIGIT else 0 then ;

: SUM-COLUMNS ( -- )
   A @ EMPTY  B @ EMPTY  R @ EMPTY
   ZEROED ENDED ZEROED ENDED {: za:n ha:n zb:n hb:n :}
   0 begin A @ COLUMN-MORE? while
      za ha DIGIT-IN  zb hb DIGIT-IN  SUM-COLUMN
   repeat
   dup 0<> if 0 0 SUM-COLUMN then drop ;

: SET-X ( ^VEC:vector<u8> ^NUMBER:number -- ) swap VEC:BYTES swap NUMBER:SET ;

: TEXT-OF ( ^NUMBER:number -- str )
   DECODED @ EMPTY  DECODED @ NUMBER:TEXT+  DECODED @ VEC:BYTES ;

\ Names the case: the operands and the word between them.
: NAMED ( str -- )
   {: op:str :}
   X$ @ VEC:BYTES PROP:NOTE  op PROP:NOTE  Y$ @ VEC:BYTES PROP:NOTE ;

: AGREES ( str -- )
   WANT$ @ VEC:BYTES s" text" PROP:AGREE$ ;

\ x + y = w from the columns: a + b = r, or r + -a = b, either order and sign.
: SUM-OK? ( -- bool )
   SUM-COLUMNS
   2 PROP:RND% 0<>  2 PROP:RND% 0<>  2 PROP:RND% 0<>
   {: diff:bool neg:bool swapped:bool :}
   diff if R @ A @ B @ else A @ B @ R @ then {: xv:^ yv:^ wv:^ :}
   MOST-SCALE PROP:RND% {: scale:n :}
   xv scale LOW-ZEROS  scale 1+ PROP:RND% min
   yv scale LOW-ZEROS  scale 1+ PROP:RND% min {: tx:n ty:n :}
   swapped if Y$ @ X$ @ else X$ @ Y$ @ then {: xs:^ ys:^ :}
   xs EMPTY  ys EMPTY  WANT$ @ EMPTY
   xv tx scale tx - neg xs SPELL
   yv ty scale ty - neg diff if 0= then ys SPELL
   wv  tx ty min  scale tx ty min -  neg  WANT$ @ SPELL
   X$ @ X @ SET-X  Y$ @ Y @ SET-X
   s"  + " NAMED
   X @ Y @ NUMBER:ADD
   X @ TEXT-OF AGREES true ;

: DRAW-NUMBER ( -- n bool )
   A @ EMPTY
   begin A @ COLUMN-MORE? while
      DIGIT A @ PUT
   repeat
   MOST-SCALE PROP:RND%  2 PROP:RND% 0<> ;

: ZEROS+ ( n ^VEC:vector<u8> -- )
   {: k:n out:^ :}
   k 0 ?do 48 out PUT loop ;

\ The mantissa: n digits, the columns from n up last, and a point before the
\ last n of them.
: MANTISSA+ ( n n n ^VEC:vector<u8> -- )
   {: len:n from:n decimals:n out:^ :}
   A @ VEC:COUNT from - {: m:n :}
   len 0 ?do
      len i - decimals = if 46 out PUT then
      len i - m > if 48 else A @ from len i - 1- + COLUMN 48 + then out PUT
   loop
   decimals 0=  2 PROP:RND% 0<>  and if 46 out PUT then ;

: EXPONENT+ ( n ^VEC:vector<u8> -- )
   {: e:n out:^ :}
   e 0=  2 PROP:RND% 0=  and if exit then
   2 PROP:RND% 0= if 101 else 69 then out PUT
   e 0 < if 45 out PUT else 2 PROP:RND% 0<> if 43 out PUT then then
   3 PROP:RND% out ZEROS+
   e abs FMT:INT$ out VEC:APPEND ;

\ Another spelling of the number in A: a sign, leading zeros, the point moved
\ and an exponent that moves it back; low zeros of an integer go to the exponent.
: RESPELL ( n bool ^VEC:vector<u8> -- )
   {: scale:n neg:bool out:^ :}
   scale 0= if A @ A @ VEC:COUNT LOW-ZEROS  A @ VEC:COUNT 1+ PROP:RND% min else 0 then
   {: z:n :}
   A @ VEC:COUNT z - {: m:n :}
   m 4 + PROP:RND% {: decimals:n :}
   m decimals max  3 PROP:RND% + 1 max {: len:n :}
   neg if 45 out PUT else 2 PROP:RND% 0<> if 43 out PUT then then
   len z decimals out MANTISSA+
   decimals scale - z + out EXPONENT+ ;

\ SET of any spelling writes the one text.
: TEXT-OK? ( -- bool )
   DRAW-NUMBER {: scale:n neg:bool :}
   X$ @ EMPTY  Y$ @ EMPTY  WANT$ @ EMPTY
   A @ 0 scale neg WANT$ @ SPELL
   scale neg X$ @ RESPELL
   s" " NAMED
   X$ @ X @ SET-X
   X @ TEXT-OF AGREES true ;

\ B becomes A with one column changed.
: CHANGED ( -- )
   B @ EMPTY
   A @ VEC:COUNT 0 ?do A @ i COLUMN B @ PUT loop
   A @ VEC:COUNT 1+ PROP:RND% {: at:n :}
   at B @ VEC:COUNT = if 0 B @ PUT then
   B @ at COLUMN  1+ 9 PROP:RND% +  10 mod >U8  B @ at VEC:AT c! ;

: SAME-BOTH ( bool -- )
   {: want:bool :}
   X$ @ X @ SET-X  Y$ @ Y @ SET-X
   X @ Y @ NUMBER:SAME? bool>n  want bool>n  s" x SAME? y" PROP:AGREE
   Y @ X @ NUMBER:SAME? bool>n  want bool>n  s" y SAME? x" PROP:AGREE ;

\ More decimals: zeros after the point leave the value.
: PADDED ( n ^VEC:vector<u8> -- )
   {: scale:n out:^ :}
   20 PROP:RND% {: k:n :}
   scale 0=  k 0 >  and if 46 out PUT then
   k out ZEROS+ ;

\ Equal values at any two scales are the same; a changed column is not, and a
\ flipped sign is not unless the value is zero.
: SAME-OK? ( -- bool )
   DRAW-NUMBER {: scale:n neg:bool :}
   X$ @ EMPTY  Y$ @ EMPTY
   A @ 0 scale neg X$ @ SPELL
   3 PROP:RND% {: kind:n :}
   kind 0= if A @ 0 scale neg Y$ @ SPELL then
   kind 1 = if CHANGED  B @ 0 scale neg Y$ @ SPELL then
   kind 2 = if A @ 0 scale neg 0= Y$ @ SPELL then
   scale Y$ @ PADDED
   kind 0=  kind 2 =  A @ TOP 0 <  and  or {: want:bool :}
   s"  same as " NAMED
   want SAME-BOTH true ;

\ From a + b = r, r against a is b's sign, or r's sign when the signs differ
\ (0 when r, and so a, is zero); reversed for both negated and when swapped.
: ORDER-OK? ( -- bool )
   SUM-COLUMNS
   4 PROP:RND%  2 PROP:RND% 0<> {: signs:n swapped:bool :}
   MOST-SCALE PROP:RND% {: scale:n :}
   R @ scale LOW-ZEROS  scale 1+ PROP:RND% min
   A @ scale LOW-ZEROS  scale 1+ PROP:RND% min {: tr:n ta:n :}
   swapped if Y$ @ X$ @ else X$ @ Y$ @ then {: rs:^ as:^ :}
   rs EMPTY  as EMPTY
   R @ tr scale tr -  signs 1 =  signs 3 =  or  rs SPELL
   A @ ta scale ta -  signs 1 =  signs 2 =  or  as SPELL
   signs 2 < if B @ else R @ then TOP 0< if 0 else 1 then
   signs 1 =  signs 3 =  or if negate then
   swapped if negate then {: want:n :}
   X$ @ X @ SET-X  Y$ @ Y @ SET-X
   s"  compared with " NAMED
   X @ Y @ NUMBER:COMPARE  want  s" x COMPARE y" PROP:AGREE true ;

\ R becomes A times B by column multiplication.
: MUL-COLUMNS ( -- )
   R @ EMPTY
   A @ VEC:COUNT  B @ VEC:COUNT + 0 ?do 0 R @ PUT loop
   A @ VEC:COUNT 0 ?do
      A @ i COLUMN {: d:n :}
      0 B @ VEC:COUNT 0 ?do
         R @ j i + COLUMN +  B @ i COLUMN d * +
         dup 10 mod >U8  R @ j i + VEC:AT c!  10 /
      loop
      >U8 R @ i B @ VEC:COUNT + VEC:AT c!
   loop ;

: DRAW-COLUMNS ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v EMPTY
   begin v COLUMN-MORE? while
      DIGIT v PUT
   repeat ;

\ x times y = w from the columns: a times b = r, the scales added.
: MUL-OK? ( -- bool )
   A @ DRAW-COLUMNS  B @ DRAW-COLUMNS  MUL-COLUMNS
   MOST-SCALE PROP:RND%  MOST-SCALE PROP:RND%
   2 PROP:RND% 0<>  2 PROP:RND% 0<>
   {: sa:n sb:n na:bool nb:bool :}
   X$ @ EMPTY  Y$ @ EMPTY  WANT$ @ EMPTY
   A @ 0 sa na X$ @ SPELL  B @ 0 sb nb Y$ @ SPELL
   na bool>n nb bool>n <> {: neg:bool :}
   R @ 0 sa sb + neg WANT$ @ SPELL
   s"  x " NAMED
   X$ @ X @ SET-X  Y$ @ Y @ SET-X
   X @ Y @ NUMBER:MUL
   X @ TEXT-OF AGREES true ;

\ The columns of v plus one.
: PLUS-ONE ( ^VEC:vector<u8> -- )
   {: v:^ :}
   0 begin {: at:n :}
      at v VEC:COUNT = if 0 v PUT then
      v at COLUMN 9 = if
         0 v at VEC:AT c!  at 1+ false
      else
         v at COLUMN 1+ >U8  v at VEC:AT c!  0 true
      then
   until drop ;

\ R becomes A at the first scale rounded to the second, half away from zero,
\ its scale the second.
: ROUND-COLUMNS ( n n -- )
   {: scale:n places:n :}
   R @ EMPTY
   places scale >= if
      places scale - 0 ?do 0 R @ PUT loop
      A @ VEC:COUNT 0 ?do A @ i COLUMN R @ PUT loop
      exit
   then
   scale places - {: d:n :}
   A @ VEC:COUNT d ?do A @ i COLUMN R @ PUT loop
   A @ d 1- COLUMN 5 >= if R @ PLUS-ONE then ;

\ ROUND of the text gives the text rounded digit by digit.
: ROUND-OK? ( -- bool )
   DRAW-NUMBER {: scale:n neg:bool :}
   scale 6 + PROP:RND% {: places:n :}
   scale places ROUND-COLUMNS
   X$ @ EMPTY  Y$ @ EMPTY  WANT$ @ EMPTY
   A @ 0 scale neg X$ @ SPELL
   places FMT:INT$ Y$ @ VEC:APPEND
   R @ 0 places neg WANT$ @ SPELL
   s"  to " NAMED
   X$ @ X @ SET-X
   X @ places NUMBER:ROUND
   X @ TEXT-OF AGREES true ;

\ v's columns move up n places, zeros below them.
: RAISE ( ^VEC:vector<u8> n -- )
   {: v:^ k:n :}
   v VEC:COUNT {: c:n :}
   k 0 ?do 0 v PUT loop
   c 0 ?do  v c 1- i - COLUMN  v c 1- i - k + VEC:AT c!  loop
   k 0 ?do 0 v i VEC:AT c! loop ;

: AT-LEAST? ( ^VEC:vector<u8> ^VEC:vector<u8> -- bool )
   {: v:^ w:^ :}
   v VEC:COUNT  w VEC:COUNT  max {: k:n :}
   k 0 ?do
      v k 1- i - COLUMN  w k 1- i - COLUMN {: a:n b:n :}
      a b <> if a b > unloop exit then
   loop true ;

\ v becomes v minus w, w at most v.
: LESS ( ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: v:^ w:^ :}
   0 v VEC:COUNT 0 ?do
      v i COLUMN  w i COLUMN -  swap -
      dup 0 < if 10 + 1 else 0 then
      swap >U8 v i VEC:AT c!
   loop drop ;

: TWICE ( ^VEC:vector<u8> -- )
   {: v:^ :}
   0 v VEC:COUNT 0 ?do
      v i COLUMN 2 * +  dup 10 mod >U8  v i VEC:AT c!  10 /
   loop
   dup 0<> if v PUT else drop then ;

\ R becomes A over B by long division, one more when twice the remainder is
\ at least B: half away from zero.
: DIV-COLUMNS ( -- )
   R @ EMPTY  REST @ EMPTY
   A @ VEC:COUNT {: k:n :}
   k 0 ?do 0 R @ PUT loop
   k 0 ?do
      REST @ 1 RAISE  A @ k 1- i - COLUMN  REST @ 0 VEC:AT c!
      0 begin REST @ B @ AT-LEAST? while REST @ B @ LESS 1+ repeat
      >U8 R @ k 1- i - VEC:AT c!
      REST @  REST @ TOP 1+  VEC:RESIZE-N
   loop
   REST @ TWICE  REST @ B @ AT-LEAST? if R @ PLUS-ONE then ;

\ w becomes a copy of v.
: COPY ( ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: v:^ w:^ :}
   w EMPTY  v VEC:COUNT 0 ?do v i COLUMN w PUT loop ;

\ A becomes 2A+1 times B and B twice B, so A over B is the drawn A and a
\ half: a tie, which random columns almost never give.
: TIE ( -- )
   A @ TWICE  A @ PLUS-ONE  MUL-COLUMNS  R @ A @ COPY  B @ TWICE ;

\ x over y to n places = w from the columns: a over b = r, each raised so the
\ quotient's columns are n places; a tie's x has n more places than y.
: DIV-OK? ( -- bool )
   A @ DRAW-COLUMNS  B @ DRAW-COLUMNS
   B @ TOP 0 < if 1 B @ PUT then
   2 PROP:RND% 0<> {: tie:bool :}
   tie if TIE then
   MOST-SCALE PROP:RND%  MOST-SCALE PROP:RND%
   2 PROP:RND% 0<>  2 PROP:RND% 0<>
   {: sb:n places:n na:bool nb:bool :}
   tie if sb places + else MOST-SCALE PROP:RND% then {: sa:n :}
   X$ @ EMPTY  Y$ @ EMPTY  WANT$ @ EMPTY
   A @ 0 sa na X$ @ SPELL  B @ 0 sb nb Y$ @ SPELL
   sb places + sa - {: e:n :}
   A @  e 0 max RAISE  B @  e negate 0 max RAISE
   DIV-COLUMNS
   R @ 0 places  na bool>n nb bool>n <>  WANT$ @ SPELL
   s"  / " NAMED
   X$ @ X @ SET-X  Y$ @ Y @ SET-X
   X @ Y @ places NUMBER:DIV
   X @ TEXT-OF AGREES true ;

\ q = x DIV-CEIL y to n places and u = 10^-n give q*y >= x > (q-u)*y, both
\ reversed for a negative y; an exact x has n more places than y.
: CEIL-OK? ( -- bool )
   A @ DRAW-COLUMNS  B @ DRAW-COLUMNS
   B @ TOP 0 < if 1 B @ PUT then
   2 PROP:RND% 0<> {: exact:bool :}
   exact if MUL-COLUMNS  R @ A @ COPY then
   MOST-SCALE PROP:RND%  MOST-SCALE PROP:RND%
   2 PROP:RND% 0<>  2 PROP:RND% 0<>
   {: sb:n places:n na:bool nb:bool :}
   exact if sb places + else MOST-SCALE PROP:RND% then {: sa:n :}
   X$ @ EMPTY  Y$ @ EMPTY  GOT$ @ EMPTY
   A @ 0 sa na X$ @ SPELL  B @ 0 sb nb Y$ @ SPELL
   s"  / " NAMED  s"  to " PROP:NOTE  places FMT:INT$ PROP:NOTE
   X$ @ X @ SET-X  Y$ @ Y @ SET-X
   X @ Q @ NUMBER:COPY  Q @ Y @ places NUMBER:DIV-CEIL
   s" -1e-" GOT$ @ VEC:APPEND  places FMT:INT$ GOT$ @ VEC:APPEND
   GOT$ @ W @ SET-X  W @ Q @ NUMBER:ADD  W @ Y @ NUMBER:MUL
   Q @ Y @ NUMBER:MUL
   nb if -1 else 1 then {: sign:n :}
   Q @ X @ NUMBER:COMPARE sign * 0<
   if s" q*y on the wrong side of x" PROP:FAIL then
   X @ W @ NUMBER:COMPARE sign *  1
   s" x COMPARE (q-u)*y, times y's sign" PROP:AGREE
   true ;

\ The byte in the plain text and the underscored one.
: BOTH+ ( n -- )
   dup X$ @ PUT  Y$ @ PUT ;

\ Underscores between two digits of the underscored text, mostly none; true
\ for two.
: GAP+ ( -- bool )
   8 PROP:RND% 5 - 0 max {: k:n :}
   k 0 ?do 95 Y$ @ PUT loop  k 1 > ;

\ An underscore at an end of a digit run, rarely.
: EDGE+ ( -- bool )
   16 PROP:RND% 15 = {: edge:bool :}
   edge if 95 Y$ @ PUT then  edge ;

\ Up to most digits, underscores between and around them in the underscored
\ text; true when two underscores meet, and true when one ends the run.
: RUN+ ( n n -- bool bool )
   {: most:n odds:n :}
   most 0 >  odds PROP:MORE?  and 0= if false false exit then
   EDGE+  DIGIT 48 + BOTH+
   false 1 begin dup most <  odds PROP:MORE?  and while
      swap GAP+ or  DIGIT 48 + BOTH+  swap 1+
   repeat drop
   EDGE+ rot or ;

: OR2 ( bool bool bool bool -- bool bool )
   {: a:bool b:bool c:bool d:bool :}
   a c or  b d or ;

: SIGN+ ( -- )
   3 PROP:RND% {: sign:n :}
   sign 1 = if 45 BOTH+ then  sign 2 = if 43 BOTH+ then ;

\ A point and decimals when drawn: RUN+'s flags and true.
: POINT+ ( -- bool bool bool )
   2 PROP:RND% 0= if false false false exit then
   46 BOTH+  9 7 RUN+ true ;

\ An exponent when drawn: RUN+'s flags and true.
: POWER+ ( -- bool bool bool )
   2 PROP:RND% 0= if false false false exit then
   2 PROP:RND% 0= if 101 else 69 then BOTH+
   SIGN+  3 3 RUN+ true ;

\ X$ a text SET may read, Y$ it with underscores; RUN+'s flags over its
\ runs, and true when it has no point and no exponent.
: SPELLING ( -- bool bool bool )
   X$ @ EMPTY  Y$ @ EMPTY  SIGN+
   22 15 RUN+
   POINT+ {: point:bool :} OR2
   POWER+ {: power:bool :} OR2
   point power or 0= ;

\ No byte of the text but a zero or a point.
: ZEROS? ( str -- bool )
   {: t:str :}
   t STR:LEN 0 ?do
      t STR:DATA i + c@ {: ch:n :}
      ch 48 <>  ch 46 <>  and if false unloop exit then
   loop true ;

\ The bytes before the text's point.
: POINT-AT ( str -- n )
   {: t:str :}
   0 begin
      dup t STR:LEN < if t STR:DATA over + c@ 46 <> else false then
   while 1+ repeat ;

\ An integer's text within i64.
: IN-I64? ( str -- bool )
   {: w:str :}
   w s" -" STR:STARTS-WITH? if STR:MIN-I64 else STR:MAX-I64 then
   FMT:INT$ {: most:str :}
   w STR:LEN most STR:LEN <> if w STR:LEN most STR:LEN < exit then
   most w STR:< 0= ;

\ SET's value of X$ as an i64's text, none when SET rejects X$ or the
\ value is not an integer within i64.
: VALUE$ ( -- str )
   [: X$ @ X @ SET-X ;] catch {: code:n :}
   code 0<> if
      code NUMBER:E-TEXT <> if code throw then
      s" none" exit
   then
   X @ TEXT-OF {: t:str :}
   t POINT-AT {: at:n :}
   t 0 at STR:SLICE {: w:str :}
   t at  t STR:LEN at -  STR:SLICE ZEROS?  w IN-I64?  and
   if w else s" none" then ;

: ANSWER+ ( option<i64> -- )
   MATCH option
      none OF s" none" GOT$ @ VEC:APPEND ENDOF
      some OF FMT:INT$ GOT$ @ VEC:APPEND ENDOF
   ;MATCH ;

\ What EXACT and INTEGER should answer, from the flags SPELLING answers.
: WANTS ( bool bool bool -- )
   {: doubled:bool edged:bool integer:bool :}
   VALUE$ {: v:str :}
   WANT$ @ EMPTY  s" exact " WANT$ @ VEC:APPEND
   doubled edged or if s" none" else v then WANT$ @ VEC:APPEND
   s"  integer " WANT$ @ VEC:APPEND
   integer edged 0= and if v else s" none" then WANT$ @ VEC:APPEND ;

\ EXACT and INTEGER of a text with underscores answer the value SET reads
\ from it without them when that is an integer within i64: EXACT when no
\ two underscores meet, INTEGER when the text has no point or exponent;
\ neither when an underscore ends a digit run.
: EXACT-OK? ( -- bool )
   SPELLING WANTS
   Y$ @ VEC:BYTES {: t:str :}
   GOT$ @ EMPTY  s" exact " GOT$ @ VEC:APPEND  t NUMBER:EXACT ANSWER+
   s"  integer " GOT$ @ VEC:APPEND  t NUMBER:INTEGER ANSWER+
   s" `" PROP:NOTE  t PROP:NOTE  s" `" PROP:NOTE
   GOT$ @ VEC:BYTES WANT$ @ VEC:BYTES s" answers" PROP:AGREE$ true ;

500 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config

: OPEN ( -- )
   BYTES A !  BYTES B !  BYTES R !  BYTES REST !
   BYTES X$ !  BYTES Y$ !  BYTES WANT$ !  BYTES GOT$ !
   HEAP:ALLOCATOR NUMBER:NEW Q !  HEAP:ALLOCATOR NUMBER:NEW W !
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED ! ;

: CLOSE ( -- )
   A @ VEC:DELETE  B @ VEC:DELETE  R @ VEC:DELETE  REST @ VEC:DELETE
   X$ @ VEC:DELETE  Y$ @ VEC:DELETE  WANT$ @ VEC:DELETE
   GOT$ @ VEC:DELETE  Q @ NUMBER:DELETE  W @ NUMBER:DELETE ;

\ The plain text of the number written as the first text is the second, added
\ after what the vector holds.
: READS ( str str -- )
   {: s:str want:str :}
   s T-LABEL
   DECODED @ 0 VEC:RESIZE  s" =" DECODED @ VEC:APPEND
   s DECODED @ NUMBER:TEXT MATCH option
      none OF false TTRUE ENDOF
      some OF want T$= ENDOF
   ;MATCH
   DECODED @ VEC:BYTES STR:LEN  want STR:LEN 1+ T= ;

\ The text has no one reading, and the vector keeps what it holds.
: UNREAD ( str -- )
   {: s:str :}
   s T-LABEL
   DECODED @ 0 VEC:RESIZE  s" =" DECODED @ VEC:APPEND
   s DECODED @ NUMBER:TEXT MATCH option
      none OF true TTRUE ENDOF
      some OF s" none" T$= ENDOF
   ;MATCH
   DECODED @ VEC:BYTES s" =" T$= ;

: ONE-COMMA ( -- )
   s" 0,03" s" 0.03" READS  s" 3,00" s" 3.00" READS
   s" 12,5" s" 12.5" READS  s" 0,1234" s" 0.1234" READS
   s" 0,125" s" 0.125" READS  s" 1234,5" s" 1234.5" READS
   s" -0,03" s" -0.03" READS  s" +12,5" s" 12.5" READS
   s" 1,234" UNREAD  s" 12,345" UNREAD  s" 1234,567" UNREAD
   s" 00,125" UNREAD  s" -1,234" UNREAD
   s" ,5" UNREAD  s" 5," UNREAD ;

: BOTH-SIGNS ( -- )
   s" 1.234,50" s" 1234.50" READS  s" 1,234.50" s" 1234.50" READS
   s" 1.234.567,8" s" 1234567.8" READS  s" 1,234,567.8" s" 1234567.8" READS
   s" 1.234,567" s" 1234.567" READS  s" -12.345,6" s" -12345.6" READS
   s" 1.234,56,7" UNREAD  s" 1,234.567.890" UNREAD  s" 1,2.5" UNREAD
   s" 1234.567,8" UNREAD  s" 0.123,4" UNREAD  s" 1.234," UNREAD
   s" .234,5" UNREAD  s" 1.,234" UNREAD ;

: GROUPS ( -- )
   s" 1.234.567" s" 1234567" READS  s" 1,234,567" s" 1234567" READS
   s" -12,345,678" s" -12345678" READS
   s" 1.2.3" UNREAD  s" 1,23,456" UNREAD  s" 1234.567.890" UNREAD
   s" 0.123.456" UNREAD  s" 1.234.56" UNREAD  s" 1..234" UNREAD
   s" 24.12.2026" UNREAD ;

: PLAIN ( -- )
   s" 0.125" s" 0.125" READS  s" 0.03" s" 0.03" READS
   s" 1234.567" s" 1234.567" READS  s" -.5" s" -0.5" READS
   s" 1.234" UNREAD  s" 100.000" UNREAD  s" -12.500" UNREAD
   s" 12.5" s" 12.5" READS  s" 15" s" 15" READS  s" -7" s" -7" READS
   s" .5" s" 0.5" READS  s" 5." s" 5" READS ;

: OTHER-TEXTS ( -- )
   s" " UNREAD  s" -" UNREAD  s" ." UNREAD  s" ," UNREAD  s" --5" UNREAD
   s" 5-" UNREAD  s" 5 %" UNREAD  s"  5" UNREAD
   s" 007" UNREAD  s" 00,5" UNREAD  s" 01.5" UNREAD
   s" (5)" UNREAD  s\" \xE2\x88\x925" UNREAD  s" -+5" UNREAD
   s" 1e3" UNREAD  s" 1_000" UNREAD  s" 0,03 EUR" UNREAD  s" 0x1,5" UNREAD ;

: SPACES ( -- )
   s" 1 234,50" s" 1234.50" READS  s" 1 234" s" 1234" READS
   s" 12 345 678.9" s" 12345678.9" READS  s" 123 456" s" 123456" READS
   s" 1 234,567" s" 1234.567" READS  s" 1 234.567" s" 1234.567" READS
   s" -1 234,5" s" -1234.5" READS
   s\" 1\xC2\xA0234,50" s" 1234.50" READS
   s\" 1\xE2\x80\xAF234,50" s" 1234.50" READS
   s\" 1\xE2\x80\x89234,50" s" 1234.50" READS
   s\" 1\xC2\xA0234 567" s" 1234567" READS ;

: APOSTROPHES ( -- )
   s" 1'234.50" s" 1234.50" READS  s" 1'234'567" s" 1234567" READS
   s" 1'234,567" s" 1234.567" READS
   s\" 1\xE2\x80\x99234.50" s" 1234.50" READS ;

: MISPLACED ( -- )
   s"  1 234" UNREAD  s" 1 234 " UNREAD  s" 1  234" UNREAD
   s" - 1 234" UNREAD  s" 1 234 ,5" UNREAD  s" 1 234, 5" UNREAD
   s" 1 234 .5" UNREAD  s" 1,234 567" UNREAD  s" 1.234 567" UNREAD
   s" 1 23" UNREAD  s" 1 2345" UNREAD  s" 1 234 56" UNREAD
   s" 1234 567" UNREAD  s" 0 123" UNREAD  s" 12 5,3" UNREAD
   s" 1 234'567" UNREAD  s" 1 234.567.890" UNREAD
   s" 1 234.567,8" UNREAD  s" 1,234 567.8" UNREAD
   s\" \xC2\xA01 234" UNREAD  s\" 1\xC2\xA0" UNREAD
   s\" 1\xC2\xA9234" UNREAD  s\" 1\xE2\x80\x98234" UNREAD
   s\" 1\xE2\x80234" UNREAD  s\" 1\xA0234" UNREAD ;

\ The text is the vector's own bytes; another block follows the vector's, so
\ the answer's room moves them.
: OWN-BYTES ( -- )
   BYTES {: v:^ :}
   s" 12 345 678 901,25" v VEC:APPEND  BYTES {: w:^ :}
   s" 12 345 678 901,25" w VEC:APPEND
   v VEC:BYTES v NUMBER:TEXT MATCH option
      none OF false TTRUE ENDOF
      some OF s" 12345678901.25" T$= ENDOF
   ;MATCH
   v VEC:DELETE  w VEC:DELETE ;

: WRITTEN ( -- )
   OWN-BYTES  ONE-COMMA  BOTH-SIGNS  GROUPS  PLAIN  OTHER-TEXTS
   SPACES  APOSTROPHES  MISPLACED  T-LABEL-CLEAR ;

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
   COPIED
   s" 1.50" s" 1.5" true SAME=
   s" -0" s" 0.000" true SAME=
   s" 1.5" s" -1.5" false SAME=
   s" 10" s" 1" false SAME=
   s" 999999999999999999" s" 999999999999999999.0" true SAME=
   s" 1000000000000000000000000000000000000001"
   s" 1000000000000000000000000000000000000002" false SAME=
   s" 123456789012345678901234567890.5"
   s" 123456789012345678901234567890.50" true SAME=
   s" -1.5" -1 SIGN=  s" 0" 0 SIGN=  s" -0" 0 SIGN=  s" 0.000" 0 SIGN=
   s" 2" 1 SIGN=
   s" 1000000000000000000000000000000000000001" 1 SIGN=
   s" -1000000000000000000000000000000000000001" -1 SIGN=
   s" 1.50" s" -1.50" NEGATED=  s" -2" s" 2" NEGATED=  s" 0.00" s" 0.00" NEGATED=
   I64-CASES
   WRITTEN
   s" 1,5" REJECTED  s" 1e" REJECTED  s" ." REJECTED  s" " REJECTED
   s" 1e-16384" REJECTED  s" 1e131072" REJECTED
   REASON=  CAPPED-REASON
   REJECTED-GROWTH
   s" -12.340" s" -12.340" SET=
   MADE  MADE-REJECTED
   s" 0" s" -12.5" s" 0.0" PRODUCT=
   s" -1.5" s" 0.25" s" -0.375" PRODUCT=
   s" -2" s" -3.5" s" 7.0" PRODUCT=
   s" 1.5" s" 0.25" s" 0.375" PRODUCT=
   s" 999999999999999999" s" 999999999999999999"
   s" 999999999999999998000000000000000001" PRODUCT=
   SQUARE
   s" 1" s" 3" 2 s" 0.33" QUOTIENT=
   s" 2" s" 3" 2 s" 0.67" QUOTIENT=
   s" -2" s" 3" 2 s" -0.67" QUOTIENT=
   s" 1" s" 8" 2 s" 0.13" QUOTIENT=
   s" -1" s" -8" 2 s" 0.13" QUOTIENT=
   s" 1" s" -8" 2 s" -0.13" QUOTIENT=
   s" 5" s" 2" 0 s" 3" QUOTIENT=
   s" 0" s" 7" 3 s" 0.000" QUOTIENT=
   s" -1" s" 3" 0 s" 0" QUOTIENT=
   s" 1.5" s" 0.25" 1 s" 6.0" QUOTIENT=
   s" 100" s" 1e-3" 0 s" 100000" QUOTIENT=
   s" 123456789012345678901234567890123456789.5"
   s" -98765432109876543210987.654321" 12
   s" -1249999988609375.000142382812" QUOTIENT=
   \ The estimate is one too large and algorithm D adds the divisor back.
   s" 999999999000000000000000000" s" 999999999000000000000000001" 2
   s" 1.00" QUOTIENT=
   ['] NUMBER:DIV SELF-QUOTIENT
   s" 1" s" 3" 0 s" 1" CEILED-QUOTIENT=
   s" -1" s" 3" 0 s" 0" CEILED-QUOTIENT=
   s" 1" s" -3" 0 s" 0" CEILED-QUOTIENT=
   s" -1" s" -3" 0 s" 1" CEILED-QUOTIENT=
   s" 6" s" 3" 0 s" 2" CEILED-QUOTIENT=
   s" 10" s" 3" 2 s" 3.34" CEILED-QUOTIENT=
   s" -10" s" 3" 2 s" -3.33" CEILED-QUOTIENT=
   s" 1.00000000000000000001" s" 1" 0 s" 2" CEILED-QUOTIENT=
   ['] NUMBER:DIV-CEIL SELF-QUOTIENT
   s" 2.5" 2 s" 2.50" ROUNDED=
   s" 2.345" 2 s" 2.35" ROUNDED=
   s" -2.345" 2 s" -2.35" ROUNDED=
   s" 0.5" 0 s" 1" ROUNDED=
   s" -0.5" 0 s" -1" ROUNDED=
   s" 0.4999" 0 s" 0" ROUNDED=
   s" -0.4999" 0 s" 0" ROUNDED=
   s" 999.995" 2 s" 1000.00" ROUNDED=
   s" 999999999999999999.5" 0 s" 1000000000000000000" ROUNDED=
   s" 1.5" 4 s" 1.5000" ROUNDED=
   s" 2.0001" 0 s" 3" CEILED=
   s" 1.2341" 3 s" 1.235" CEILED=
   s" -1.5" 0 s" -1" CEILED=
   s" -0.4" 0 s" 0" CEILED=
   s" 2.000" 1 s" 2.0" CEILED=
   s" 999.991" 2 s" 1000.00" CEILED=
   \ The nonzero digit sits two limbs below the kept place.
   s" 7.0000000000000000000000000000000000001" 0 s" 8" CEILED=
   s" 43183.000" s" 43183" TRIMMED=
   s" 30516.1200" s" 30516.12" TRIMMED=
   s" 0.000" s" 0" TRIMMED=
   s" -0.000" s" 0" TRIMMED=
   s" -1.50" s" -1.5" TRIMMED=
   s" 1200" s" 1200" TRIMMED=
   s" 0.5" s" 0.5" TRIMMED=
   \ The zeros span two limbs below the last kept digit.
   s" 1234567890123456789.10000000000000000000000000000000000000"
   s" 1234567890123456789.1" TRIMMED=
   TRIMMED-PRODUCT
   -1 ['] NUMBER:ROUND PLACES-REJECTED  16384 ['] NUMBER:ROUND PLACES-REJECTED
   -1 ['] NUMBER:CEIL PLACES-REJECTED  16384 ['] NUMBER:CEIL PLACES-REJECTED
   SCALE-REJECTED  SCALE-ADMITTED  OVERFLOW-REJECTED
   ['] NUMBER:DIV DIVISOR-REJECTED
   -1 ['] NUMBER:DIV DIV-PLACES-REJECTED
   16384 ['] NUMBER:DIV DIV-PLACES-REJECTED
   ['] NUMBER:DIV-CEIL DIVISOR-REJECTED
   -1 ['] NUMBER:DIV-CEIL DIV-PLACES-REJECTED
   16384 ['] NUMBER:DIV-CEIL DIV-PLACES-REJECTED
   OPEN
   s" decimal text" T-LABEL  PROPERTY-RUN [: TEXT-OK? ;] PROP:CHECK TTRUE
   s" decimal sum" T-LABEL  PROPERTY-RUN [: SUM-OK? ;] PROP:CHECK TTRUE
   s" decimal same" T-LABEL  PROPERTY-RUN [: SAME-OK? ;] PROP:CHECK TTRUE
   s" decimal order" T-LABEL  PROPERTY-RUN [: ORDER-OK? ;] PROP:CHECK TTRUE
   s" decimal product" T-LABEL  PROPERTY-RUN [: MUL-OK? ;] PROP:CHECK TTRUE
   s" decimal round" T-LABEL  PROPERTY-RUN [: ROUND-OK? ;] PROP:CHECK TTRUE
   s" decimal quotient" T-LABEL  PROPERTY-RUN [: DIV-OK? ;] PROP:CHECK TTRUE
   s" decimal ceiling quotient" T-LABEL
   PROPERTY-RUN [: CEIL-OK? ;] PROP:CHECK TTRUE
   s" decimal exact" T-LABEL  PROPERTY-RUN [: EXACT-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR
   CLOSE ;

public
: RUN ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW DECODED !
   HEAP:ALLOCATOR NUMBER:NEW X !
   HEAP:ALLOCATOR NUMBER:NEW Y !
   GROWTHLESS BYTE-VIEW [: GRANT ;] [: DENY ;] [: RELEASE ;]
   GROWTHLESS ALLOC:INIT
   CASES
   NUMBER-CASES
   X @ NUMBER:DELETE
   Y @ NUMBER:DELETE
   DECODED @ VEC:DELETE ;
;package

T-RESET
NUMBER-TEST:RUN
T-REPORT
s" number-test: ok" type cr
