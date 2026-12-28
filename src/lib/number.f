\ number.f - exact decimal numbers (package NUMBER). EXACT and INTEGER
\ convert decimal text to i64 with no float or allocation: EXACT takes single
\ interior underscores, an optional point with a digit on one side (`1.`, `.5`)
\ and an optional signed exponent (`1e1_0`), answering SOME only for an integer
\ value in i64 range; INTEGER takes any interior underscores (`1__2`), no point
\ or exponent. >I64 converts a number to i64, SOME only for an integer in i64
\ range. A number holds a value of any size exactly: a sign, a scale (the
\ decimals after the point) and an unscaled integer in limbs of 18 decimal
\ digits (base 10^18, the largest power of ten a signed cell holds), least
\ significant first, with no high zero limb; zero has no limbs and no sign. ADD,
\ SAME?, COMPARE, MUL, ROUND and DIV follow PostgreSQL numeric's add_var, add_abs,
\ sub_abs, cmp_abs, mul_var, round_var and div_var; CEIL rounds toward
\ positive infinity and DIV-CEIL divides rounding so. MUL multiplies schoolbook
\ in base 10^9, the halves of each limb, so a half-product fits a cell,
\ carrying as it goes. DIV divides by Knuth's algorithm D (TAOCP 4.3.1) in
\ base 10^9 halves and rounds by the remainder: up when twice it is at least
\ the divisor. A one-half divisor needs no short division: its second half
\ reads as 0, so each estimate is exact.
\ TEXT reads a number as a person wrote it, 0,03 or 1.234,50, and answers none
\ for a text that reads two ways or is no number. One point or comma that may
\ group thousands, as in 1.234 and 1,234, reads two ways; so, to be safe, does
\ a comma before three digits after a longer whole part, 1234,567. After a lone
\ 0 either starts decimals. Both marks at once, or one several times, say which
\ groups. A space or an apostrophe only groups, so the mark after one starts
\ decimals: 1 234,567 is 1234.567. A whole part with a needless 0 before it,
\ 007, is an identifier, not a number.
\ ADD shifts the first number's limbs up to the larger scale in place, or a
\ copy's when an operand has the most whole digits, and reads the second
\ shifted; SAME? and COMPARE read the one of smaller scale shifted. SET takes PostgreSQL
\ numeric's limits; ADD, MUL, DIV, ROUND and CEIL keep them, rejecting with
\ E-SCALE or E-OVERFLOW and leaving the first number as it was.
\ STORAGE CLASS. CALLER-OWNED: the caller's allocator holds each number and its
\ limbs; the module keeps no state.

require src/lib/adt/option.f
require src/lib/string.f
require src/lib/error.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/reason.f

package NUMBER
public
-9460 constant E-FIRST
-9469 constant E-LAST
\ Nothing in Habu throws this code; it stays public for programs that do.
-9460 s" a negative length, or a null address with a nonzero length" ERROR:CODE E-SOURCE
-9461 s" a text that is not a decimal number within PostgreSQL numeric's limits"
   ERROR:CODE E-TEXT
-9462 s" a scale outside PostgreSQL numeric's 0 through 16383 decimals"
   ERROR:CODE E-SCALE
-9463 s" a NUMBER:DIV or DIV-CEIL divisor of zero" ERROR:CODE E-DIVISOR
-9464 s" a result past PostgreSQL numeric's 131072 whole digits"
   ERROR:CODE E-OVERFLOW

STRUCTURE number OPAQUE DERIVE addr
   FIELD allocator ^ALLOC:allocator
   FIELD negative bool
   FIELD scale n
   FIELD limbs ^VEC:vector<n>
;STRUCTURE

private

48 constant ZERO
57 constant NINE
43 constant PLUS
45 constant MINUS
46 constant DOT
69 constant EXP-UPPER
95 constant SEP
101 constant EXP-LOWER
-922337203685477580 constant LIMIT-QUOTIENT

: DIGIT? ( n -- bool )
   dup ZERO >= swap NINE <= and ;

: BYTE ( ^u8 n -- n )
   {: a:^ at:n :}
   a at + c@ ;

: AT ( str n -- n )
   {: s:str at:n :}
   at s STR:LEN < if s STR:DATA at BYTE else 0 then ;

\ An invalid separator remains unconsumed.
: DIGITS ( str n bool -- n n n n )
   {: s:str start:n repeat?:bool :}
   start 0 0 0 begin
      {: at:n count:n leading:n trailing:n :}
      s at AT {: ch:n :}
      ch DIGIT? if
         at 1+ count 1+
         ch ZERO = count leading = and if leading 1+ else leading then
         ch ZERO = if trailing 1+ else 0 then
      else
         ch SEP = count 0 > and if
            at 1+ begin
               dup s STR:LEN < repeat? and if s STR:DATA over BYTE SEP = else false then
            while 1+ repeat
            {: pos:n :}
            s pos AT DIGIT? if
               \ The digit is processed on the next turn.
               pos count leading trailing
            else
               at count leading trailing exit
            then
         else
            at count leading trailing exit
         then
      then
   again ;

\ Exponent magnitude is capped beyond any useful decimal shift. A nonzero
\ mantissa spans at most u digits, so values beyond u+19 cannot fit i64.
: EXP-CAP ( n -- n )
   STR:MAX-I64 20 - min 20 + ;

: EXP-MAGNITUDE ( ^u8 n n n -- n )
   {: a:^ start:n end:n cap:n :}
   0 end start ?do
      a i BYTE dup DIGIT? if
         ZERO - {: digit:n :}
         dup cap 10 / > if drop cap else
            dup cap 10 / = digit cap 10 mod > and if drop cap else
               10 * digit +
            then
         then
      else drop then
   loop ;

\ An absent marker has zero exponent. A malformed marker remains unconsumed,
\ so the caller's end-of-input check rejects it.
: EXPONENT ( str n -- n n bool )
   {: s:str start:n :}
   s start AT dup EXP-LOWER = swap EXP-UPPER = or 0= if
      start 0 false exit
   then
   start 1+ {: after-e:n :}
   s after-e AT MINUS = {: negative?:bool :}
   s after-e AT dup MINUS = swap PLUS = or if after-e 1+ else after-e then {: digits-at:n :}
   s digits-at false DIGITS {: end:n count:n leading:n trailing:n :}
   count 0= if start 0 false exit then
   s STR:DATA digits-at end s STR:LEN EXP-CAP EXP-MAGNITUDE {: magnitude:n :}
   end magnitude negative? ;

\ Whether acc * 10 - digit stays in i64 range, last being the largest digit
\ that may follow LIMIT-QUOTIENT.
: FITS? ( n n n -- bool )
   {: acc:n digit:n last:n :}
   acc LIMIT-QUOTIENT < acc LIMIT-QUOTIENT = digit last > and or 0= ;

\ The negative accumulator with the sign: negated unless the flag is true.
: SIGNED ( n bool -- option<i64> )
   0= if 0 swap - then >I64 OPTION:SOME ;

\ The negative accumulator admits i64 minimum without overflow.
: ACCUM ( ^u8 n n n n bool -- option<i64> )
   {: a:^ start:n end:n leading:n wanted:n negative?:bool :}
   negative? if 8 else 7 then {: last:n :}
   0 0 0 end start ?do
      a i BYTE {: ch:n :}
      ch DIGIT? if
         {: seen:n taken:n acc:n :}
         seen leading >= taken wanted < and if
            ch ZERO - {: digit:n :}
            acc digit last FITS? 0= if
               OPTION:NONE unloop exit
            then
            seen 1+ taken 1+ acc 10 * digit -
         else
            seen 1+ taken acc
         then
      then
   loop
   {: seen:n taken:n acc:n :}
   acc wanted taken - 0 ?do
      dup LIMIT-QUOTIENT < if drop OPTION:NONE unloop exit then
      10 *
   loop
   negative? SIGNED ;

\ All zero mantissas are exact regardless of exponent size. For a nonzero
\ mantissa, `base` is the count of whole digits after leading zeros. Compare
\ exponent before adding it, keeping the resulting significant width 1..19.
: VALUE ( ^u8 n n n n n n n bool bool -- option<i64> )
   {: a:^ start:n end:n whole:n total:n leading:n trailing:n magnitude:n exp-negative?:bool negative?:bool :}
   whole leading - {: base:n :}
   exp-negative? if
      base magnitude <= if OPTION:NONE exit then
      base magnitude -
   else
      base 19 > if OPTION:NONE exit then
      magnitude 19 base - > if OPTION:NONE exit then
      base magnitude +
   then {: wanted:n :}
   wanted 0 <= wanted 19 > or if OPTION:NONE exit then
   total leading - wanted - trailing > if OPTION:NONE exit then
   a start end leading wanted negative? ACCUM ;

: CONVERT ( str bool -- option<i64> )
   {: s:str integer?:bool :}
   s STR:LEN 0= if OPTION:NONE exit then
   s STR:DATA 0 BYTE MINUS = {: negative?:bool :}
   s STR:DATA 0 BYTE dup MINUS = swap PLUS = or if 1 else 0 then {: start:n :}
   s start integer? DIGITS {: int-end:n int-count:n int-lead:n int-trail:n :}
   integer? if
      int-count 0= int-end s STR:LEN <> or if OPTION:NONE exit then
      int-count int-lead = if 0 >I64 OPTION:SOME exit then
      s STR:DATA start int-end int-count int-count int-lead int-trail 0 false negative? VALUE exit
   then
   s int-end AT DOT = if
      s int-end 1+ false DIGITS
   else
      int-end 0 0 0
   then {: mant-end:n frac-count:n frac-lead:n frac-trail:n :}
   int-count frac-count + 0= if OPTION:NONE exit then
   s mant-end EXPONENT {: end:n magnitude:n exp-negative?:bool :}
   end s STR:LEN <> if OPTION:NONE exit then
   int-count int-lead = if int-count frac-lead + else int-lead then {: leading:n :}
   frac-count 0= if int-trail else
      frac-count frac-lead = if frac-count int-trail + else frac-trail then
   then {: trailing:n :}
   int-count frac-count + leading = if 0 >I64 OPTION:SOME exit then
   s STR:DATA start mant-end int-count int-count frac-count + leading trailing magnitude exp-negative? negative? VALUE ;

public

: EXACT ( str -- option<i64> )
   false CONVERT ;

: INTEGER ( str -- option<i64> )
   true CONVERT ;

\ PostgreSQL numeric's limits: the digits before and after a number's point.
131072 constant MOST-WHOLE
16383 constant MOST-DECIMALS

private

1000000000000000000 constant BASE
18 constant LIMB-DIGITS

\ Passes either limit by more than the text's length, so every exponent at or
\ past it gets the same answer.
: EXP-MOST ( str -- n )
   STR:LEN MOST-WHOLE + 1+ ;

: POW10 ( n -- n )
   1 swap 0 ?do 10 * loop ;

: NEG? ( ^number -- bool ) NUMBER-NEGATIVE @ ;

: LIMBS ( ^number -- ^VEC:vector<n> ) NUMBER-LIMBS @ ;

: LIMB ( ^VEC:vector<n> n -- n )
   {: v:^ i:n :}
   i 0 <  i v VEC:COUNT >=  or if 0 exit then
   v i VEC:AT @ ;

: TOP ( ^VEC:vector<n> -- n ) dup VEC:COUNT 1- LIMB ;

: TRIM ( ^VEC:vector<n> -- )
   {: v:^ :}
   begin v VEC:COUNT 0 >  v TOP 0=  and while
      v v VEC:COUNT 1- VEC:RESIZE-N
   repeat ;

\ A shift up by n digits: q whole limbs, then r more digits as 10^(18-r)
\ and 10^r.
: SHIFT ( n -- n n n )
   {: d:n :}
   d LIMB-DIGITS /
   LIMB-DIGITS d LIMB-DIGITS mod - POW10
   d LIMB-DIGITS mod POW10 ;

: SHIFT-TO ( ^number n -- n n n )
   swap NUMBER-SCALE @ - SHIFT ;

\ Limb i of the integer shifted as SHIFT says; each part stays below 10^18.
: SHIFTED ( ^VEC:vector<n> n n n n -- n )
   {: v:^ q:n p:n m:n i:n :}
   v i q - LIMB p mod m *
   v i q - 1- LIMB p /  + ;

\ The shifted limb count: count+q, or one more when the top limb's high
\ digits move into a new limb.
: EXTENT ( ^VEC:vector<n> n n n -- n )
   {: v:^ q:n p:n m:n :}
   v VEC:COUNT 0= if 0 exit then
   v VEC:COUNT q + {: k:n :}
   v q p m k SHIFTED 0= if k else k 1+ then ;

\ 1, 0 or -1 as |a| is above, equal to or below |b| shifted.
: CMP-ABS ( ^VEC:vector<n> ^VEC:vector<n> n n n -- n )
   {: a:^ b:^ q:n p:n m:n :}
   a VEC:COUNT  b q p m EXTENT {: ka:n kb:n :}
   ka kb <> if ka kb > if 1 else -1 then exit then
   ka 0= if 0 exit then
   0 ka 1- do
      a i LIMB  b q p m i SHIFTED {: x:n y:n :}
      x y <> if x y > if 1 else -1 then unloop exit then
   -1 +loop 0 ;

\ |a| becomes |a| + |b shifted|; b may be a only at a zero shift.
: ADD-ABS ( ^VEC:vector<n> ^VEC:vector<n> n n n -- )
   {: a:^ b:^ q:n p:n m:n :}
   a VEC:COUNT  b q p m EXTENT  max 1+ {: k:n :}
   a k VEC:ENSURE-N
   0 k 0 ?do
      a i LIMB +  b q p m i SHIFTED +
      dup BASE >= if BASE - 1 else 0 then
      swap a i VEC:AT !
   loop drop
   a TRIM ;

\ |a| becomes |a| - |b shifted|, or |b shifted| - |a| when the flag is true;
\ the minuend is the larger.
: SUB-ABS ( ^VEC:vector<n> ^VEC:vector<n> n n n bool -- )
   {: a:^ b:^ q:n p:n m:n flip:bool :}
   a VEC:COUNT  b q p m EXTENT  max {: k:n :}
   a k VEC:ENSURE-N
   0 k 0 ?do
      a i LIMB  b q p m i SHIFTED  flip if swap then
      - swap -
      dup 0 < if BASE + 1 else 0 then
      swap a i VEC:AT !
   loop drop
   a TRIM ;

\ The scale grows to n; limbs move from the top down, so each reads limbs not
\ yet overwritten.
: RESCALE ( ^number n -- )
   {: x:^ s:n :}
   s x NUMBER-SCALE @ = if exit then
   x LIMBS  x s SHIFT-TO {: v:^ q:n p:n m:n :}
   v q p m EXTENT {: k:n :}
   k 0= if s x NUMBER-SCALE ! exit then
   v k VEC:ENSURE-N
   0 k 1- do v q p m i SHIFTED  v i VEC:AT ! -1 +loop
   s x NUMBER-SCALE ! ;

\ Digit n of the unscaled integer, from the least significant.
: DIGIT ( ^VEC:vector<n> n -- n )
   {: v:^ d:n :}
   v d LIMB-DIGITS / LIMB  d LIMB-DIGITS mod POW10 /  10 mod ;

: DIGIT-COUNT ( ^VEC:vector<n> -- n )
   {: v:^ :}
   v VEC:COUNT 0= if 0 exit then
   v VEC:COUNT 1- LIMB-DIGITS *  v TOP
   begin dup 0<> while 10 /  swap 1+ swap repeat drop ;

: PUT ( u8 ^VEC:vector<u8> -- ) VEC:PUSH c! ;

\ Appends digits n-1 down to the second n.
: DIGITS+ ( ^VEC:vector<n> n n ^VEC:vector<u8> -- )
   {: v:^ hi:n lo:n out:^ :}
   hi lo <= if exit then
   lo hi 1- do v i DIGIT ZERO + >U8  out PUT -1 +loop ;

: QUOTED ( str -- )
   {: s:str :}
   s STR:DATA  s STR:LEN REASON:QUOTE-MOST min >str
   s STR:LEN REASON:QUOTE-MOST >  REASON:QUOTE ;

\ Opens E-TEXT's reason at byte n: the place, the text and `expected `.
: OPENED ( str n -- )
   {: s:str at:n :}
   REASON:OPEN  1 at 1+ REASON:AT
   s QUOTED  s" : " REASON:APPEND
   REASON:EXPECTED ;

\ Rejects the text at byte n, which is not what the string says.
: SYNTAX ( str n str -- )
   {: s:str at:n want:str :}
   s at OPENED  want REASON:APPEND  REASON:FOUND
   at s STR:LEN >= if s" the end" REASON:APPEND else
      s STR:DATA at + 1 >str false REASON:QUOTE
   then
   REASON:FIX
   s" write an optional sign, digits with an optional `.` and an optional exponent, such as `-12.5e-3`"
   REASON:APPEND
   E-TEXT REASON:STOP ;

\ Rejects the text for needing got of the unit, past most; past it by an
\ unknown count when the flag is true. The last string is the fix's verb.
: LIMIT ( str n str n bool str -- )
   {: s:str most:n unit:str got:n capped:bool verb:str :}
   s 0 OPENED
   s" at most " REASON:APPEND  most FMT:INT$ REASON:APPEND
   unit REASON:APPEND
   REASON:FOUND
   capped if s" more than " REASON:APPEND  most else got then FMT:INT$ REASON:APPEND
   REASON:FIX  verb REASON:APPEND  s"  at most " REASON:APPEND
   most FMT:INT$ REASON:APPEND  unit REASON:APPEND
   E-TEXT REASON:STOP ;

\ The end of the digit run from n.
: RUN ( str n -- n )
   {: s:str at:n :}
   at begin s over AT DIGIT? while 1+ repeat ;

\ The mantissa's start after the sign, its whole digits' end, and its
\ decimals' start and end.
: MANTISSA ( str -- n n n n )
   {: s:str :}
   s 0 AT dup MINUS = swap PLUS = or if 1 else 0 then {: start:n :}
   s start RUN {: whole:n :}
   s whole AT DOT = if whole 1+ else whole then {: from:n :}
   s from RUN {: to:n :}
   whole start -  to from -  + 0= if s start s" a digit" SYNTAX then
   start whole from to ;

\ Digits n to n as a number, at most EXP-MOST.
: EXP-VALUE ( str n n -- n )
   {: s:str from:n to:n :}
   s EXP-MOST {: most:n :}
   0 to from ?do 10 *  s i AT ZERO - +  most min loop ;

\ The text's end and the exponent, 0 when no marker is at n.
: EXPONENT-OF ( str n -- n n )
   {: s:str at:n :}
   s at AT dup EXP-LOWER = swap EXP-UPPER = or 0= if at 0 exit then
   s at 1+ AT {: sign:n :}
   sign dup MINUS = swap PLUS = or if at 2 + else at 1+ then {: from:n :}
   s from RUN {: to:n :}
   to from = if s from s" a digit of the exponent" SYNTAX then
   to  s from to EXP-VALUE  sign MINUS = if negate then ;

: ENDING ( n n n n -- str )
   {: whole:n from:n to:n end:n :}
   end to > if s" a digit or the end" exit then
   from whole > if s" a digit, an exponent or the end" exit then
   s" a digit, `.`, an exponent or the end" ;

\ The mantissa's bounds as MANTISSA answers them, and the exponent.
: SHAPE ( str -- n n n n n )
   {: s:str :}
   s MANTISSA {: start:n whole:n from:n to:n :}
   s to EXPONENT-OF {: end:n e:n :}
   end s STR:LEN <> if s end  whole from to end ENDING  SYNTAX then
   start whole from to e ;

\ Zeros before the mantissa's first nonzero digit, the point skipped.
: LEADING ( str n n -- n )
   {: s:str start:n to:n :}
   0 to start ?do
      s i AT {: ch:n :}
      ch DIGIT?  ch ZERO <>  and if unloop exit then
      ch ZERO = if 1+ then
   loop ;

\ The scale and the zeros the exponent appends, from the decimals and the
\ exponent.
: SCALING ( n n -- n n )
   - dup 0 max  swap negate 0 max ;

\ The flag: the exponent reached EXP-MOST.
: CHECK-LIMITS ( str n n n bool -- )
   {: s:str sig:n pad:n scale:n capped:bool :}
   sig 0= if 0 else sig pad + scale - 0 max then {: whole:n :}
   whole MOST-WHOLE > if
      s MOST-WHOLE s"  integer digits" whole capped s" write" LIMIT
   then
   scale MOST-DECIMALS > if
      s MOST-DECIMALS s"  decimals" scale capped s" round to" LIMIT
   then ;

\ Adds the mantissa's digits from n to n into the zeroed limbs, its last digit
\ at position pad; a digit at position len or above is a leading zero, skipped.
: FILL ( ^VEC:vector<n> str n n n n -- )
   {: v:^ s:str start:n to:n pad:n len:n :}
   pad  pad LIMB-DIGITS mod POW10
   start to 1- do
      s i AT {: ch:n :}
      ch DIGIT? if
         {: at:n mult:n :}
         at len < if ch ZERO - mult *  v at LIMB-DIGITS / VEC:AT +! then
         at 1+  mult 10 * dup BASE = if drop 1 then
      then
   -1 +loop 2drop ;

\ n zeroed limbs; a rejected request leaves the limbs as they were.
: CLEAR ( ^VEC:vector<n> n -- )
   {: v:^ k:n :}
   v k VEC:RESIZE-N
   k 0 ?do 0 v i VEC:AT ! loop ;

1000000000 constant HALF-BASE

\ Half n of the integer in base 10^9; an even n is a limb's low half.
: HALF ( ^VEC:vector<n> n -- n )
   {: v:^ i:n :}
   v i 2 / LIMB
   i 2 mod 0= if HALF-BASE mod else HALF-BASE / then ;

\ Halves r gain d times b's halves from half n up; the half above b's top
\ there is still zero.
: MUL-ROW ( ^VEC:vector<n> n ^VEC:vector<n> n -- )
   {: r:^ d:n b:^ at:n :}
   b VEC:COUNT 2 * {: k:n :}
   0 k 0 ?do
      r at i + VEC:AT @ +  b i HALF d * +
      dup HALF-BASE mod  r at i + VEC:AT !
      HALF-BASE /
   loop
   r at k + VEC:AT ! ;

\ Halves r, zero, become the halves of a times b.
: PRODUCT ( ^VEC:vector<n> ^VEC:vector<n> ^VEC:vector<n> -- )
   {: r:^ a:^ b:^ :}
   a VEC:COUNT 2 * 0 ?do
      a i HALF {: d:n :}
      d 0<> if r d b i MUL-ROW then
   loop ;

\ Halves into limbs in place: limb k reads halves 2k and 2k+1, not yet
\ overwritten.
: PACK ( ^VEC:vector<n> -- )
   {: v:^ :}
   v VEC:COUNT 2 / {: k:n :}
   k 0 ?do
      v i 2 * 1+ VEC:AT @ HALF-BASE *
      v i 2 * VEC:AT @ +  v i VEC:AT !
   loop
   v k VEC:RESIZE-N  v TRIM ;

\ The integer shifted down n digits; the dropped digits are lost.
: DROP-DIGITS ( ^VEC:vector<n> n -- )
   {: v:^ d:n :}
   d SHIFT {: q:n p:n m:n :}
   v VEC:COUNT q - 0 max {: k:n :}
   k 0 ?do
      v i q + LIMB m /  v i q + 1+ LIMB m mod p *  +
      v i VEC:AT !
   loop
   v k VEC:RESIZE-N  v TRIM ;

\ The integer plus one; the room for one more limb is reserved.
: INCREMENT ( ^VEC:vector<n> -- )
   {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT @ 1+ {: l:n :}
      l BASE < if l v i VEC:AT ! unloop exit then
      0 v i VEC:AT !
   loop
   1 v VEC:PUSH ! ;

\ Whether any of the integer's last n digits is nonzero.
: ANY-BELOW? ( ^VEC:vector<n> n -- bool )
   {: v:^ d:n :}
   d LIMB-DIGITS / {: q:n :}
   v q LIMB  d LIMB-DIGITS mod POW10 mod
   q 0 ?do v i LIMB or loop  0<> ;

\ Whether each of the integer's digits from n up is nine.
: NINES? ( ^VEC:vector<n> n -- bool )
   {: v:^ d:n :}
   v DIGIT-COUNT begin 1- dup d >= while
      v over DIGIT 9 <> if drop false exit then
   repeat drop true ;

\ Appends `0 through MOST-DECIMALS places`.
: PLACE-RANGE ( -- )
   s" 0 through " REASON:APPEND
   MOST-DECIMALS FMT:INT$ REASON:APPEND  s"  places" REASON:APPEND ;

\ Rejects a place count n outside 0 through MOST-DECIMALS.
: PLACES ( n -- )
   {: n:n :}
   REASON:OPEN  REASON:EXPECTED  PLACE-RANGE
   REASON:FOUND  n FMT:INT$ REASON:APPEND
   REASON:FIX  s" round to " REASON:APPEND  PLACE-RANGE
   E-SCALE REASON:STOP ;

\ Rejects a product of n decimals, past MOST-DECIMALS.
: DECIMALS ( n -- )
   {: n:n :}
   REASON:OPEN  REASON:EXPECTED  s" at most " REASON:APPEND
   MOST-DECIMALS FMT:INT$ REASON:APPEND  s"  decimals" REASON:APPEND
   REASON:FOUND  n FMT:INT$ REASON:APPEND
   REASON:FIX  s" round a factor first" REASON:APPEND
   E-SCALE REASON:STOP ;

\ Rejects a result of n whole digits, past MOST-WHOLE, with the fix.
: WHOLE ( n str -- )
   {: n:n fix:str :}
   REASON:OPEN  REASON:EXPECTED  s" at most " REASON:APPEND
   MOST-WHOLE FMT:INT$ REASON:APPEND  s"  whole digits" REASON:APPEND
   REASON:FOUND  n FMT:INT$ REASON:APPEND
   REASON:FIX  fix REASON:APPEND
   E-OVERFLOW REASON:STOP ;

: OPERAND-FIX ( -- str ) s" divide or scale an operand first" ;

\ The whole digits of an integer of n decimals.
: WHOLE-OF ( ^VEC:vector<n> n -- n )
   swap DIGIT-COUNT swap - 0 max ;

\ Rejects a new vector of n decimals past MOST-WHOLE whole digits, deleting
\ it.
: KEPT ( ^VEC:vector<n> n -- )
   {: v:^ s:n :}
   v s WHOLE-OF {: w:n :}
   w MOST-WHOLE > if v VEC:DELETE  w OPERAND-FIX WHOLE then ;

\ Drops the number's places past n, n below its scale, then adds one unit in
\ the last kept place when up. A unit that would carry past MOST-WHOLE whole
\ digits, every kept digit a nine, is rejected first, leaving the number as it
\ was.
: CUT-TO ( ^number n bool -- )
   {: x:^ n:n up:bool :}
   x LIMBS  x NUMBER-SCALE @ {: v:^ s:n :}
   v s WHOLE-OF {: w:n :}
   up  w MOST-WHOLE >=  and if
      v  s n -  NINES? if w 1+ s" round to more places" WHOLE then
   then
   v  v VEC:COUNT 1+  VEC:RESERVE-N
   v  s n -  DROP-DIGITS
   up if v INCREMENT then
   n x NUMBER-SCALE !
   v VEC:COUNT 0<>  x NEG?  and  x NUMBER-NEGATIVE ! ;

: DIVISOR ( -- )
   REASON:OPEN  REASON:EXPECTED  s" a nonzero divisor" REASON:APPEND
   REASON:FOUND  s" 0" REASON:APPEND
   REASON:FIX  s" test the divisor first" REASON:APPEND
   E-DIVISOR REASON:STOP ;

\ A new vector of the halves of the integer shifted up n digits, one zero
\ half above them, and zero halves up to at least the second n.
: HALVES ( ^ALLOC:allocator ^VEC:vector<n> n n -- ^VEC:vector<n> )
   {: al:^ v:^ d:n least:n :}
   d SHIFT {: q:n p:n m:n :}
   v q p m EXTENT {: k:n :}
   al  k 2 * 1+  least max  [type] n VEC:NEW-N {: h:^ :}
   k 0 ?do
      v q p m i SHIFTED {: l:n :}
      l HALF-BASE mod  h i 2 * VEC:AT !
      l HALF-BASE /  h i 2 * 1+ VEC:AT !
   loop h ;

\ The halves times n, n below HALF-BASE; the product fits them.
: TIMES ( ^VEC:vector<n> n -- )
   {: v:^ d:n :}
   0 v VEC:COUNT 0 ?do
      v i VEC:AT @ d * +
      dup HALF-BASE mod  v i VEC:AT !  HALF-BASE /
   loop drop ;

\ Quotient half j from u's two halves at j+n by v's top half, lowered while
\ v's second half shows it too large; at most one too large after.
: ESTIMATE ( ^VEC:vector<n> ^VEC:vector<n> n n -- n )
   {: u:^ v:^ n:n j:n :}
   u j n + LIMB HALF-BASE *  u j n + 1- LIMB +  v n 1- LIMB
   {: num:n top:n :}
   v n 2 - LIMB  u j n + 2 - LIMB {: next:n low:n :}
   num top /  num top mod
   begin
      2dup {: qh:n rh:n :}
      rh HALF-BASE <
      qh HALF-BASE >=  qh next *  rh HALF-BASE * low +  >  or  and
   while
      swap 1-  swap top +
   repeat drop ;

\ u's halves from j lose qh times v's n halves; true when that went below
\ zero, leaving the difference plus HALF-BASE to the n+1.
: SUBTRACT ( ^VEC:vector<n> ^VEC:vector<n> n n n -- bool )
   {: u:^ v:^ n:n j:n qh:n :}
   0 0 n 1+ 0 ?do
      {: carry:n borrow:n :}
      qh v i LIMB *  carry + {: p:n :}
      u i j + LIMB  p HALF-BASE mod -  borrow -
      dup 0 < if HALF-BASE + 1 else 0 then
      swap u i j + VEC:AT !
      p HALF-BASE /  swap
   loop
   nip 0<> ;

\ u's halves from j gain v's n halves; the carry out of the top is dropped.
: ADD-BACK ( ^VEC:vector<n> ^VEC:vector<n> n n -- )
   {: u:^ v:^ n:n j:n :}
   0 n 1+ 0 ?do
      u i j + LIMB +  v i LIMB +
      dup HALF-BASE mod  u i j + VEC:AT !  HALF-BASE /
   loop drop ;

\ Quotient half j into q; an estimate one too large adds v back.
: STEP ( ^VEC:vector<n> ^VEC:vector<n> ^VEC:vector<n> n n -- )
   {: u:^ v:^ q:^ n:n j:n :}
   u v n j ESTIMATE {: qh:n :}
   u v n j qh SUBTRACT if u v n j ADD-BACK  qh 1- else qh then
   q j VEC:AT ! ;

\ q's halves become u over v, u keeping the remainder in its low halves; u
\ and v are first scaled so v's top half is at least HALF-BASE / 2.
: DIVIDE ( ^VEC:vector<n> ^VEC:vector<n> ^VEC:vector<n> -- )
   {: u:^ v:^ q:^ :}
   v VEC:COUNT {: n:n :}
   HALF-BASE  v n 1- LIMB 1+  / {: d:n :}
   u d TIMES  v d TIMES
   0  u VEC:COUNT n - 1-  do  u v q n i STEP  -1 +loop ;

\ True when twice the remainder, u's low n halves, is at least v; u's low
\ halves are doubled.
: ROUNDS-UP? ( ^VEC:vector<n> ^VEC:vector<n> n -- bool )
   {: u:^ v:^ n:n :}
   0 n 1+ 0 ?do
      u i LIMB 2 * +
      dup HALF-BASE mod  u i VEC:AT !  HALF-BASE /
   loop drop
   0 n do
      u i LIMB  v i LIMB {: a:n b:n :}
      a b <> if a b > unloop exit then
   -1 +loop true ;

: REMAINS? ( ^VEC:vector<n> n -- bool )
   {: u:^ n:n :}
   0 n 0 ?do u i LIMB or loop  0<> ;

\ x becomes the halves u over v to n places, negative when x's and y's signs
\ differ; toward positive infinity when ceil, else half away from zero.
: DIVIDED ( ^number ^number ^VEC:vector<n> ^VEC:vector<n> n bool -- )
   {: x:^ y:^ u:^ v:^ n:n ceil:bool :}
   \ Even, for PACK, and a limb more, so INCREMENT never allocates.
   u VEC:COUNT  v VEC:COUNT -  1+ 2 / 1+ 2 * {: k:n :}
   x NUMBER-ALLOCATOR @  k [type] n VEC:NEW-N {: q:^ :}
   x NEG? bool>n  y NEG? bool>n <> {: differ:bool :}
   u v q DIVIDE
   ceil if differ 0=  u v VEC:COUNT REMAINS?  and
   else u v v VEC:COUNT ROUNDS-UP? then {: up:bool :}
   q PACK  up if q INCREMENT then
   q n KEPT
   differ  q VEC:COUNT 0<>  and {: neg:bool :}
   x LIMBS VEC:DELETE  q x NUMBER-LIMBS !
   n x NUMBER-SCALE !  neg x NUMBER-NEGATIVE ! ;

\ x becomes x shifted up e digits, when e is positive, over the halves v, to
\ n places, rounded as DIVIDED rounds by ceil.
: DIVIDE-BY ( ^number ^number ^VEC:vector<n> n n bool -- )
   {: x:^ y:^ v:^ e:n n:n ceil:bool :}
   v TRIM
   x NUMBER-ALLOCATOR @  x LIMBS  e 0 max  v VEC:COUNT 1+  HALVES
   {: u:^ :}
   [: x y u v n ceil DIVIDED ;] [: u VEC:DELETE ;] finally ;

\ x becomes x over y to n places, rounded as DIVIDED rounds by ceil.
: QUOTIENT ( ^number ^number n bool -- )
   {: x:^ y:^ n:n ceil:bool :}
   n 0 <  n MOST-DECIMALS >  or if n PLACES then
   y LIMBS VEC:COUNT 0= if DIVISOR then
   y NUMBER-SCALE @ n +  x NUMBER-SCALE @ - {: e:n :}
   x NUMBER-ALLOCATOR @  y LIMBS  e negate 0 max  0 HALVES {: v:^ :}
   [: x y v e n ceil DIVIDE-BY ;] [: v VEC:DELETE ;] finally ;

public

: NEW ( ^ALLOC:allocator -- ^number )
   {: al:^ :}
   al [type] number ALLOC:NEW {: x :}
   [: al 0 [type] n VEC:NEW x NUMBER-LIMBS ! ;] catch {: code:n :}
   code 0<> if al x ALLOC:DELETE code throw then
   al x NUMBER-ALLOCATOR !
   x ;

: DELETE ( ^number -- )
   {: x:^ :}
   x LIMBS VEC:DELETE
   x NUMBER-ALLOCATOR @ x ALLOC:DELETE ;

\ A rejected text leaves the number as it was.
: SET ( str ^number -- )
   {: s:str x:^ :}
   s SHAPE {: start:n whole:n from:n to:n e:n :}
   whole start -  to from -  +  s start to LEADING - {: sig:n :}
   to from - e SCALING {: scale:n pad:n :}
   s sig pad scale  e abs s EXP-MOST >=  CHECK-LIMITS
   sig 0= if 0 else sig pad + then {: len:n :}
   x LIMBS  len LIMB-DIGITS 1- +  LIMB-DIGITS /  CLEAR
   x LIMBS s start to pad len FILL
   scale x NUMBER-SCALE !
   s 0 AT MINUS =  sig 0<>  and  x NUMBER-NEGATIVE ! ;

\ A rejected text throws and takes nothing.
: FROM ( str ^ALLOC:allocator -- ^number )
   {: s:str al:^ :}
   al NEW {: x:^ :}
   [: s x SET ;] catch {: code:n :}
   code 0<> if x DELETE code throw then
   x ;

private

\ x becomes x plus y shifted as SHIFT says; x is at the sum's scale.
: ACCUMULATE ( ^number ^number n n n -- )
   {: x:^ y:^ q:n p:n m:n :}
   x LIMBS  y LIMBS {: a:^ b:^ :}
   x NEG? bool>n  y NEG? bool>n  = if a b q p m ADD-ABS exit then
   a b q p m CMP-ABS {: c:n :}
   c 0= if a 0 VEC:RESIZE  false x NUMBER-NEGATIVE ! exit then
   a b q p m  c 0 <  SUB-ABS
   c 0 < if y NEG? x NUMBER-NEGATIVE ! then ;

\ At equal scales y needs no shift and x no rescale.
: SUM ( ^number ^number -- )
   {: x:^ y:^ :}
   x NUMBER-SCALE @  y NUMBER-SCALE @ = if
      x LIMBS  dup VEC:COUNT  y LIMBS VEC:COUNT  max 1+  VEC:RESERVE-N
      x y 0 BASE 1 ACCUMULATE exit
   then
   x NUMBER-SCALE @  y NUMBER-SCALE @  max {: s:n :}
   x LIMBS  x s SHIFT-TO EXTENT  y LIMBS  y s SHIFT-TO EXTENT  max 1+ {: k:n :}
   x LIMBS k VEC:RESERVE-N
   x s RESCALE
   x y  y s SHIFT-TO  ACCUMULATE ;

\ True when the number has MOST-WHOLE whole digits: a sum with it may pass.
\ A limb holds at most 18 digits, so digits are counted only when the limbs
\ could hold MOST-WHOLE whole ones.
: FULL? ( ^number -- bool )
   {: x:^ :}
   x LIMBS  x NUMBER-SCALE @ {: v:^ s:n :}
   v VEC:COUNT LIMB-DIGITS *  s -  MOST-WHOLE < if false exit then
   v s WHOLE-OF  MOST-WHOLE >= ;

public

\ The second number becomes the first's value.
: COPY ( ^number ^number -- )
   {: x:^ c:^ :}
   x LIMBS  c LIMBS {: v:^ w:^ :}
   w  v VEC:COUNT  VEC:RESIZE-N
   v VEC:COUNT 0 ?do v i VEC:AT @  w i VEC:AT ! loop
   x NUMBER-SCALE @ c NUMBER-SCALE !
   x NEG? c NUMBER-NEGATIVE ! ;

private

\ The first number takes the second's value; the second takes its limbs.
: TAKE ( ^number ^number -- )
   {: x:^ c:^ :}
   x LIMBS  c LIMBS x NUMBER-LIMBS !  c NUMBER-LIMBS !
   c NUMBER-SCALE @ x NUMBER-SCALE !
   c NEG? x NUMBER-NEGATIVE ! ;

\ x becomes x plus y, summed in the new number c.
: SUM-IN ( ^number ^number ^number -- )
   {: x:^ y:^ c:^ :}
   x c COPY  c y SUM
   c LIMBS  c NUMBER-SCALE @  WHOLE-OF {: w:n :}
   w MOST-WHOLE > if w OPERAND-FIX WHOLE then
   x c TAKE ;

public

: ADD ( ^number ^number -- )
   {: x:^ y:^ :}
   x FULL?  y FULL?  or 0= if x y SUM exit then
   x NUMBER-ALLOCATOR @ NEW {: c:^ :}
   [: x y c SUM-IN ;] [: c DELETE ;] finally ;

\ The second number may be the first; a rejected product leaves the first as
\ it was.
: MUL ( ^number ^number -- )
   {: x:^ y:^ :}
   x NUMBER-SCALE @  y NUMBER-SCALE @ + {: s:n :}
   s MOST-DECIMALS > if s DECIMALS then
   x LIMBS VEC:COUNT  y LIMBS VEC:COUNT  + 2 * {: k:n :}
   x NUMBER-ALLOCATOR @  k [type] n VEC:NEW-N {: r:^ :}
   r x LIMBS y LIMBS PRODUCT  r PACK  r s KEPT
   x LIMBS VEC:DELETE  r x NUMBER-LIMBS !
   s x NUMBER-SCALE !
   x NEG? bool>n  y NEG? bool>n <>  r VEC:COUNT 0<>  and
   x NUMBER-NEGATIVE ! ;

\ Half away from zero, to exactly n places; a rejected count or growth
\ leaves the number as it was.
: ROUND ( ^number n -- )
   {: x:^ n:n :}
   n 0 <  n MOST-DECIMALS >  or if n PLACES then
   x NUMBER-SCALE @ {: s:n :}
   n s >= if x n RESCALE exit then
   x n  x LIMBS s n - 1- DIGIT 5 >=  CUT-TO ;

\ Toward positive infinity, to exactly n places; a rejected count or growth
\ leaves the number as it was.
: CEIL ( ^number n -- )
   {: x:^ n:n :}
   n 0 <  n MOST-DECIMALS >  or if n PLACES then
   x NUMBER-SCALE @ {: s:n :}
   n s >= if x n RESCALE exit then
   x n  x NEG? 0=  x LIMBS s n - ANY-BELOW?  and  CUT-TO ;

\ The fewest places that keep the value, as PostgreSQL's trim_scale.
: TRIM-SCALE ( ^number -- )
   {: x:^ :}
   x LIMBS  x NUMBER-SCALE @ {: v:^ s:n :}
   0 begin dup s < if v over DIGIT 0= else false then
   while 1+ repeat {: z:n :}
   v z DROP-DIGITS  s z - x NUMBER-SCALE ! ;

\ Half away from zero, to exactly n places; the second number may be the
\ first; a rejected count, divisor or quotient leaves the first as it was.
: DIV ( ^number ^number n -- )  false QUOTIENT ;

\ Toward positive infinity, to exactly n places; the second number may be the
\ first; a rejected count, divisor or quotient leaves the first as it was.
: DIV-CEIL ( ^number ^number n -- )  true QUOTIENT ;

\ -1, 0 or 1 as the first number is below, equal to or above the second.
: COMPARE ( ^number ^number -- n )
   {: x:^ y:^ :}
   x NEG? bool>n  y NEG? bool>n  <> if y NEG? if 1 else -1 then exit then
   x NUMBER-SCALE @  y NUMBER-SCALE @  >=
   if x LIMBS  y LIMBS  y x NUMBER-SCALE @ SHIFT-TO  CMP-ABS
   else y LIMBS  x LIMBS  x y NUMBER-SCALE @ SHIFT-TO  CMP-ABS negate then
   x NEG? if negate then ;

\ -1, 0 or 1 as the number is below, equal to or above zero.
: SIGN ( ^number -- n )
   {: x:^ :}
   x LIMBS VEC:COUNT 0= if 0 exit then
   x NEG? if -1 else 1 then ;

private

\ The digits from n up as an i64, negative when the flag is true.
: WHOLE>I64 ( ^VEC:vector<n> n bool -- option<i64> )
   {: v:^ s:n negative?:bool :}
   negative? if 8 else 7 then {: last:n :}
   v DIGIT-COUNT s - {: k:n :}
   k 19 > if OPTION:NONE exit then
   0 k 0 ?do
      v s k + 1- i - DIGIT {: digit:n :}
      dup digit last FITS? 0= if
         drop OPTION:NONE unloop exit
      then
      10 * digit -
   loop
   negative? SIGNED ;

public

\ The value when it is an integer within i64, else NONE.
: >I64 ( ^number -- option<i64> )
   {: x:^ :}
   x LIMBS  x NUMBER-SCALE @ {: v:^ s:n :}
   v s ANY-BELOW? if OPTION:NONE exit then
   v s x NEG? WHOLE>I64 ;

\ x becomes -x; zero stays unsigned.
: NEGATE ( ^number -- )
   {: x:^ :}
   x LIMBS VEC:COUNT 0<>  x NEG? 0=  and  x NUMBER-NEGATIVE ! ;

: SAME? ( ^number ^number -- bool )  COMPARE 0= ;

\ Never an exponent; SET of the text gives back the value and the scale.
: TEXT+ ( ^number ^VEC:vector<u8> -- )
   {: x:^ out:^ :}
   x LIMBS  x NUMBER-SCALE @ {: v:^ s:n :}
   x NEG? if MINUS out PUT then
   v DIGIT-COUNT {: k:n :}
   k s > if v k s out DIGITS+ else ZERO out PUT then
   s 0= if exit then
   DOT out PUT
   v s 0 out DIGITS+ ;

private

44 constant COMMA
39 constant APOSTROPHE

: MARK? ( n -- bool )  dup DOT =  swap COMMA = or ;

\ The text from byte n, empty past its end.
: REST ( str n -- str )
   {: s:str at:n :}
   s STR:LEN at min {: from:n :}
   s from  s STR:LEN from -  STR:SLICE ;

: UNSIGNED ( str -- str )
   {: s:str :}
   s 0 AT dup MINUS = swap PLUS = or if s 1 REST else s then ;

\ The place of the last point or comma, -1 for none.
: LAST-MARK ( str -- n )
   {: s:str :}
   -1 s STR:LEN 0 ?do s i AT MARK? if drop i then loop ;

\ Whether the one comma, at n, can only start decimals: digits stand after it,
\ and they are not three, or a lone 0 or a grouped whole part stands before it.
: STARTS-DECIMALS? ( str n -- bool )
   {: s:str at:n :}
   s STR:LEN at 1+ - {: after:n :}
   at 0=  after 0= or if false exit then
   after 3 <>  at 1 =  s 0 AT ZERO = and  or  s 0 RUN at <>  or ;

\ The kind and the bytes of the mark at n that may group thousands: a space
\ is U+0020, U+00A0, U+202F or U+2009, an apostrophe U+0027 or U+2019. No
\ mark has 0 bytes.
: GROUP-MARK ( str n -- n n )
   {: s:str at:n :}
   s at AT {: ch:n :}
   ch MARK?  ch STR:SPACE = or  ch APOSTROPHE = or if ch 1 exit then
   s at REST {: rest:str :}
   rest s\" \xC2\xA0" STR:STARTS-WITH? if STR:SPACE 2 exit then
   rest s\" \xE2\x80\xAF" STR:STARTS-WITH? if STR:SPACE 3 exit then
   rest s\" \xE2\x80\x89" STR:STARTS-WITH? if STR:SPACE 3 exit then
   rest s\" \xE2\x80\x99" STR:STARTS-WITH? if APOSTROPHE 3 exit then
   0 0 ;

\ Where the mark of that kind at n and its three digits end, -1 for none.
: GROUP-END ( str n n -- n )
   {: s:str at:n kind:n :}
   s at GROUP-MARK {: mark:n bytes:n :}
   at bytes + {: from:n :}
   s from RUN from - 3 =  bytes 0 > and  mark kind = and
   if from 3 + else -1 then ;

\ One to three digits, the first not 0, then groups of one mark and three.
: GROUPED? ( str -- bool )
   {: s:str :}
   s 0 RUN {: first:n :}
   first 0=  first 3 > or  s 0 AT ZERO = or if false exit then
   s first GROUP-MARK drop {: kind:n :}
   first begin dup s STR:LEN < while
      s swap kind GROUP-END
      dup 0 < if drop false exit then
   repeat drop true ;

\ Where the whole part ends: at the decimal mark, else at the end; -1 when
\ the text reads two ways or a mark that must start decimals has none.
: WHOLE-END ( str -- n )
   {: s:str :}
   s LAST-MARK  s DOT STR:COUNT-CHAR  s COMMA STR:COUNT-CHAR
   {: at:n points:n commas:n :}
   points 1 =  commas 0= and if s GROUPED? if -1 else at then exit then
   points 0=  commas 1 = and if
      s at STARTS-DECIMALS? if at else -1 then exit
   then
   points 0=  commas 0= or if s STR:LEN exit then
   at 1+ s STR:LEN < if at else -1 then ;

: ALL-DIGITS? ( str -- bool )  {: s:str :}  s 0 RUN  s STR:LEN = ;

: READABLE? ( str str -- bool )
   {: whole:str decimals:str :}
   whole STR:LEN decimals STR:LEN + 0= if false exit then
   whole STR:LEN 1 >  whole 0 AT ZERO =  and if false exit then
   whole ALL-DIGITS?  whole GROUPED? or  decimals ALL-DIGITS? and ;

: PLAIN+ ( bool str str ^VEC:vector<u8> -- )
   {: neg:bool whole:str decimals:str out:^ :}
   neg if MINUS out PUT then
   whole STR:LEN 0= if ZERO out PUT then
   whole STR:LEN 0 ?do
      whole i AT dup DIGIT? if >U8 out PUT else drop then
   loop
   decimals STR:LEN 0= if exit then
   DOT out PUT  decimals out VEC:APPEND ;

\ The whole part and the decimals, the whole part ending at n past the sign.
: PARTS ( str n -- str str )
   {: s:str at:n :}
   s UNSIGNED {: digits:str :}
   digits 0 at STR:SLICE  digits at 1+ REST ;

public

\ The plain text, appended, `.` before its decimals; the text read may be the
\ vector's own bytes, though growth moves them and the answer.
: TEXT ( str ^VEC:vector<u8> -- option<str> )
   {: s:str out:^ :}
   s UNSIGNED WHOLE-END {: at:n :}
   at 0 < if OPTION:NONE exit then
   s at PARTS READABLE? 0= if OPTION:NONE exit then
   out VEC:COUNT {: from:n :}
   out  from s STR:LEN + 1+  s STR:DATA  VEC:MAKE-ROOM-N
   s STR:LEN >str {: kept:str :}
   kept 0 AT MINUS =  kept at PARTS  out PLAIN+
   out VEC:BYTES from REST OPTION:SOME ;

;package
