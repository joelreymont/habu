\ fmt.f - checked number formatting, package FMT: appenders into src/lib/string.f's
\ SB and direct printers. Integers render through a private buffer, so FMT:.U,
\ FMT:.INT and FMT:INT$ leave SB alone; FMT:F.N has no bounded width and resets
\ SB. Every appender is fail-closed on its domain (E-FMT-DOMAIN).
\ STORAGE CLASS. TASK-LOCAL: the render buffer and scratch cells live in the
\ FMT-ABI band of the per-task DATA region; SB is task-local too.

require src/lib/string.f
require src/lib/ieee754.f

package FMT
EXPORT BOOT:data-base

48 constant FMT-ZERO
65 constant FMT-A
46 constant FMT-DOT

\ The FMT-ABI band is declared in src/habu/layout.f beside STRING-ABI and
\ asserted there against every other DATA claim. It is a declared band and not
\ TASK:+USERS slots because src/habu/habu2.f requires this module for number text:
\ a `require src/lib/task.f` here would pull pthread, mmap and the FFI staging
\ tables into the base image for 52 bytes of scratch. A region is a fresh zeroed
\ mapping, so a new task's cells start at zero.
: FMT-IX ( -- ^n )
   data-base FMT-ABI:IX-OFF + ;

: FMT-FR ( -- ^n )
   data-base FMT-ABI:FR-OFF + ;

\ The widest text is a sign byte and STR:I64-DIGITS decimal digits, or the
\ octal digits of the largest cell, so the renderers need no capacity check.
21 constant OCT-CELL-DIGITS
STR:I64-DIGITS 1+ OCT-CELL-DIGITS max constant FMT-NUM-CAP
\ src/habu/layout.f is loaded before src/lib/string.f and cannot see
\ STR:I64-DIGITS, so FMT-ABI:NUM-BUF-BYTES states the width there and this
\ executes the agreement once at load. A narrower band would let the renderer
\ overrun the band's top into STRING-ABI; a wider one would reserve bytes no
\ renderer uses.
: BAND-AGREE ( -- )
   FMT-NUM-CAP FMT-ABI:NUM-BUF-BYTES <> if E-FMT-BAND throw then ;
BAND-AGREE

: FMT-NUM-BUF ( -- ^u8 )
   data-base FMT-ABI:NUM-BUF-OFF + BYTE-VIEW ;

: FMT-NUM-U ( -- ^n )
   data-base FMT-ABI:NUM-U-OFF + ;

: NUM-C+ ( n -- )
   >U8 FMT-NUM-BUF FMT-NUM-U @ + c!
   FMT-NUM-U @ 1+ FMT-NUM-U ! ;

: NUM$ ( -- str )
   FMT-NUM-BUF FMT-NUM-U @ >str ;

: DIGITS>NUM ( n -- )                      \ nonnegative magnitude, most significant digit first
   dup 10 < if FMT-ZERO + NUM-C+ exit then
   dup 10 / RECURSE  10 mod FMT-ZERO + NUM-C+ ;

: U>NUM ( n -- )                           \ unsigned; negative -> E-FMT-DOMAIN before any byte lands
   dup 0 < if E-FMT-DOMAIN throw then
   0 FMT-NUM-U !  DIGITS>NUM ;

\ Exactly `width` decimal digits, zero-padded; a value of more digits or below
\ zero is E-FMT-DOMAIN before any byte lands.
: PAD>NUM ( n n -- )
   {: value:n width:n :}
   width FMT-NUM-CAP > if E-FMT-DOMAIN throw then
   value 0 < if E-FMT-DOMAIN throw then
   1 value begin dup 10 >= while 10 / swap 1+ swap repeat drop {: k:n :}
   k width > if E-FMT-DOMAIN throw then
   0 FMT-NUM-U !
   width k - 0 ?do FMT-ZERO NUM-C+ loop
   value DIGITS>NUM ;

: HEX-C+ ( n -- )
   dup 10 < if FMT-ZERO + else 10 - FMT-A + then NUM-C+ ;

: HEX-DIGITS>NUM ( n -- )
   dup 16 < if HEX-C+ exit then
   dup 16 / RECURSE  16 mod HEX-C+ ;

: HEX>NUM ( n -- )
   dup 0 < if E-FMT-DOMAIN throw then
   0 FMT-NUM-U !  HEX-DIGITS>NUM ;

\ Exactly `width` digits of the value's bit pattern, most significant first;
\ a 64-bit cell holds 16 digits of 4 bits. Below full width the value must
\ fit: the bits above the digits must be zero, which also rejects every
\ negative value.
: HEX-WIDTH>NUM ( n n -- )
   {: value:n width:n :}
   width 1 < width 16 > or if E-FMT-DOMAIN throw then
   width 16 < if
      value width 4 * rshift 0<> if E-FMT-DOMAIN throw then
   then
   0 FMT-NUM-U !
   width begin dup 0 > while
      1- value over 4 * rshift 15 and HEX-C+
   repeat drop ;

\ Exactly `width` octal digits, most significant first. The bits above the
\ digits must be zero, which also rejects every negative value.
: OCT-WIDTH>NUM ( n n -- )
   {: value:n width:n :}
   width 1 < width OCT-CELL-DIGITS > or if E-FMT-DOMAIN throw then
   value width 3 * rshift 0<> if E-FMT-DOMAIN throw then
   0 FMT-NUM-U !
   width begin dup 0 > while
      1- value over 3 * rshift 7 and FMT-ZERO + NUM-C+
   repeat drop ;

: INT>NUM ( n -- )                         \ signed (STR:MIN-I64 has no positive magnitude)
   0 FMT-NUM-U !
   dup STR:MIN-I64 = if
      drop STR:MINUS NUM-C+
      STR:MIN-I64$ FMT-NUM-BUF FMT-NUM-U @ + STR:I64-DIGITS BYTE-COPY
      FMT-NUM-U @ STR:I64-DIGITS + FMT-NUM-U ! exit
   then
   dup 0 < if STR:MINUS NUM-C+ negate then DIGITS>NUM ;

public

: SB-U ( n -- )                            \ unsigned int, no separators; negative -> E-FMT-DOMAIN
   U>NUM NUM$ SB-APPEND ;
: SB-HEX ( n -- )                          \ uppercase, no prefix; negative -> E-FMT-DOMAIN
   HEX>NUM NUM$ SB-APPEND ;
: SB-HEX-WIDTH ( n n -- )                  \ value width: exactly width uppercase digits, zero-padded
   HEX-WIDTH>NUM NUM$ SB-APPEND ;
: SB-INT ( n -- )
   INT>NUM NUM$ SB-APPEND ;

\ Interpret value as value / 10^places, places 0 through 18. Trailing
\ fractional zeros and a bare point are trimmed, and the zero before a fraction
\ below one is kept: 5500 3 is 5.5, -1 3 is -0.001. The integer renderer
\ supplies all digits, including STR:MIN-I64, without taking a magnitude that
\ could overflow; the point and fraction append separately so FMT-NUM-CAP
\ stays unchanged.
: SB-SCALED ( n n -- )
   {: value:n places:n :}
   places 0 < places 18 > or if E-FMT-DOMAIN throw then
   value INT>NUM
   places 0= if NUM$ SB-APPEND exit then
   value 0= if FMT-ZERO SB-APPEND-C exit then

   NUM$ {: num:str :}
   value 0 < if 1 else 0 then {: sign:n :}
   num STR:DATA sign + {: p:^ :}
   num STR:LEN sign - {: digits:n :}
   0 FMT-IX !
   begin
      FMT-IX @ places < FMT-IX @ digits < and
      if p digits 1- + FMT-IX @ - c@ FMT-ZERO = else false then
   while
      1 FMT-IX +!
   repeat

   sign 0<> if STR:MINUS SB-APPEND-C then
   digits places > if
      p digits places - >str SB-APPEND
   else
      FMT-ZERO SB-APPEND-C
   then
   places FMT-IX @ - {: frac:n :}
   frac 0= if exit then
   FMT-DOT SB-APPEND-C
   digits places < if
      places digits - 0 ?do FMT-ZERO SB-APPEND-C loop
      p digits FMT-IX @ - >str SB-APPEND
   else
      p digits places - + frac >str SB-APPEND
   then ;

\ A double's exact value m*2^e as a decimal coefficient in base-10^9 limbs. A
\ limb stays below 5*10^9 while it multiplies, so cell arithmetic is exact.
private
$FFFFFFFFFFFFF constant SCI-FRAC-MASK
$10000000000000 constant SCI-HIDDEN-BIT
$7FF0000000000000 constant SCI-EXP-MASK
$7FFFFFFFFFFFFFFF constant SCI-MAG-MASK
1000000000 constant SCI-BASE

: SCI-LIMB ( n -- ^n )
   data-base FMT-ABI:SCI-LIMBS-OFF + swap cells + ;

: SCI-PARTS ( n -- n n )
   {: bits:n :}
   bits 52 rshift 2047 and {: field:n :}
   bits SCI-FRAC-MASK and {: fraction:n :}
   field 0= if fraction -1074 exit then
   fraction SCI-HIDDEN-BIT or  field 1075 - ;

: SCI-INIT ( n -- )
   {: mantissa:n :}
   mantissa SCI-BASE mod 0 SCI-LIMB !
   mantissa SCI-BASE / 1 SCI-LIMB !
   1 SCI-LIMB @ 0= if 1 else 2 then FMT-IX ! ;

: SCI-MUL ( n -- )
   {: factor:n :}
   0 FMT-FR !
   FMT-IX @ 0 ?do
      i SCI-LIMB @ factor * FMT-FR @ + {: product:n :}
      product SCI-BASE mod i SCI-LIMB !
      product SCI-BASE / FMT-FR !
   loop
   FMT-FR @ 0 > if
      FMT-FR @ FMT-IX @ SCI-LIMB !
      FMT-IX @ 1+ FMT-IX !
   then ;

: SCI-DIGITS ( n -- n )
   0 swap
   begin dup 0 > while
      10 / swap 1+ swap
   repeat drop ;

\ Fill the limbs with the coefficient of bits, a finite nonnegative binary64,
\ and answer its decimal places: the value is the coefficient * 10^-places.
: SCI-DECIMAL ( n -- n )
   {: bits:n :}
   bits SCI-PARTS {: mantissa:n exponent:n :}
   mantissa SCI-INIT
   exponent 0 >= if
      exponent 0 ?do 2 SCI-MUL loop
      0
   else
      exponent negate 0 ?do 5 SCI-MUL loop
      exponent negate
   then ;

: POW10 ( n -- n )
   1 swap 0 ?do 10 * loop ;

\ The decimal digit at position p of the coefficient, 0 the units digit; zero
\ outside the limbs.
: DIGIT@ ( n -- n )
   {: p:n :}
   p 0 < if 0 exit then
   p 9 / FMT-IX @ >= if 0 exit then
   p 9 / SCI-LIMB @  p 9 mod POW10 /  10 mod ;

: DIGIT-COUNT ( -- n )
   FMT-IX @
   begin dup 0 > if dup 1- SCI-LIMB @ 0= else false then while 1- repeat
   {: top:n :}
   top 0= if 0 exit then
   top 1- 9 *  top 1- SCI-LIMB @ SCI-DIGITS + ;

: BELOW? ( n -- bool )
   {: p:n :}
   p 9 / FMT-IX @ min {: q:n :}
   false q 0 ?do i SCI-LIMB @ 0<> or loop
   q FMT-IX @ < if q SCI-LIMB @ p 9 mod POW10 mod 0<> or then ;

: TRUNCATE ( n -- )
   {: p:n :}
   p 9 / FMT-IX @ min {: q:n :}
   q 0 ?do 0 i SCI-LIMB ! loop
   q FMT-IX @ < if
      q SCI-LIMB @ dup p 9 mod POW10 mod - q SCI-LIMB !
   then ;

\ Add n into limb idx and carry upward; idx is at most the limb count, so a
\ carry adds at most one limb.
: LIMB+ ( n n -- )
   {: add:n idx:n :}
   idx FMT-IX @ = if 0 idx SCI-LIMB !  idx 1+ FMT-IX ! then
   idx SCI-LIMB @ add + {: sum:n :}
   sum SCI-BASE mod idx SCI-LIMB !
   sum SCI-BASE >= if sum SCI-BASE / idx 1+ RECURSE then ;

\ Round the coefficient to a multiple of 10^p, an exact tie to the even digit.
: ROUND-LIMBS ( n -- )
   {: p:n :}
   p 0 > if
      p 1- DIGIT@ {: d:n :}
      d 5 = if p 1- BELOW? p DIGIT@ 1 and 0<> or else d 5 > then {: up:bool :}
      p TRUNCATE
      up if p 9 mod POW10 p 9 / LIMB+ then
   then ;

\ Append count digits of the coefficient, from position p downward.
: DIGITS+ ( n n -- )
   {: p:n count:n :}
   count 0 ?do p i - DIGIT@ FMT-ZERO + SB-APPEND-C loop ;

public

\ r's exact value rounded to n places, an exact tie to the even digit, signed
\ by its sign bit. n below zero, a NaN or an infinity is E-FMT-DOMAIN.
: SB-FIX ( r n -- )
   {: k:n :}
   dup IEEE754:F64>BITS {: bits:n :}
   drop
   k 0 < bits SCI-EXP-MASK and SCI-EXP-MASK = or if E-FMT-DOMAIN throw then
   bits 0 < if STR:MINUS SB-APPEND-C then
   bits SCI-MAG-MASK and SCI-DECIMAL {: shift:n :}
   shift k - ROUND-LIMBS
   DIGIT-COUNT shift - {: whole:n :}
   whole 0 > if shift whole + 1- whole DIGITS+ else FMT-ZERO SB-APPEND-C then
   k 0 > if FMT-DOT SB-APPEND-C  shift 1- k DIGITS+ then ;

\ n+1 significant digits of r's exact value, an exact tie to the even digit;
\ zero's exponent is 0. n below zero, a NaN or an infinity is E-FMT-DOMAIN.
: SB-SCI ( r n -- )
   {: k:n :}
   dup IEEE754:F64>BITS {: bits:n :}
   drop
   k 0 < bits SCI-EXP-MASK and SCI-EXP-MASK = or if E-FMT-DOMAIN throw then
   bits 0 < if STR:MINUS SB-APPEND-C then
   bits SCI-MAG-MASK and 0= if 0.0 k SB-FIX  s" e0" SB-APPEND exit then
   bits SCI-MAG-MASK and SCI-DECIMAL {: shift:n :}
   DIGIT-COUNT k 1+ - ROUND-LIMBS
   DIGIT-COUNT 1- {: lead:n :}
   lead 1 DIGITS+
   k 0 > if FMT-DOT SB-APPEND-C  lead 1- k DIGITS+ then
   [char] e SB-APPEND-C
   lead shift - SB-INT ;

: .U ( n -- )     U>NUM   NUM$ type ;          \ unsigned, no trailing space, SB untouched
: .INT ( n -- )   INT>NUM NUM$ type ;          \ signed, no trailing space, SB untouched
: INT$ ( n -- str )   INT>NUM NUM$ ;      \ signed, SB untouched; valid until FMT's next render
: BOOL$ ( bool -- str )   if s" true" else s" false" then ;
\ Value then width; SB untouched, valid until FMT's next render.
: OCT-WIDTH$ ( n n -- str )   OCT-WIDTH>NUM NUM$ ;
\ Value then width: exactly width upper-case digits; SB untouched, valid until
\ FMT's next render.
: HEX-WIDTH$ ( n n -- str )   HEX-WIDTH>NUM NUM$ ;
\ Value then width; SB untouched, valid until FMT's next render.
: PAD$ ( n n -- str )   PAD>NUM NUM$ ;
: F.N ( r n -- )  SB-RESET SB-FIX SB$ type ;   \ unbounded width: assembled in the shared builder

;package
