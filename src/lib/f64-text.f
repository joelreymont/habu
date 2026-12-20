\ f64-text.f - exact float text computed in integers: PARSE rounds a decimal to
\ the nearest binary64, PARSE-F32 to the nearest binary32, and FORMAT writes a
\ finite binary64's shortest decimal that reads back, FORMAT-F32 a binary32's.
\ The private words take a format as `mant` stored mantissa bits and `width`
\ exponent bits under the sign bit: 52 and 11, or 23 and 8.
\ None reads the locale or the rounding mode or calls anything foreign. Output
\ is copied only after success.
\ STORAGE CLASS. TASK-LOCAL: the work buffers. No conversion yields.

require src/lib/bignum.f
require src/lib/f64-decimal.f
require src/lib/float32.f
require src/lib/ieee754.f
require src/lib/memory.f
require src/lib/string.f
require src/lib/adt/result.f

package F64-TEXT
using MEM

public
\ Always enough for FORMAT and FORMAT-F32: the length of binary64's negative
\ least subnormal.
327 constant MAX-BYTES
\ `trailing`: bytes after a decimal; `nonfinite`: nan, inf, infinity, overflow;
\ `capacity`: output room below 0 or short; `runtime`: never, callers match it.
ENUM fault malformed trailing nonfinite capacity runtime ;ENUM

private
$7FFFFFFFFFFFFFFF constant MAGNITUDE-MASK
$7FF0000000000000 constant EXPONENT-MASK
\ FORMAT's work: its length cell at 112, its text at 128, its number at BIG-AT.
512 constant BIG-AT
39 constant FORMAT-LIMBS
BIG-AT FORMAT-LIMBS BIGNUM:BYTES + constant FORMAT-BYTES

: DIGIT? ( n -- bool ) dup $30 >= swap $39 <= and ;
: DIGITS ( str n -- n ) {: text:str offset:n :}
   offset begin dup text STR:LEN < if text STR:DATA over + c@ DIGIT? else false then while 1+ repeat ;
: SIGN-SKIP ( str n -- n ) {: text:str offset:n :}
   offset text STR:LEN < if text STR:DATA offset + c@ dup $2B = swap $2D = or if offset 1+ exit then then offset ;
: EXPONENT? ( n -- bool ) dup $65 = swap $45 = or ;

\ Zero means complete decimal; one means malformed; two means trailing bytes.
: FRACTION-END ( str n -- n ) {: text:str offset:n :}
   offset text STR:LEN < if text STR:DATA offset + c@ $2E = if
      text offset 1+ DIGITS exit
   then then offset ;

: GRAMMAR ( str -- n ) {: text:str :}
   text STR:LEN 0 <= if 1 exit then
   text 0 SIGN-SKIP {: first:n :}
   text first DIGITS {: integer-end:n :}
   text integer-end FRACTION-END {: end:n :}
   integer-end first = if end integer-end - 1 <= if 1 exit then then
   end text STR:LEN < if text STR:DATA end + c@ EXPONENT? if
      text end 1+ SIGN-SKIP {: exponent-start:n :}
      text exponent-start DIGITS dup exponent-start = if drop 1 exit then
   else end then else end then
   text STR:LEN = if 0 else 2 then ;

: NONFINITE-TEXT? ( str -- bool )
   dup 0 SIGN-SKIP {: offset:n :} dup STR:DATA offset + swap STR:LEN offset - >str
   dup s" nan" STR:=CI if drop true exit then
   dup s" inf" STR:=CI if drop true exit then s" infinity" STR:=CI ;

: POW10 ( n -- n ) 1 swap 0 ?do 10 * loop ;
: PUT-DIGITS ( n ^u8 n -- ) {: value:n out:^ width:n :}
   value width 0 ?do 10 /mod swap $30 + >U8 out width i - 1- + c! loop drop ;

\ floor(value x 2^shift x 10^power) and whether that dropped a fraction.
: SCALED ( n n n ^n -- n bool ) {: value:n shift:n power:n big:^ :}
   value big BIGNUM:SET
   shift 0 > if shift big BIGNUM:SHL then
   power 0 > if power big BIGNUM:MUL-TENS then
   false
   power 0 < if power negate big BIGNUM:DIV-TENS or then
   shift 0 < if shift negate big BIGNUM:SHR or then
   {: lost:bool :} big BIGNUM:CELL lost ;


\ At precision p, of D = floor(value / 10^(18-p)) and D + 1, those inside
\ [least, most], the nearer, ties to even; and whether either was inside.
\ `lost`: value was floored, so at the midpoint the true value lies above it.
: PICK ( n bool n n n -- n bool ) {: value:n lost:bool least:n most:n p:n :}
   18 p - POW10 {: unit:n :}
   value unit / {: d:n :}
   d unit * least >= {: down:bool :}
   d 1+ unit * most <= {: up:bool :}
   down up and if
      d unit * unit 2 / + {: mid:n :}
      value mid = lost 0= and if d d 1 and + true exit then
      d value mid >= if 1+ then true exit
   then
   down if d true exit then
   d 1+ up ;

\ A candidate of p + 1 digits is 10^p: one digit at the next exponent.
: ANSWER ( n n n -- n n n ) {: d:n k:n p:n :}
   d p POW10 = if d 10 / k 1+ p else d k p then ;


\ The shortest decimal in v's rounding interval, by PICK over v and its ends
\ at 18 digits; floor(L x 1292913986 / 2^32) is k or k + 1, L the bit length.
: FIND-DECIMAL ( n n n ^u8 -- n n n ) {: bits:n mant:n width:n work:^ :}
   bits mant rshift 1 width lshift 1- and {: biased:n :}
   bits 1 mant lshift 1- and {: mantissa:n :}
   \ Minus the least subnormal's exponent: 1074 or 149.
   1 width 1- lshift 2 - mant + {: tiny:n :}
   biased 0= if mantissa tiny negate else
      mantissa 1 mant lshift or biased tiny 1+ -
   then {: f:n e:n :}
   mantissa 0= biased 1 > and if 1 else 2 then {: below:n :}
   f 1 and 0= {: even:bool :}
   work BIG-AT + CELL-VIEW {: big :}
   FORMAT-LIMBS big BIGNUM:INIT
   f BIGNUM:CELL-BITS e + 1292913986 * 2000 32 lshift + 32 rshift 2000 - {: guess:n :}
   f 2 lshift {: v:n :}
   v e 2 - 17 guess - big SCALED {: first:n first-cut:bool :}
   first 17 POW10 < if guess 1- else guess then {: k:n :}
   first 17 POW10 < if v e 2 - 17 k - big SCALED else first first-cut then
   {: s:n s-cut:bool :}
   v below - e 2 - 17 k - big SCALED {: low:n low-cut:bool :}
   v 2 + e 2 - 17 k - big SCALED {: high:n high-cut:bool :}
   low-cut even 0= or if low 1+ else low then {: least:n :}
   high-cut even or if high else high 1- then {: most:n :}
   17 1 do
      s s-cut least most i PICK if k i ANSWER unloop exit then drop
   loop
   \ The interval is wider than the 17-digit step, so one candidate is inside.
   s s-cut least most 17 PICK drop k 17 ANSWER ;

: PLAIN! ( ^u8 n n n bool -- n )
   {: out:^ digits:n exponent:n precision:n negative:bool :}
   negative if $2D out c! 1 else 0 then {: prefix:n :}
   out prefix + {: target:^ :}
   exponent 0 < if
      $30 target c! $2E target 1+ c!
      exponent negate 1- 0 ?do $30 target i 2 + + c! loop
      digits target exponent negate 1+ + precision PUT-DIGITS
      prefix exponent negate 1+ + precision + exit
   then
   exponent 1+ precision >= if
      digits target precision PUT-DIGITS
      exponent 1+ precision - 0 ?do $30 target precision i + + c! loop
      prefix exponent 1+ + exit
   then
   exponent 1+ {: before:n :}
   precision before - POW10 {: divisor:n :}
   digits divisor / target before PUT-DIGITS $2E target before + c!
   digits divisor mod target before 1+ + precision before - PUT-DIGITS
   prefix precision 1+ + ;

\ Writes the text of finite bits, zero included, and answers its length.
: FORMAT-LENGTH ( n n n ^u8 -- n ) {: bits:n mant:n width:n work:^ :}
   bits mant width + rshift 1 and 0<> {: negative:bool :}
   bits 1 mant width + lshift 1- and 0= if
      work 128 + 0 0 1 negative PLAIN! exit
   then bits mant width work FIND-DECIMAL {: digits:n exponent:n precision:n :}
   work 128 + digits exponent precision negative PLAIN! ;

: FORMAT-WORK ( n n n ^u8 -- n ^u8 ) {: bits:n mant:n width:n work:^ :}
   bits mant width work FORMAT-LENGTH work 112 + CELL-VIEW ! bits work ;

\ The output is copied out before the scope releases the work buffer.
: FORMAT-COPY ( n n n ^u8 n ^u8 NUM:alloc-byte-len -- result<n,fault> )
   drop {: bits:n mant:n width:n out:^ capacity:n work:^ :}
   bits mant width work FORMAT-WORK 2drop
   work 112 + CELL-VIEW @ {: len:n :}
   len capacity > if F64--TEXT-FAULT:CAPACITY RESULT:ERR exit then
   work 128 + out len BYTE-COPY len RESULT:OK ;


public
\ A shortest round-trip plain decimal, no terminator; equally close shortest
\ decimals resolve to the even digit.
: FORMAT ( r ^u8 n -- result<n,fault> ) {: value:r out:^ capacity:n :}
   value IEEE754:F64>BITS MAGNITUDE-MASK and EXPONENT-MASK < 0= if
      F64--TEXT-FAULT:NONFINITE RESULT:ERR exit
   then
   capacity 0 < if F64--TEXT-FAULT:CAPACITY RESULT:ERR exit then
   value IEEE754:F64>BITS 52 11 out capacity
   FORMAT-BYTES BYTES-ALLOC-LEN [: FORMAT-COPY ;] WITH-BYTES ;

\ As FORMAT, for value rounded to the nearest binary32: the shortest decimal
\ PARSE-F32 reads back to it. A value that rounds to infinity is nonfinite.
: FORMAT-F32 ( r ^u8 n -- result<n,fault> ) {: value:r out:^ capacity:n :}
   value F32:NARROW {: bits:n :}
   bits $7FFFFFFF and $7F800000 < 0= if
      F64--TEXT-FAULT:NONFINITE RESULT:ERR exit
   then
   capacity 0 < if F64--TEXT-FAULT:CAPACITY RESULT:ERR exit then
   bits 23 8 out capacity
   FORMAT-BYTES BYTES-ALLOC-LEN [: FORMAT-COPY ;] WITH-BYTES ;

private
100000000000000000 constant EXPONENT-CAP


\ The exponent after the marker at offset - 1; once its magnitude reaches
\ EXPONENT-CAP it grows no more.
: EXPONENT-VALUE ( str n -- n )
   {: text:str offset:n :}
   text offset SIGN-SKIP {: start:n :}
   0 text STR:LEN start ?do
      dup EXPONENT-CAP < if 10 * text STR:DATA i + c@ $30 - + then
   loop
   start offset > if text STR:DATA offset + c@ $2D = if negate then then ;


\ Of a text GRAMMAR admits: where its digits start and its fraction ends.
: PARTS ( str -- n n ) {: text:str :}
   text 0 SIGN-SKIP {: first:n :}
   first text text first DIGITS FRACTION-END ;


: CONVERT ( str n n n ^u8 NUM:alloc-byte-len -- n )
   drop {: digits:str exponent:n mant:n width:n work:^ :}
   digits exponent work CELL-VIEW mant width F64-DECIMAL:BINARY-BITS ;


\ The pattern nearest a text GRAMMAR admits; the sign joins last.
: READ-DECIMAL ( str n n -- n )
   {: text:str mant:n width:n :}
   text STR:DATA c@ $2D = if 1 mant width + lshift else 0 then {: sign:n :}
   text PARTS {: first:n end:n :}
   end text STR:LEN < if text end 1+ EXPONENT-VALUE else 0 then {: exponent:n :}
   text STR:DATA first + end first - >str exponent mant width
   F64-DECIMAL:WORK-BYTES BYTES-ALLOC-LEN [: CONVERT ;] WITH-BYTES sign or ;


\ READ-DECIMAL's pattern for a text the grammar admits, else its fault.
: READ-BITS ( str n n -- result<n,fault> )
   {: text:str mant:n width:n :}
   text STR:LEN 0 < if F64--TEXT-FAULT:MALFORMED RESULT:ERR exit then
   text NONFINITE-TEXT? if F64--TEXT-FAULT:NONFINITE RESULT:ERR exit then
   text GRAMMAR {: code:n :}
   code 1 = if F64--TEXT-FAULT:MALFORMED RESULT:ERR exit then
   code 2 = if F64--TEXT-FAULT:TRAILING RESULT:ERR exit then
   text mant width READ-DECIMAL RESULT:OK ;


: FINITE-F64 ( n -- result<r,fault> ) {: bits:n :}
   bits MAGNITUDE-MASK and EXPONENT-MASK < 0= if
      F64--TEXT-FAULT:NONFINITE RESULT:ERR exit
   then
   bits IEEE754:BITS>F64 RESULT:OK ;


public
\ The nearest binary64 to a signed decimal/exponent text, ties to even, zero's
\ sign kept; padding, hex, nonfinite values and trailing bytes are rejected.
: PARSE ( str -- result<r,fault> )
   52 11 READ-BITS MATCH result
      ok OF FINITE-F64 ENDOF err OF RESULT:ERR ENDOF
   ;MATCH ;

\ PARSE's text rounded once to the nearest binary32, widened exactly; a
\ magnitude at or past halfway to 2^128 answers infinity, not a fault.
: PARSE-F32 ( str -- result<r,fault> )
   23 8 READ-BITS MATCH result
      ok OF F32:WIDEN RESULT:OK ENDOF err OF RESULT:ERR ENDOF
   ;MATCH ;

;using
;package
