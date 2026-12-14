\ kernel-words.f - WKWORDS, kernel words a Wasm module calls, written in checked
\ Habu over the module's routines (src/arch/wasm/link-routines.f); WKMAP
\ (src/arch/wasm/kernel-map.f) names each by the kernel word it answers for. A
\ Wasm build loads this file ahead of the program (tools/hb-build-core.f).
\ FMA is musl's fma on integers, x*y + z rounded once, as Wasm has no such
\ instruction. Habu rounds to nearest, so the C's directed-rounding and
\ exception-flag code is left out.

require src/arch/wasm/profile.f

package WKWORDS
private

\ A real's bits: a cast, where IEEE754:F64>BITS would be a call the map does
\ not answer.
CAST: F>BITS ( r -- n )
CAST: ZERO>PTR ( n -- ^n )
CAST: >DATA ( n -- ^n )

\ Private, as `data-base` is: only the link names it.
: DATA-START ( -- ^n )
   WPROF:DATA-VA >DATA ;

\ The digits of n read as unsigned: (n >> 1) / 5 is the unsigned n / 10, which
\ a signed division cannot give past MAX-N.
: DIGITS ( n -- )
   {: n:n :}
   n 1 rshift 5 / {: q:n :}
   q 0 <> if q RECURSE then
   n q 10 * - 48 + emit ;

: FRACTION ( n -- )
   {: f:n :}
   100000 begin dup 0 > while
      f over / 10 mod 48 + emit
      10 /
   repeat drop ;

\ The checked bodies below lower to the existing T0 intrinsics. They
\ also give the same primitives callable slots when the engine quotes
\ them instead of inlining them in a compiled definition.
: DROP-CELL ( n -- ) drop ;
: DROP-TWO ( n n -- ) 2drop ;
: DUP-CELL ( n -- n n ) dup ;
: SWAP-CELLS ( n n -- n n ) swap ;
: ROT-CELLS ( n n n -- n n n ) rot ;
: OVER-CELL ( n n -- n n n ) over ;
: EQ-CELL ( n n -- bool ) = ;
: ZERO-CELL ( n -- bool ) 0= ;
: AND-CELL ( n n -- n ) and ;
: XOR-CELL ( n n -- n ) xor ;
: MUL-CELL ( n n -- n ) * ;
: FETCH-CELL ( ^n -- n ) @ ;
: FETCH-BYTE ( ^u8 -- u8 ) c@ ;

public

: PAGE ( -- n ) WPROF:PAGE-BYTES ;

: ADD-STORE ( n ^n -- )
   {: amount:n cell:^ :}
   cell @ amount + cell ! ;

: NIL ( -- ^n ) 0 ZERO>PTR ;

\ Wasm has no SHA-256 instructions, so no block is compressed here.
: SHA-BLOCKS ( ^n ^u8 n -- n ) 2drop drop 0 ;

\ The printers match the engine's (src/habu/rt.f G-PRINT9, G-PRINTU9; habu1.f
\ BFDOT): the text, then a newline. F-DOT prints `nan` for a NaN, unequal to
\ itself, whatever its sign (a NaN's sign is the engine's), and `inf` or `-inf`
\ for an infinity; else the integer part of the magnitude, a point and six
\ fraction digits, both truncated by f>s (saturating, as BFDOT's FCVTZS),
\ behind a `-` when bit 63 is set.
: NEWLINE ( -- )
   10 emit ;

: BLANK ( -- )
   32 emit ;

: TYPE-BYTES ( str -- )
   {: s:str :}
   s STR:LEN 0 ?do  s STR:DATA i + c@ emit  loop ;

: U-DOT ( n -- )
   DIGITS NEWLINE ;

\ MIN-N negates to itself, which DIGITS reads as its magnitude, 2^63.
: DOT ( n -- )
   {: n:n :}
   n 0 < if  45 emit  0 n - DIGITS  else  n DIGITS  then
   NEWLINE ;

\ `.s` prints every stack cell as `.` does, the deepest first, and keeps them.
: DOT-S ( -- )
   depth 0 ?do  WPROF:STACK-END i 1 + CELL * - >DATA @ DOT  loop ;

: F-DOT ( r -- )
   {: x:r :}
   x x f= 0= if  110 emit  97 emit  110 emit  NEWLINE exit  then
   x F>BITS 0 < if  45 emit  then
   x fabs {: a:r :}
   a F>BITS $7FF0000000000000 = if  105 emit  110 emit  102 emit  NEWLINE exit  then
   a f>s {: i:n :}
   a i s>f f-  1000000 s>f f*  f>s {: f:n :}
   i DIGITS  46 emit  f FRACTION  NEWLINE ;

: F-DROP ( r -- )
   drop ;

: F-DUP ( r -- r r )
   dup ;

: NEG ( n -- n )
   0 swap - ;

: ABSOLUTE ( n -- n )
   {: n:n :}
   n 0 < if 0 n - else n then ;

: MINIMUM ( n n -- n )
   {: a:n b:n :}
   a b < if a else b then ;

: MAXIMUM ( n n -- n )
   {: a:n b:n :}
   a b > if a else b then ;

: DIVREM ( n n -- n n )
   {: a:n b:n :}
   a b mod  a b / ;

: ZERO-NEG? ( n -- bool )
   0 < ;

: NONZERO? ( n -- bool )
   0 <> ;

: YES ( -- bool )
   0 0 = ;

: NO ( -- bool )
   0 0 <> ;

private

\ fma.c: Copyright (c) 2005-2020 Rich Felker, et al.
\
\ Permission is hereby granted, free of charge, to any person obtaining a copy
\ of this software and associated documentation files (the "Software"), to deal
\ in the Software without restriction, including without limitation the rights
\ to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
\ copies of the Software, and to permit persons to whom the Software is
\ furnished to do so, subject to the following conditions:
\
\ The above copyright notice and this permission notice shall be included in
\ all copies or substantial portions of the Software.
\
\ THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
\ IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
\ FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
\ AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
\ LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
\ OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
\ SOFTWARE.

CAST: BITS>F ( n -- r )

$8000000000000000 constant TOP-BIT
$FFFFFFFF constant LOW-HALF
$10000000000000 constant HIDDEN-BIT

: UNSIGNED< ( n n -- bool ) TOP-BIT xor swap TOP-BIT xor swap < ;

\ a + b and the carry out of the cell, 0 or 1.
: CARRY-ADD ( n n -- n n ) {: a:n b:n :}
   a b + dup a UNSIGNED< bool>n negate ;

\ The 128-bit product of two unsigned cells, low cell first, summed from
\ products of 32-bit halves.
: WIDE-MUL ( n n -- n n ) {: x:n y:n :}
   x LOW-HALF and {: xl:n :}  x 32 rshift {: xh:n :}
   y LOW-HALF and {: yl:n :}  y 32 rshift {: yh:n :}
   xl yl * {: ll:n :}  xl yh * {: lh:n :}  xh yl * {: hl:n :}
   ll 32 rshift  lh LOW-HALF and +  hl LOW-HALF and + {: mid:n :}
   mid 32 lshift  ll LOW-HALF and or
   xh yh *  lh 32 rshift +  hl 32 rshift +  mid 32 rshift + ;

\ c plus k, and v shifted up k bits, when v's top k bits are clear.
: ZERO-STEP ( n n n -- n n ) {: c:n v:n k:n :}
   v 64 k - rshift 0= if c k +  v k lshift exit then
   c v ;

\ The leading zero bits of a nonzero cell.
: LEAD-ZEROS ( n -- n )
   0 swap  32 ZERO-STEP 16 ZERO-STEP 8 ZERO-STEP
   4 ZERO-STEP 2 ZERO-STEP 1 ZERO-STEP drop ;

\ v shifted right by k, 0 <= k <= 64; rshift takes k below 64.
: SHIFT-RIGHT ( n n -- n ) {: v:n k:n :}
   k 64 = if 0 exit then v k rshift ;

\ 2^k for -1074 <= k <= 1023, exact: the subnormal ones are a shifted bit.
: POW2 ( n -- r ) {: k:n :}
   k -1022 < if 1 k 1074 + lshift BITS>F exit then
   k 1023 + 52 lshift BITS>F ;

\ x times 2^n in steps of 2^1023 and 2^-1022: a step is exact while its result
\ is normal, so only the last rounds; one past the greatest double is infinity.
: SCALE ( r n -- r ) {: x:r n:n :}
   n 1023 > if x 1023 POW2 f* n 1023 - recurse exit then
   n -1074 < if x -1022 POW2 f* n 1022 + recurse exit then
   x n POW2 f* ;

\ musl's normalize: ( mantissa exponent sign ), top ten bits and last bit
\ clear; a zero's exponent is above ZERO-INF-NAN, an infinity's or NaN's is it.
971 constant ZERO-INF-NAN

: SCALED-BITS ( r -- n n )
   $43E0000000000000 BITS>F f* F>BITS {: ix:n :}
   ix 52 rshift $7FF and {: e:n :}
   ix  e 0<> if e 63 - else $800 then ;

: FMA-SPLIT ( r -- n n n ) {: x:r :}
   x F>BITS {: ix:n :}
   ix 52 rshift $7FF and {: e0:n :}
   e0 0<> if ix e0 else x SCALED-BITS then {: jx:n e:n :}
   jx HIDDEN-BIT 1- and HIDDEN-BIT or 1 lshift
   e 1076 -  ix 63 rshift ;

\ v shifted right k bits, 0 < k < 64, with a sticky last bit.
: STICKY-RIGHT ( n n -- n ) {: v:n k:n :}
   v k rshift  v 64 k - lshift 0<> bool>n negate or ;

\ For z's exponent ez above the product's by d: ( rhi rlo zhi zlo e ).
: ALIGN-UP ( n n n n n -- n n n n n )
   {: rhi:n rlo:n mz:n ez:n d:n :}
   d 64 < if rhi rlo  mz 64 d - rshift  mz d lshift  ez d - exit then
   d 64 - {: k:n :}
   k 0= if rhi rlo mz 0 ez 64 - exit then
   k 64 < if
      rhi k rshift  rhi 64 k - lshift rlo k STICKY-RIGHT or
      mz 0 ez 64 - exit
   then
   0 1 mz 0 ez 64 - ;

\ The product (rhi rlo) of exponent ep and z's mantissa mz of exponent ez
\ on one exponent e: ( rhi rlo zhi zlo e ).
: FMA-ALIGN ( n n n n n -- n n n n n )
   {: rhi:n rlo:n mz:n ez:n ep:n :}
   ez ep - {: d:n :}
   d 0 > if rhi rlo mz ez d ALIGN-UP exit then
   d negate {: k:n :}
   k 0= if rhi rlo 0 mz ep exit then
   k 64 < if rhi rlo 0 mz k STICKY-RIGHT ep exit then
   rhi rlo 0 1 ep ;

: FMA-SUM ( n n n n -- n n n ) {: rhi:n rlo:n zhi:n zlo:n :}
   rlo zlo CARRY-ADD {: lo:n c:n :}
   rhi zhi + c +  lo  0 ;

\ (rhi rlo) - (zhi zlo), negated when negative: ( hi lo negated ).
: FMA-SUB ( n n n n -- n n n ) {: rhi:n rlo:n zhi:n zlo:n :}
   rlo zlo - {: lo:n :}
   rhi zhi -  rlo lo UNSIGNED< bool>n negate - {: hi:n :}
   hi 0< 0= if hi lo 0 exit then
   hi negate  lo 0<> bool>n negate -  lo negate  1 ;

\ The top 63 bits of (hi lo), the last one sticky, and the shift d.
: HIGH-TOP ( n n -- n n ) {: hi:n lo:n :}
   hi LEAD-ZEROS 1- {: d:n :}
   hi d lshift  lo 64 d - SHIFT-RIGHT or
   lo d lshift 0<> bool>n negate or  d ;

: LOW-TOP ( n -- n n ) {: lo:n :}
   lo LEAD-ZEROS 1- {: d:n :}
   d 0< if lo 1 rshift lo 1 and or d exit then
   lo d lshift d ;

\ e = -1085: a top that rounds to 2^63 is the least normal; any other
\ rounds once in SCALE, with a top bit added for the conversion.
: EDGE-RESULT ( n n n -- r ) {: top:n e:n s:n :}
   s 0<> if -1.0 else 1.0 then {: sf:r :}
   top s>f sf f* {: r:r :}
   $43E0000000000000 BITS>F sf f* {: c:r :}
   r c f= if -1022 POW2 sf f* exit then
   top 53 lshift 0= if r e SCALE exit then
   top 1 rshift  top 1 and or  1 62 lshift or  s>f sf f*
   2.0 f* c f-  e SCALE ;

\ The signed top times 2^(e0 - d). Below 2^-1022 the conversion keeps 53
\ bits, the last one sticky, so that only the scaling rounds.
: FMA-RESULT ( n n n n -- r ) {: top:n d:n e0:n s:n :}
   e0 d - {: e:n :}
   e -1084 < 0= if top s 0<> if negate then s>f e SCALE exit then
   e -1085 = if top e s EDGE-RESULT exit then
   top 10 STICKY-RIGHT 10 lshift  s 0<> if negate then
   s>f e SCALE ;

public

: FMA ( r r r -- r ) {: x:r y:r z:r :}
   x FMA-SPLIT {: mx:n ex:n sx:n :}
   y FMA-SPLIT {: my:n ey:n sy:n :}
   z FMA-SPLIT {: mz:n ez:n sz:n :}
   ex ZERO-INF-NAN >= ey ZERO-INF-NAN >= or if x y f* z f+ exit then
   ez ZERO-INF-NAN > if x y f* exit then
   ez ZERO-INF-NAN = if z exit then
   mx my WIDE-MUL swap  mz ez ex ey + FMA-ALIGN
   {: rhi:n rlo:n zhi:n zlo:n e:n :}
   sx sy xor {: s:n :}
   rhi rlo zhi zlo  s sz = if FMA-SUM else FMA-SUB then
   {: hi:n lo:n flip:n :}
   s flip xor {: neg:n :}
   hi 0<> if hi lo HIGH-TOP e 64 + neg FMA-RESULT exit then
   lo 0= if x y f* z f+ exit then
   lo LOW-TOP e neg FMA-RESULT ;

;package
