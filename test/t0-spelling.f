\ t0-spelling.f - tier 0's binary operators in their four
\ spellings, package T0-SPELLING: both operands in locals,
\ the top one a literal, the second one a literal, and both
\ literals, which tier 0 folds. TABLE holds each operator's
\ spelling, its answer by src/habu/prim-ref.f and whether it
\ answers a flag. OPERANDS draws the operands an emitter
\ treats apart for an operator, DRAW the operator too; WANT
\ answers it by PRIM-REF; DEF$ writes one spelling as a
\ definition, T0-SPELLING-k, and RUN compiles and runs it.
\ STORAGE CLASS. PROCESS-WIDE: the operator table, the
\ answer cell, the name counter and the text buffer are
\ static.

require src/lib/fmt.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/string.f
require src/habu/prim-ref.f
require src/lib/le.f
require src/lib/test/assert.f

package T0-SPELLING
public

16 constant OPS                 \ the operators TABLE holds

private

$7FFFFFFFFFFFFFFF constant MAX-N
$8000000000000000 constant MIN-N
\ Draws reach 4096, one past arm64's widest add immediate.
4097 constant SMALL-CAP

variable GOT-CELL
variable NAMES

\ An operator's spelling, its answer by PRIM-REF, a flag as
\ -1 or 0, and whether it answers a flag.
STRUCTURE operator DERIVE addr
   FIELD spelling str
   FIELD ref [ n n -- n ]
   FIELD flag bool
;STRUCTURE

OPS TYPED-BUFFER TABLE operator
variable TABLE-U

: B>N ( bool -- n ) if -1 else 0 then ;

: OP+ ( str [ n n -- n ] bool -- )
   OPERATOR-MAKE TABLE-U @ TABLE !  TABLE-U @ 1+ TABLE-U ! ;

: ARITHMETIC ( -- )
   s" +" ['] PRIM-REF:ADD false OP+
   s" -" ['] PRIM-REF:SUB false OP+
   s" *" ['] PRIM-REF:MUL false OP+
   s" /" ['] PRIM-REF:DIV false OP+
   s" mod" ['] PRIM-REF:REM false OP+
   s" and" ['] PRIM-REF:BAND false OP+
   s" or" ['] PRIM-REF:BOR false OP+
   s" xor" ['] PRIM-REF:BXOR false OP+
   s" lshift" ['] PRIM-REF:SHL false OP+
   s" rshift" ['] PRIM-REF:SHR false OP+ ;

: COMPARISONS ( -- )
   s" =" [: PRIM-REF:EQ B>N ;] true OP+
   s" <>" [: PRIM-REF:NEQ B>N ;] true OP+
   s" <" [: PRIM-REF:LT B>N ;] true OP+
   s" >" [: PRIM-REF:GT B>N ;] true OP+
   s" <=" [: PRIM-REF:LE B>N ;] true OP+
   s" >=" [: PRIM-REF:GE B>N ;] true OP+ ;

0 TABLE-U !  ARITHMETIC  COMPARISONS

: SMALL ( -- n ) SMALL-CAP PROP:RND% ;

: ANY ( -- n )
   PROP:RND  PROP:RND 31 lshift xor
   PROP:RND 62 lshift xor ;

: POW2 ( -- n ) 1 64 PROP:RND% lshift ;

\ A run of ones in an element of 2 to 64 bits, rotated in it
\ and repeated across the cell: an arm64 logical immediate.
: MASK ( -- n )
   1 6 PROP:RND% 1+ lshift {: e:n :}
   1 e 1- PROP:RND% 1+ lshift 1- {: run:n :}
   e PROP:RND% {: rot:n :}
   e 64 = if -1 else 1 e lshift 1- then {: emask:n :}
   run rot rshift  run e rot - lshift or  emask and
   {: elem:n :}
   0  64 e / 0 ?do e lshift elem or loop ;

: EDGE ( -- n )
   10 PROP:RND% {: k:n :}
   k 0 = if MIN-N exit then
   k 1 = if MAX-N exit then
   k 2 = if MIN-N 1+ exit then
   k 3 = if -1 exit then
   k 4 = if 1 31 lshift exit then
   k 5 = if 1 31 lshift negate exit then
   k 6 = if 1 32 lshift 1- exit then
   k 7 = if 1 32 lshift exit then
   k 8 = if $FFFF exit then
   $10000 ;

public

\ A cell drawn so that a zero draw is 0.
: VALUE ( -- n )
   8 PROP:RND% {: k:n :}
   k 0 = if SMALL exit then
   k 1 = if SMALL negate exit then
   k 2 = if POW2 2 PROP:RND% 0<> if negate then exit then
   k 3 = if POW2 3 PROP:RND% + 1- exit then
   k 4 = if MASK exit then
   k 5 = if SMALL 12 lshift exit then
   k 6 = if EDGE exit then
   ANY ;

: OP$ ( n -- str ) TABLE OPERATOR-SPELLING @ ;

: FLAG? ( n -- bool ) TABLE OPERATOR-FLAG @ ;

private
: DIVIDES? ( n -- bool ) OP$ {: s:str :}
   s s" /" STR:= s s" mod" STR:= or ;
public

\ ( operator, second operand, top operand ) for operator op:
\ a zero divisor is drawn as 1, since the checker rejects a
\ literal zero that reaches `/` or `mod`.
: OPERANDS ( n -- n n n )
   VALUE VALUE {: op:n a:n b:n :}
   op DIVIDES? b 0= and if op a 1 exit then
   op a b ;

: DRAW ( -- n n n ) OPS PROP:RND% OPERANDS ;

\ `a b op` by PRIM-REF; a flag answers -1 or 0.
: WANT ( n n n -- n ) {: op:n a:n b:n :}
   a b op TABLE OPERATOR-REF @ execute ;

private

: INT+ ( n -- ) FMT:INT$ PROP:BUF+ ;

public

\ Spelling s of `a b op` as the definition T0-SPELLING-k, in
\ PROP's buffer: 0 takes a and b into locals, 1 makes b a
\ literal, 2 makes a one, and 3 makes both.
: DEF$ ( n n n n n -- str ) {: op:n a:n b:n s:n k:n :}
   PROP:BUF-RESET
   s" : T0-SPELLING-" PROP:BUF+  k INT+  s"  (" PROP:BUF+
   s 0 = if s"  n n" PROP:BUF+ then
   s 1 = s 2 = or if s"  n" PROP:BUF+ then
   s"  -- " PROP:BUF+
   op FLAG? if s" bool" else s" n" then PROP:BUF+
   s"  )" PROP:BUF+
   s 0 = if s"  {: a:n b:n :}" PROP:BUF+ then
   s 1 = if s"  {: a:n :}" PROP:BUF+ then
   s 2 = if s"  {: b:n :}" PROP:BUF+ then
   s 2 >= if s"  " PROP:BUF+ a INT+
   else s"  a" PROP:BUF+ then
   s 1 = s 3 = or if s"  " PROP:BUF+ b INT+
   else s"  b" PROP:BUF+ then
   s"  " PROP:BUF+  op OP$ PROP:BUF+  s"  ;" PROP:BUF+
   PROP:BUF$ ;

\ The operands spelling s takes from the stack, then a call
\ of T0-SPELLING-k.
: CALL$ ( n n n n -- str ) {: a:n b:n s:n k:n :}
   PROP:BUF-RESET
   s 0 = s 1 = or if s"  " PROP:BUF+ a INT+ then
   s 0 = s 2 = or if s"  " PROP:BUF+ b INT+ then
   s"  T0-SPELLING-" PROP:BUF+  k INT+
   PROP:BUF$ ;

: CELL! ( n -- ) GOT-CELL ! ;
: FLAG! ( bool -- ) B>N GOT-CELL ! ;

private

TYPED-VARIABLE TEXT-VEC ^VEC:vector<u8>

: TEXT ( -- ^VEC:vector<u8> )
   TEXT-VEC @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] u8 VEC:NEW TEXT-VEC !
   then
   TEXT-VEC @ ;

public

\ Compiles spelling s of `a b op` and runs it: ( answer, the
\ code it throws ).
: RUN ( n n n n -- n n ) {: op:n a:n b:n s:n :}
   NAMES @ 1+ NAMES !
   TEXT 0 VEC:RESIZE
   op a b s NAMES @ DEF$ TEXT VEC:APPEND
   a b s NAMES @ CALL$ TEXT VEC:APPEND
   op FLAG? if s"  T0-SPELLING:FLAG!"
   else s"  T0-SPELLING:CELL!" then TEXT VEC:APPEND
   0 GOT-CELL !
   [: TEXT VEC:BYTES evaluate-closed ;] catch {: code:n :}
   GOT-CELL @ code ;

\ ---- chains --------------------------------------------------------------------
\ CHAINS. Two literal shifts `x a op1 b op2 x +`, a literal shift under an add,
\ `x k lshift y +` and `y x k lshift +`, for every amount of AMOUNTS, answer as
\ the same words with their amounts in locals, on each of XS; x is read again,
\ so its first read is a copy. An access `p i <scale> + <fetch>`, `v p i <scale>
\ + <store>`, and either with `i <scale> p +`, of each width answers as the one
\ with its scale in a local, and so does `p i cells + @`; the store's bytes are
\ STORE-V's and every other byte keeps its fill. `i cells dup p + @` keeps the
\ shifted index, and `p i + dup PTR>N swap CELL-VIEW !` stores the address it
\ stores to, so neither may fold its add away. A mask then a shift, `x m and a
\ op x +`, answers as the same words with m and a in locals, for each of MASKS
\ and AMOUNTS.

private

10 constant NAMOUNTS
NAMOUNTS TYPED-BUFFER AMOUNTS n
0 0 AMOUNTS !  1 1 AMOUNTS !  3 2 AMOUNTS !  8 3 AMOUNTS !  31 4 AMOUNTS !
32 5 AMOUNTS !  60 6 AMOUNTS !  63 7 AMOUNTS !  64 8 AMOUNTS !  70 9 AMOUNTS !

6 constant NXS
NXS TYPED-BUFFER XS n
0 0 XS !  -1 1 XS !  1 2 XS !  MIN-N 3 XS !  MAX-N 4 XS !
$123456789ABCDEF0 5 XS !

$1111 constant ADDEND

NXS TYPED-BUFFER GOTS n
variable NGOT

: CHAIN-LL ( n n n -- n ) {: x:n a:n b:n :} x a lshift b lshift x + ;
: CHAIN-LR ( n n n -- n ) {: x:n a:n b:n :} x a lshift b rshift x + ;
: CHAIN-RL ( n n n -- n ) {: x:n a:n b:n :} x a rshift b lshift x + ;
: CHAIN-RR ( n n n -- n ) {: x:n a:n b:n :} x a rshift b rshift x + ;
: UNDER-ADD ( n n n -- n ) {: x:n k:n y:n :} x k lshift y + ;
: OVER-ADD ( n n n -- n ) {: x:n k:n y:n :} y x k lshift + ;

\ Chain o, two bits: op1 is rshift when bit 1 is set, op2 when bit 0 is.
: CHAIN-REF ( n n n n -- n ) {: x:n a:n b:n o:n :}
   o 0 = if x a b CHAIN-LL exit then
   o 1 = if x a b CHAIN-LR exit then
   o 2 = if x a b CHAIN-RL exit then
   x a b CHAIN-RR ;

: SHIFT$ ( bool -- str ) if s" rshift" else s" lshift" then ;

: T+ ( str -- ) TEXT VEC:APPEND ;
: N+ ( n -- ) s"  " T+  FMT:INT$ T+ ;
: NAME+ ( -- ) s"  T0-SPELLING-" T+  NAMES @ FMT:INT$ T+ ;

\ The definition TEXT holds, then a call on each of XS (and ADDEND when two),
\ each answer kept in GOTS.
: CALLS ( bool -- ) {: two:bool :}
   NXS 0 ?do
      i XS @ N+  two if ADDEND N+ then  NAME+  s"  T0-SPELLING:GOT+" T+
   loop
   0 NGOT !
   TEXT VEC:BYTES evaluate-closed ;

: CHAIN ( n n n -- ) {: a:n b:n o:n :}
   NAMES @ 1+ NAMES !  TEXT 0 VEC:RESIZE
   s" :" T+ NAME+  s"  ( n -- n ) {: x:n :} x" T+
   a N+  s"  " T+ o 2 and 0<> SHIFT$ T+
   b N+  s"  " T+ o 1 and 0<> SHIFT$ T+  s"  x + ;" T+
   false CALLS
   NXS 0 ?do i GOTS @  i XS @ a b o CHAIN-REF T= loop ;

: UNDER ( n bool -- ) {: k:n flip:bool :}
   NAMES @ 1+ NAMES !  TEXT 0 VEC:RESIZE
   s" :" T+ NAME+  s"  ( n n -- n ) {: x:n y:n :}" T+
   flip if s"  y x" T+ k N+ s"  lshift + ;" T+
   else s"  x" T+ k N+ s"  lshift y + ;" T+ then
   true CALLS
   NXS 0 ?do
      i GOTS @  i XS @ k ADDEND  flip if OVER-ADD else UNDER-ADD then  T=
   loop ;

: CHAINS-OF ( n -- ) {: o:n :}
   NAMOUNTS 0 ?do NAMOUNTS 0 ?do  j AMOUNTS @ i AMOUNTS @ o CHAIN  loop loop ;

create CHAIN-BUF 72 allot

: F1 ( ^u8 n -- n ) {: p:^u8 i:n :} p i + c@ ;
: F1R ( ^u8 n -- n ) {: p:^u8 i:n :} i p + c@ ;
: F2 ( ^u8 n -- n ) {: p:^u8 i:n :} p i 2 * + LE:U16@ ;
: F2R ( ^u8 n -- n ) {: p:^u8 i:n :} i 2 * p + LE:U16@ ;
: F4 ( ^u8 n -- n ) {: p:^u8 i:n :} p i 4 * + LE:U32@ ;
: F4R ( ^u8 n -- n ) {: p:^u8 i:n :} i 4 * p + LE:U32@ ;
: F8 ( ^u8 n -- n ) {: p:^u8 i:n :} p i cells + CELL-VIEW @ ;
: F8R ( ^u8 n -- n ) {: p:^u8 i:n :} i cells p + CELL-VIEW @ ;

\ The w-byte access at p + i * 2^k.
: FETCH-REF ( ^u8 n n n -- n ) {: p:^u8 i:n k:n w:n :}
   w 1 = if p i k lshift + c@ exit then
   w 2 = if p i k lshift + LE:U16@ exit then
   w 4 = if p i k lshift + LE:U32@ exit then
   p i k lshift + CELL-VIEW @ ;

: F8C ( ^n n -- n ) {: p:^n i:n :} p i cells + @ ;
: KEPT-INDEX ( ^n n -- n n ) {: p:^n i:n :} i cells dup p + @ ;

: FETCHES ( -- )
   72 0 ?do i 37 * 5 + >U8 CHAIN-BUF i + c! loop
   8 0 ?do
      CHAIN-BUF i F1  CHAIN-BUF i 0 1 FETCH-REF T=
      CHAIN-BUF i F1R  CHAIN-BUF i 0 1 FETCH-REF T=
      CHAIN-BUF i F2  CHAIN-BUF i 1 2 FETCH-REF T=
      CHAIN-BUF i F2R  CHAIN-BUF i 1 2 FETCH-REF T=
      CHAIN-BUF i F4  CHAIN-BUF i 2 4 FETCH-REF T=
      CHAIN-BUF i F4R  CHAIN-BUF i 2 4 FETCH-REF T=
      CHAIN-BUF i F8  CHAIN-BUF i 3 8 FETCH-REF T=
      CHAIN-BUF i F8R  CHAIN-BUF i 3 8 FETCH-REF T=
      CHAIN-BUF CELL-VIEW i F8C  CHAIN-BUF i 3 8 FETCH-REF T=
      CHAIN-BUF CELL-VIEW i KEPT-INDEX  CHAIN-BUF i 3 8 FETCH-REF T=  i 8 * T=
   loop ;

create STORE-A 72 allot
create STORE-B 72 allot
$0123456789ABCDEF constant STORE-V

: S1 ( u8 ^u8 n -- ) {: v:u8 p:^u8 i:n :} v p i + c! ;
: S1R ( u8 ^u8 n -- ) {: v:u8 p:^u8 i:n :} v i p + c! ;
: S2 ( n ^u8 n -- ) {: v:n p:^u8 i:n :} v p i 2 * + LE:U16! ;
: S2R ( n ^u8 n -- ) {: v:n p:^u8 i:n :} v i 2 * p + LE:U16! ;
: S4 ( n ^u8 n -- ) {: v:n p:^u8 i:n :} v p i 4 * + LE:U32! ;
: S4R ( n ^u8 n -- ) {: v:n p:^u8 i:n :} v i 4 * p + LE:U32! ;
: S8 ( n ^u8 n -- ) {: v:n p:^u8 i:n :} v p i cells + CELL-VIEW ! ;
: S8R ( n ^u8 n -- ) {: v:n p:^u8 i:n :} v i cells p + CELL-VIEW ! ;

\ The w-byte store of v at p + i * 2^k.
: STORE-REF ( n ^u8 n n n -- ) {: v:n p:^u8 i:n k:n w:n :}
   w 1 = if v >U8 p i k lshift + c! exit then
   w 2 = if v p i k lshift + LE:U16! exit then
   w 4 = if v p i k lshift + LE:U32! exit then
   v p i k lshift + CELL-VIEW ! ;

: S-SELF ( ^u8 n -- ) {: p:^u8 i:n :} p i + dup PTR>N swap CELL-VIEW ! ;

: STORE-FILL ( -- )
   72 0 ?do i 37 * 5 + >U8 dup STORE-A i + c!  STORE-B i + c! loop ;

\ How many bytes STORE-A and STORE-B differ in.
: STORE-DIFFS ( -- n )
   0 72 0 ?do STORE-A i + c@ STORE-B i + c@ <> if 1+ then loop ;

\ Byte j of STORE-B once w bytes of STORE-V are stored at offset o.
: WANT-BYTE ( n n n -- n ) {: j:n o:n w:n :}
   j o >=  j o w + < and if STORE-V j o - 8 * rshift $FF and exit then
   j 37 * 5 + $FF and ;

\ STORE-B after the reference store of scale k and width w at index x holds
\ STORE-V's w bytes there and its fill elsewhere, and STORE-A, after the
\ store under test, agrees with it.
: STORE-AGREES ( n n n -- ) {: x:n k:n w:n :}
   STORE-V STORE-B x k w STORE-REF
   x k lshift {: o:n :}
   0 72 0 ?do STORE-B i + c@  i o w WANT-BYTE <> if 1+ then loop 0 T=
   STORE-DIFFS 0 T= ;

: STORES ( -- )
   STORE-V >U8 {: b:u8 :}
   8 0 ?do
      STORE-FILL b STORE-A i S1  i 0 1 STORE-AGREES
      STORE-FILL b STORE-A i S1R  i 0 1 STORE-AGREES
      STORE-FILL STORE-V STORE-A i S2  i 1 2 STORE-AGREES
      STORE-FILL STORE-V STORE-A i S2R  i 1 2 STORE-AGREES
      STORE-FILL STORE-V STORE-A i S4  i 2 4 STORE-AGREES
      STORE-FILL STORE-V STORE-A i S4R  i 2 4 STORE-AGREES
      STORE-FILL STORE-V STORE-A i S8  i 3 8 STORE-AGREES
      STORE-FILL STORE-V STORE-A i S8R  i 3 8 STORE-AGREES
      STORE-A i S-SELF  STORE-A i + CELL-VIEW @  STORE-A i + PTR>N T=
   loop ;

7 constant NMASKS
NMASKS TYPED-BUFFER MASKS n
$F 0 MASKS !  $F0 1 MASKS !  $FFFF 2 MASKS !  MAX-N 3 MASKS !  -2 4 MASKS !
MIN-N 5 MASKS !  $FF00FF 6 MASKS !

: MASK-REF ( n n n bool -- n ) {: x:n m:n a:n r:bool :}
   r if x m and a rshift x + exit then
   x m and a lshift x + ;

: MASKED ( n n bool -- ) {: m:n a:n r:bool :}
   NAMES @ 1+ NAMES !  TEXT 0 VEC:RESIZE
   s" :" T+ NAME+  s"  ( n -- n ) {: x:n :} x" T+
   m N+ s"  and" T+  a N+  s"  " T+ r SHIFT$ T+  s"  x + ;" T+
   false CALLS
   NXS 0 ?do i GOTS @  i XS @ m a r MASK-REF T= loop ;

public

: GOT+ ( n -- ) NGOT @ GOTS !  NGOT @ 1+ NGOT ! ;

: CHAINS ( -- )
   s" tier 0's literal shift chains answer as their amounts in locals" T-LABEL
   4 0 ?do i CHAINS-OF loop
   s" tier 0's literal shift under an add answers as its amount in a local" T-LABEL
   NAMOUNTS 0 ?do i AMOUNTS @ false UNDER  i AMOUNTS @ true UNDER loop
   s" tier 0's scaled accesses answer as their scale in a local" T-LABEL
   FETCHES  STORES
   s" tier 0's mask then literal shift answers as its mask and amount in locals" T-LABEL
   NMASKS 0 ?do NAMOUNTS 0 ?do
      j MASKS @ i AMOUNTS @ false MASKED  j MASKS @ i AMOUNTS @ true MASKED
   loop loop ;

;package
