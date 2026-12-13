\ engine-suite.f — the behavior suite run BY THE ENGINE ITSELF (bin/hb). A
\ failure prints F<index>, assertion detail, and exits 1 via T-REPORT.
\
\ `search-wl` names the LAST entry of one wordlist whose folded name matches.
\ The definer's duplicate wall keeps every real wordlist at one live entry per
\ folded tail; `undefine` stamps every entry it retires with one shared value
\ that is no wordlist, so retiring a tail twice leaves two entries under it.
\ Cases pin entries by ENTRY IDENTITY, the index the entry was published at. No
\ case writes a wid down: every wid is read out of the entry that owns it.

require src/core/exit-status.f
require src/lib/type/deftype.f
require src/lib/fs-mutate.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/habu/verify-source.f

T-RESET

\ A registered engine helper is sealed system-private so no checked program can
\ name or call it.

package ENGINE-SUITE

1 constant OWNER-PUBLIC-WID
2 constant OWNER-PRIVATE-WID

: HELPER-WID-HIDDEN? ( n -- bool )
   s" (FLUSHTO)" swap search-wl 0= ;

public

: HELPER-HIDDEN? ( -- bool )
   OWNER-PUBLIC-WID HELPER-WID-HIDDEN?
   OWNER-PRIVATE-WID HELPER-WID-HIDDEN? and ;

;package

s" legacy engine error globals absent" T-LABEL
s" E-SEAL-VIOLATION" 0 search-wl 0 T=
s" E-SEAL-WORDLIST" 0 search-wl 0 T=
s" E-BAD-TAG" 0 search-wl 0 T=
s" E-CODE-CERT" 0 search-wl 0 T=
s" private engine helpers absent from the public wordlist" T-LABEL
s" (FLUSHTO)" 0 search-wl 0 T=
ENGINE-SUITE:HELPER-HIDDEN? TTRUE

5 dup * 25 T=
1 2 3 rot + + 6 T=
10 3 - 7 T=
-1 $FF and 255 T=
$AF 175 T=
-$10 -16 T=
: TMOVK-LITS ( -- n n n n ) 0 -1 $123456789ABCDEF0 $FFFFFFFF0000FFFF ;
TMOVK-LITS $FFFFFFFF0000FFFF T= $123456789ABCDEF0 T= -1 T= 0 T=
7 2 mod 1 T=
7 2 /mod 3 T= 1 T=
$10 4 lshift $100 T=

package ENGINE-SUITE

: SH-CF ( -- n n )
   1 64 lshift  -1 63 rshift ;

: SH-LI ( n -- n )
   {: x:n :} x 7 lshift ;

: SH-RI ( n -- n )
   {: x:n :} x 7 rshift ;

: SH-LR ( n n -- n )
   {: x:n s:n :} x s lshift ;

: SH-RR ( n n -- n )
   {: x:n s:n :} x s rshift ;

: SH-LLIVE ( n n n n -- n )
   {: a:n b:n x:n s:n :} a b x s lshift + + ;

: SH-RLIVE ( n n n n -- n )
   {: a:n b:n x:n s:n :} a b x s rshift + + ;

SH-CF 1 T= 1 T=
3 SH-LI 384 T=
$FF00 SH-RI $1FE T=
3 0 SH-LR 3 T=
1 63 SH-LR $8000000000000000 T=
3 64 SH-LR 3 T=
3 65 SH-LR 6 T=
1 -1 SH-LR $8000000000000000 T=
-1 0 SH-RR -1 T=
-1 63 SH-RR 1 T=
-1 64 SH-RR -1 T=
-1 65 SH-RR $7FFFFFFFFFFFFFFF T=
-1 -1 SH-RR 1 T=
10 20 3 5 SH-LLIVE 126 T=
10 20 256 4 SH-RLIVE 46 T=

CAST: FLAG-CELL ( bool -- n )
5 3 > FLAG-CELL -1 T=

\ A compare whose flag is a value. A mask holds in bit k the flag against the
\ kth of MIN-N -1 0 1 5 MAX-N, so a word answers minus the mask of its flags.
variable FLAGS

: SIX ( n -- n n n n n n ) dup dup dup dup dup ;
: EQ-R ( n n n n n n -- n )
   $8000000000000000 = FLAG-CELL
   swap -1 = FLAG-CELL 2 * +
   swap 0 = FLAG-CELL 4 * +
   swap 1 = FLAG-CELL 8 * +
   swap 5 = FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF = FLAG-CELL 32 * + ;
: EQ-L ( n n n n n n -- n )
   $8000000000000000 swap = FLAG-CELL
   swap -1 swap = FLAG-CELL 2 * +
   swap 0 swap = FLAG-CELL 4 * +
   swap 1 swap = FLAG-CELL 8 * +
   swap 5 swap = FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF swap = FLAG-CELL 32 * + ;
: EQ-K ( n -- n )
   dup $8000000000000000 = FLAG-CELL FLAGS !
   dup -1 = FLAG-CELL 2 * FLAGS +!
   dup 0 = FLAG-CELL 4 * FLAGS +!
   dup 1 = FLAG-CELL 8 * FLAGS +!
   dup 5 = FLAG-CELL 16 * FLAGS +!
   dup $7FFFFFFFFFFFFFFF = FLAG-CELL 32 * FLAGS +!
   drop FLAGS @ ;
: EQ-2 ( n n -- n ) {: a:n b:n :} a b = FLAG-CELL ;
: EQ-SAME ( n -- n ) {: a:n :} a a = FLAG-CELL  a dup = FLAG-CELL + ;
: EQ-DUP ( n -- n ) dup = FLAG-CELL ;
: EQ-IF ( n n -- n )
   {: a:n b:n :} a b = dup if FLAG-CELL else FLAG-CELL 100 + then ;
: EQ-IF5 ( n -- n ) 5 = dup if FLAG-CELL else FLAG-CELL 100 + then ;
: NE-R ( n n n n n n -- n )
   $8000000000000000 <> FLAG-CELL
   swap -1 <> FLAG-CELL 2 * +
   swap 0 <> FLAG-CELL 4 * +
   swap 1 <> FLAG-CELL 8 * +
   swap 5 <> FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF <> FLAG-CELL 32 * + ;
: NE-L ( n n n n n n -- n )
   $8000000000000000 swap <> FLAG-CELL
   swap -1 swap <> FLAG-CELL 2 * +
   swap 0 swap <> FLAG-CELL 4 * +
   swap 1 swap <> FLAG-CELL 8 * +
   swap 5 swap <> FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF swap <> FLAG-CELL 32 * + ;
: NE-K ( n -- n )
   dup $8000000000000000 <> FLAG-CELL FLAGS !
   dup -1 <> FLAG-CELL 2 * FLAGS +!
   dup 0 <> FLAG-CELL 4 * FLAGS +!
   dup 1 <> FLAG-CELL 8 * FLAGS +!
   dup 5 <> FLAG-CELL 16 * FLAGS +!
   dup $7FFFFFFFFFFFFFFF <> FLAG-CELL 32 * FLAGS +!
   drop FLAGS @ ;
: NE-2 ( n n -- n ) {: a:n b:n :} a b <> FLAG-CELL ;
: NE-SAME ( n -- n ) {: a:n :} a a <> FLAG-CELL  a dup <> FLAG-CELL + ;
: NE-DUP ( n -- n ) dup <> FLAG-CELL ;
: NE-IF ( n n -- n )
   {: a:n b:n :} a b <> dup if FLAG-CELL else FLAG-CELL 100 + then ;
: NE-IF5 ( n -- n ) 5 <> dup if FLAG-CELL else FLAG-CELL 100 + then ;
: LT-R ( n n n n n n -- n )
   $8000000000000000 < FLAG-CELL
   swap -1 < FLAG-CELL 2 * +
   swap 0 < FLAG-CELL 4 * +
   swap 1 < FLAG-CELL 8 * +
   swap 5 < FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF < FLAG-CELL 32 * + ;
: LT-L ( n n n n n n -- n )
   $8000000000000000 swap < FLAG-CELL
   swap -1 swap < FLAG-CELL 2 * +
   swap 0 swap < FLAG-CELL 4 * +
   swap 1 swap < FLAG-CELL 8 * +
   swap 5 swap < FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF swap < FLAG-CELL 32 * + ;
: LT-K ( n -- n )
   dup $8000000000000000 < FLAG-CELL FLAGS !
   dup -1 < FLAG-CELL 2 * FLAGS +!
   dup 0 < FLAG-CELL 4 * FLAGS +!
   dup 1 < FLAG-CELL 8 * FLAGS +!
   dup 5 < FLAG-CELL 16 * FLAGS +!
   dup $7FFFFFFFFFFFFFFF < FLAG-CELL 32 * FLAGS +!
   drop FLAGS @ ;
: LT-2 ( n n -- n ) {: a:n b:n :} a b < FLAG-CELL ;
: LT-SAME ( n -- n ) {: a:n :} a a < FLAG-CELL  a dup < FLAG-CELL + ;
: LT-DUP ( n -- n ) dup < FLAG-CELL ;
: LT-IF ( n n -- n )
   {: a:n b:n :} a b < dup if FLAG-CELL else FLAG-CELL 100 + then ;
: LT-IF5 ( n -- n ) 5 < dup if FLAG-CELL else FLAG-CELL 100 + then ;
: GE-R ( n n n n n n -- n )
   $8000000000000000 >= FLAG-CELL
   swap -1 >= FLAG-CELL 2 * +
   swap 0 >= FLAG-CELL 4 * +
   swap 1 >= FLAG-CELL 8 * +
   swap 5 >= FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF >= FLAG-CELL 32 * + ;
: GE-L ( n n n n n n -- n )
   $8000000000000000 swap >= FLAG-CELL
   swap -1 swap >= FLAG-CELL 2 * +
   swap 0 swap >= FLAG-CELL 4 * +
   swap 1 swap >= FLAG-CELL 8 * +
   swap 5 swap >= FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF swap >= FLAG-CELL 32 * + ;
: GE-K ( n -- n )
   dup $8000000000000000 >= FLAG-CELL FLAGS !
   dup -1 >= FLAG-CELL 2 * FLAGS +!
   dup 0 >= FLAG-CELL 4 * FLAGS +!
   dup 1 >= FLAG-CELL 8 * FLAGS +!
   dup 5 >= FLAG-CELL 16 * FLAGS +!
   dup $7FFFFFFFFFFFFFFF >= FLAG-CELL 32 * FLAGS +!
   drop FLAGS @ ;
: GE-2 ( n n -- n ) {: a:n b:n :} a b >= FLAG-CELL ;
: GE-SAME ( n -- n ) {: a:n :} a a >= FLAG-CELL  a dup >= FLAG-CELL + ;
: GE-DUP ( n -- n ) dup >= FLAG-CELL ;
: GE-IF ( n n -- n )
   {: a:n b:n :} a b >= dup if FLAG-CELL else FLAG-CELL 100 + then ;
: GE-IF5 ( n -- n ) 5 >= dup if FLAG-CELL else FLAG-CELL 100 + then ;
: LE-R ( n n n n n n -- n )
   $8000000000000000 <= FLAG-CELL
   swap -1 <= FLAG-CELL 2 * +
   swap 0 <= FLAG-CELL 4 * +
   swap 1 <= FLAG-CELL 8 * +
   swap 5 <= FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF <= FLAG-CELL 32 * + ;
: LE-L ( n n n n n n -- n )
   $8000000000000000 swap <= FLAG-CELL
   swap -1 swap <= FLAG-CELL 2 * +
   swap 0 swap <= FLAG-CELL 4 * +
   swap 1 swap <= FLAG-CELL 8 * +
   swap 5 swap <= FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF swap <= FLAG-CELL 32 * + ;
: LE-K ( n -- n )
   dup $8000000000000000 <= FLAG-CELL FLAGS !
   dup -1 <= FLAG-CELL 2 * FLAGS +!
   dup 0 <= FLAG-CELL 4 * FLAGS +!
   dup 1 <= FLAG-CELL 8 * FLAGS +!
   dup 5 <= FLAG-CELL 16 * FLAGS +!
   dup $7FFFFFFFFFFFFFFF <= FLAG-CELL 32 * FLAGS +!
   drop FLAGS @ ;
: LE-2 ( n n -- n ) {: a:n b:n :} a b <= FLAG-CELL ;
: LE-SAME ( n -- n ) {: a:n :} a a <= FLAG-CELL  a dup <= FLAG-CELL + ;
: LE-DUP ( n -- n ) dup <= FLAG-CELL ;
: LE-IF ( n n -- n )
   {: a:n b:n :} a b <= dup if FLAG-CELL else FLAG-CELL 100 + then ;
: LE-IF5 ( n -- n ) 5 <= dup if FLAG-CELL else FLAG-CELL 100 + then ;
: GT-R ( n n n n n n -- n )
   $8000000000000000 > FLAG-CELL
   swap -1 > FLAG-CELL 2 * +
   swap 0 > FLAG-CELL 4 * +
   swap 1 > FLAG-CELL 8 * +
   swap 5 > FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF > FLAG-CELL 32 * + ;
: GT-L ( n n n n n n -- n )
   $8000000000000000 swap > FLAG-CELL
   swap -1 swap > FLAG-CELL 2 * +
   swap 0 swap > FLAG-CELL 4 * +
   swap 1 swap > FLAG-CELL 8 * +
   swap 5 swap > FLAG-CELL 16 * +
   swap $7FFFFFFFFFFFFFFF swap > FLAG-CELL 32 * + ;
: GT-K ( n -- n )
   dup $8000000000000000 > FLAG-CELL FLAGS !
   dup -1 > FLAG-CELL 2 * FLAGS +!
   dup 0 > FLAG-CELL 4 * FLAGS +!
   dup 1 > FLAG-CELL 8 * FLAGS +!
   dup 5 > FLAG-CELL 16 * FLAGS +!
   dup $7FFFFFFFFFFFFFFF > FLAG-CELL 32 * FLAGS +!
   drop FLAGS @ ;
: GT-2 ( n n -- n ) {: a:n b:n :} a b > FLAG-CELL ;
: GT-SAME ( n -- n ) {: a:n :} a a > FLAG-CELL  a dup > FLAG-CELL + ;
: GT-DUP ( n -- n ) dup > FLAG-CELL ;
: GT-IF ( n n -- n )
   {: a:n b:n :} a b > dup if FLAG-CELL else FLAG-CELL 100 + then ;
: GT-IF5 ( n -- n ) 5 > dup if FLAG-CELL else FLAG-CELL 100 + then ;
: ZEQ ( n -- n ) 0= FLAG-CELL ;
: ZEQ-K ( n -- n ) dup 0= FLAG-CELL swap drop ;
: ZLT ( n -- n ) 0< FLAG-CELL ;
: ZLT-K ( n -- n ) dup 0< FLAG-CELL swap drop ;

\ x's masks against the literals on the right and on the left.
: MASKS ( n n n [ n n n n n n -- n ] [ n n n n n n -- n ] [ n -- n ] [ n n -- n ] -- )
   {: x:n r:n l:n right left kept two :}
   x SIX right execute  r negate T=
   x SIX left execute  l negate T=
   x kept execute  r negate T=
   x $8000000000000000 two execute
   x -1 two execute 2 * +
   x 0 two execute 4 * +
   x 1 two execute 8 * +
   x 5 two execute 16 * +
   x $7FFFFFFFFFFFFFFF two execute 32 * +  r negate T= ;

: EQ-CASE ( n n n -- ) ['] EQ-R ['] EQ-L ['] EQ-K ['] EQ-2 MASKS ;
: NE-CASE ( n n n -- ) ['] NE-R ['] NE-L ['] NE-K ['] NE-2 MASKS ;
: LT-CASE ( n n n -- ) ['] LT-R ['] LT-L ['] LT-K ['] LT-2 MASKS ;
: GE-CASE ( n n n -- ) ['] GE-R ['] GE-L ['] GE-K ['] GE-2 MASKS ;
: LE-CASE ( n n n -- ) ['] LE-R ['] LE-L ['] LE-K ['] LE-2 MASKS ;
: GT-CASE ( n n n -- ) ['] GT-R ['] GT-L ['] GT-K ['] GT-2 MASKS ;

s" the flag of `=`" T-LABEL
$8000000000000000 1 1 EQ-CASE
-1 2 2 EQ-CASE
0 4 4 EQ-CASE
1 8 8 EQ-CASE
5 16 16 EQ-CASE
$7FFFFFFFFFFFFFFF 32 32 EQ-CASE
-1 EQ-SAME -2 T=  -1 EQ-DUP -1 T=
7 EQ-SAME -2 T=  7 EQ-DUP -1 T=
-6 5 EQ-IF 100 T=  -6 EQ-IF5 100 T=
5 5 EQ-IF -1 T=  5 EQ-IF5 -1 T=
9 5 EQ-IF 100 T=  9 EQ-IF5 100 T=
s" the flag of `<>`" T-LABEL
$8000000000000000 62 62 NE-CASE
-1 61 61 NE-CASE
0 59 59 NE-CASE
1 55 55 NE-CASE
5 47 47 NE-CASE
$7FFFFFFFFFFFFFFF 31 31 NE-CASE
-1 NE-SAME 0 T=  -1 NE-DUP 0 T=
7 NE-SAME 0 T=  7 NE-DUP 0 T=
-6 5 NE-IF -1 T=  -6 NE-IF5 -1 T=
5 5 NE-IF 100 T=  5 NE-IF5 100 T=
9 5 NE-IF -1 T=  9 NE-IF5 -1 T=
s" the flag of `<`" T-LABEL
$8000000000000000 62 0 LT-CASE
-1 60 1 LT-CASE
0 56 3 LT-CASE
1 48 7 LT-CASE
5 32 15 LT-CASE
$7FFFFFFFFFFFFFFF 0 31 LT-CASE
-1 LT-SAME 0 T=  -1 LT-DUP 0 T=
7 LT-SAME 0 T=  7 LT-DUP 0 T=
-6 5 LT-IF -1 T=  -6 LT-IF5 -1 T=
5 5 LT-IF 100 T=  5 LT-IF5 100 T=
9 5 LT-IF 100 T=  9 LT-IF5 100 T=
s" the flag of `>=`" T-LABEL
$8000000000000000 1 63 GE-CASE
-1 3 62 GE-CASE
0 7 60 GE-CASE
1 15 56 GE-CASE
5 31 48 GE-CASE
$7FFFFFFFFFFFFFFF 63 32 GE-CASE
-1 GE-SAME -2 T=  -1 GE-DUP -1 T=
7 GE-SAME -2 T=  7 GE-DUP -1 T=
-6 5 GE-IF 100 T=  -6 GE-IF5 100 T=
5 5 GE-IF -1 T=  5 GE-IF5 -1 T=
9 5 GE-IF -1 T=  9 GE-IF5 -1 T=
s" the flag of `<=`" T-LABEL
$8000000000000000 63 1 LE-CASE
-1 62 3 LE-CASE
0 60 7 LE-CASE
1 56 15 LE-CASE
5 48 31 LE-CASE
$7FFFFFFFFFFFFFFF 32 63 LE-CASE
-1 LE-SAME -2 T=  -1 LE-DUP -1 T=
7 LE-SAME -2 T=  7 LE-DUP -1 T=
-6 5 LE-IF -1 T=  -6 LE-IF5 -1 T=
5 5 LE-IF -1 T=  5 LE-IF5 -1 T=
9 5 LE-IF 100 T=  9 LE-IF5 100 T=
s" the flag of `>`" T-LABEL
$8000000000000000 0 62 GT-CASE
-1 1 60 GT-CASE
0 3 56 GT-CASE
1 7 48 GT-CASE
5 15 32 GT-CASE
$7FFFFFFFFFFFFFFF 31 0 GT-CASE
-1 GT-SAME 0 T=  -1 GT-DUP 0 T=
7 GT-SAME 0 T=  7 GT-DUP 0 T=
-6 5 GT-IF 100 T=  -6 GT-IF5 100 T=
5 5 GT-IF 100 T=  5 GT-IF5 100 T=
9 5 GT-IF -1 T=  9 GT-IF5 -1 T=
s" the flags of `0=` and `0<`" T-LABEL
0 ZEQ -1 T=  0 ZEQ-K -1 T=  0 ZLT 0 T=  0 ZLT-K 0 T=
1 ZEQ 0 T=  1 ZEQ-K 0 T=  1 ZLT 0 T=  1 ZLT-K 0 T=
-1 ZEQ 0 T=  -1 ZEQ-K 0 T=  -1 ZLT -1 T=  -1 ZLT-K -1 T=
$8000000000000000 ZEQ 0 T=  $8000000000000000 ZEQ-K 0 T=  $8000000000000000 ZLT -1 T=  $8000000000000000 ZLT-K -1 T=
$7FFFFFFFFFFFFFFF ZEQ 0 T=  $7FFFFFFFFFFFFFFF ZEQ-K 0 T=  $7FFFFFFFFFFFFFFF ZLT 0 T=  $7FFFFFFFFFFFFFFF ZLT-K 0 T=

;package

5 3 <= TFALSE
-7 abs 7 T=
3 7 min 3 T=
3 7 max 7 T=
1 2 3 4 2swap 2 T= 1 T= 4 T= 3 T=
1 2 3 4 2over 2 T= 1 T= 4 T= 3 T= 2 T= 1 T=
depth 0 T=
1 2 depth 2 T= 2 T= 1 T=
: TDEPTH ( i64 i64 -- i64 i64 n ) depth ;
3 4 TDEPTH 2 T= 4 T= 3 T=
8 cell+ 16 T=
8 char+ 9 T=
8 chars 8 T=
depth 0 T=
1 2 3 depth nip nip nip 3 T=

: TIF ( n -- n ) dup 5 > if drop 99 else 1 + then ;
3 TIF 4 T=
9 TIF 99 T=
: TLOOP ( -- n ) 0 begin 1 + dup 10 >= until ;
TLOOP 10 T=
: TDO ( -- n ) 0 5 0 do i + loop ;
TDO 10 T=
: TQDO ( -- n ) 0 3 3 ?do 1 + loop ;
TQDO 0 T=
: TPLOOP ( -- n ) 0 10 0 do 1 + 2 +loop ;
TPLOOP 5 T=
: TJ ( -- n ) 0 3 0 do 4 0 do j + loop loop ;
TJ 12 T=
: TLEAVE ( -- n ) 0 10 0 do 1 + dup 4 = if leave then loop ;
TLEAVE 4 T=
: TCASE ( n -- n )
   case
      1 of 10 endof
      2 of 20 endof
      30 swap
   endcase ;
1 TCASE 10 T=
2 TCASE 20 T=
9 TCASE 30 T=
: TNESTCASE ( n n -- n ) {: inner:n outer:n :}
   outer case
      1 of inner case 5 of 15 endof 16 swap endcase endof
      2 of 20 endof
      99 swap
   endcase ;
5 1 TNESTCASE 15 T=
4 1 TNESTCASE 16 T=
0 2 TNESTCASE 20 T=
9 3 TNESTCASE 99 T=
KERNEL: TKERNEL-INC ( n -- n ) 1+ ;
8 TKERNEL-INC 9 T=

\ target predicates must be real executable booleans, not trusted signature stubs
: TOS-COUNT ( -- n )
   0
   HB-TARGET-LINUX? if 1 + then
   HB-TARGET-MACOS? if 1 + then
   HB-TARGET-WINDOWS? if 1 + then ;
TOS-COUNT 1 T=
: TARCH-COUNT ( -- n )
   0
   HB-TARGET-ARM64? if 1 + then
   HB-TARGET-X86-64? if 1 + then
   HB-TARGET-WASM? if 1 + then ;
TARCH-COUNT 1 T=

: TRS ( -- n ) 1 2 >r 10 + r> + ;
TRS 13 T=
: TRS2 ( -- n ) 1 2 2>r 10 2r> + + ;
TRS2 13 T=
: TRS2@ ( -- n ) 1 2 2>r 2r@ + 2r> + + ;
TRS2@ 6 T=
: TEXIT ( n -- n ) dup 5 > if drop 99 exit then 1 + ;
3 TEXIT 4 T=
7 TEXIT 99 T=
: FIB ( n -- n ) dup 2 < if drop 1 exit then dup 1- recurse swap 2 - recurse + ;
10 FIB 89 T=

: TLOC ( n n -- n ) {: a:n b:n :} a b + ;
3 4 TLOC 7 T=
: TLOC-LIVE-SHADOW ( n -- n )
   {: v:n :}
   v 0 > if
      1 0= {: v:bool :}
      v if 1 else 2 then
   else 0 then ;
s" innermost live local wins" T-LABEL
5 TLOC-LIVE-SHADOW 2 T=
: TLOC-LIVE-CONTROL ( n -- n )
   {: v:n :}
   v 0 > if
      1 0= {: inner:bool :}
      inner if 1 else 2 then
   else 0 then ;
s" unshadowed nested local control" T-LABEL
5 TLOC-LIVE-CONTROL 2 T=
: TLOC-IF ( n bool -- n )
   if {: x:n :} x else drop 0 then ;
7 0 0= TLOC-IF 7 T=
7 0 0= 0= TLOC-IF 0 T=
: TLOC-GUARD ( n -- n )
   dup 0 < if drop 99 exit then
   {: x:n :} x 1 + ;
4 TLOC-GUARD 5 T=
-1 TLOC-GUARD 99 T=
: TLOC-DO ( -- n )
   0 4 0 do i {: x:n :} x + loop ;
TLOC-DO 6 T=
: TLOC-LEAVE ( n -- n )
   {: base:n :}
   0 5 0 do
      i {: x:n :}
      x 2 = if leave then
      x +
   loop
   base + ;
10 TLOC-LEAVE 11 T=
: TLOC-CASE ( n -- n )
   case
      1 of 10 {: x:n :} x 1 + endof
      2 of 20 {: y:n :} y 1 + endof
      30 swap
   endcase ;
1 TLOC-CASE 11 T=
2 TLOC-CASE 21 T=
3 TLOC-CASE 30 T=
: TLOC-SHADOW ( n bool -- n )
   if {: drop:n :} drop else drop 0 then ;
7 0 0= TLOC-SHADOW 7 T=
7 0 0= 0= TLOC-SHADOW 0 T=

: CONST ( n -- ) create , does> ( -- n ) @ ;
5 CONST FIVE
FIVE 5 T=
: ARR ( n -- ) create cells allot does> ( n -- ^a ) swap cells + ;
4 ARR A4
7 2 A4 !
2 A4 @ 7 T=
here 3 over c! 65 over 1 + c! 66 over 2 + c! count STR:LEN 3 T=
here 10 over ! 5 over +! @ 15 T=

create TESC-S-WANT
   $41 c, $5C c, $42 c, $22 c, $0A c, $09 c, $0D c, $00 c, $41 c,
: TESC-S-WANT$ ( -- str )
   TESC-S-WANT 9 >str ;
: TESC-S-COMPILED$ ( -- str )
   S\" A\\B\"\n\t\r\z\x41" ;
S\" A\\B\"\n\t\r\z\x41" TESC-S-WANT$ T$=
TESC-S-COMPILED$ TESC-S-WANT$ T$=

create TESC-S-MULTILINE-WANT
   $7B c, $0A c, $20 c, $22 c, $6B c, $22 c, $3A c,
   $20 c, $22 c, $76 c, $22 c, $0A c, $7D c, $0A c,
: TESC-S-MULTILINE-WANT$ ( -- str )
   TESC-S-MULTILINE-WANT 14 >str ;
: TESC-S-MULTILINE$ ( -- str )
   S\" {
 \"k\": \"v\"
}
" ;
TESC-S-MULTILINE$ TESC-S-MULTILINE-WANT$ T$=

create TESC-C-WANT
   $41 c, $22 c, $0A c, $42 c,
: TESC-C-WANT$ ( -- str )
   TESC-C-WANT 4 >str ;
: TESC-C-COMPILED$ ( -- str )
   C\" A\q\n\x42" count ;
C\" A\q\n\x42" count TESC-C-WANT$ T$=
TESC-C-COMPILED$ TESC-C-WANT$ T$=

: TQ1 ( -- n ) 5 [: 1 + ;] execute ;
TQ1 6 T=
: TDIP ( -- n ) 10 3 [: 2 * ;] DIP + ;
TDIP 23 T=
: TKEEP ( -- n ) 7 [: 1+ ;] KEEP + ;
TKEEP 15 T=
: TBI ( -- n ) 5 [: 1+ ;] [: 2 * ;] BI + ;
TBI 16 T=
: TTRI ( -- n ) 3 [: 1+ ;] [: 2 * ;] [: 3 + ;] TRI + + ;
TTRI 16 T=
: TTIMES ( -- n ) 0 5 [: 1+ ;] TIMES ;
TTIMES 5 T=
create IARR 3 cells allot
1 IARR !  2 IARR cell+ !  3 IARR cell+ cell+ !
: TFOLD ( -- n ) IARR 3 0 [: + ;] FOLD ;
TFOLD 6 T=
: TMAP ( -- ) IARR 3 [: 1+ ;] MAP ;
TMAP
TFOLD 9 T=
: T-CHECK-REJECTS ( str -- )
   dup T-LABEL
   CHECK-QUIET-CANDIDATE! 0 T= ;

: T-CHECK-PASSES ( str -- )
   dup T-LABEL
   CHECK! -1 T= ;

: TC-DIAG-OFF ( -- )
   REJECTION:QUIET@ 1 + REJECTION:QUIET! ;
: TC-DIAG-ON ( -- )
   REJECTION:QUIET@ 1 - REJECTION:QUIET! ;
s" A ( n -- n ) 1+" CHECK-CANDIDATE! -1 T=
s" A ( n -- n ) dup drop" CHECK-CANDIDATE! -1 T=
TC-DIAG-OFF
s" A ( n -- n n ) drop" CHECK-CANDIDATE! 0 T=
TC-DIAG-ON
s" T-CAND-THROW ( n -- n ) dup 0 < if 1 throw then" CHECK-CANDIDATE! -1 T=
TC-DIAG-OFF
s" I ( -- )" CHECK-CANDIDATE! 0 T=
s" 12 ( -- )" CHECK-CANDIDATE! 0 T=
TC-DIAG-ON
\ The T-* boundary words below are global definitions. Each is a real word with
\ its effect, a checked stub or a `defer`: no body runs and no defer is set,
\ since every case hands the checker a candidate that names them. They are
\ global because the suite tests genuine global top level.
: T-SCV ( n -- n ) drop 0 ;
s" candidate shadow of a word certifies" T-LABEL
s" T-SCV ( -- n ) 5" CHECK-QUIET-CANDIDATE! -1 T=
s" pre-candidate effect restored after scope" T-LABEL
s" COK-SCV-BACK ( n -- n ) T-SCV" CHECK-QUIET-CANDIDATE! -1 T=
s" candidate shadow effect does not leak" T-LABEL
s" CBAD-SCV-LEAK ( -- n ) T-SCV" CHECK-QUIET-CANDIDATE! 0 T=
: T-CTV ( -- ) ;
s" candidate no-return redefinition certifies" T-LABEL
s" T-CTV ( -- ) 1 throw" CHECK-QUIET-CANDIDATE! -1 T=
s" ctl flags rolled back with the scope" T-LABEL
s" COK-CTV-LIVE ( -- n ) T-CTV 5" CHECK-QUIET-CANDIDATE! -1 T=
: T-PRESO ( -- n ) 0 ;
package ES-PRES
: T-PRESO ( -- n n ) 1 2 ;
public
: ES-PRES-PUB ( -- n ) 7 ;
private
s" private shadows global inside the package" T-LABEL
s" COK-PRES-PRIV ( -- n n ) T-PRESO" CHECK-QUIET-CANDIDATE! -1 T=
s" global effect hidden inside the package" T-LABEL
s" CBAD-PRES-GLOB ( -- n ) T-PRESO" CHECK-QUIET-CANDIDATE! 0 T=
s" public resolves unqualified inside the package" T-LABEL
s" COK-PRES-PUB-IN ( -- n ) ES-PRES-PUB" CHECK-QUIET-CANDIDATE! -1 T=
;package
s" global effect restored outside the package" T-LABEL
s" COK-PRES-GLOB ( -- n ) T-PRESO" CHECK-QUIET-CANDIDATE! -1 T=
s" private entry does not resolve qualified" T-LABEL
s" CUNK-PRES-QUAL-PRIV ( -- n n ) ES-PRES:T-PRESO" CHECK-QUIET-CANDIDATE! 0 T=
s" public resolves qualified outside the package" T-LABEL
s" COK-PRES-QUAL ( -- n ) ES-PRES:ES-PRES-PUB" CHECK-QUIET-CANDIDATE! -1 T=
s" public does not resolve bare outside the package" T-LABEL
s" CUNK-PRES-BARE ( -- n ) ES-PRES-PUB" CHECK-QUIET-CANDIDATE! 0 T=

\ ---- what the ENGINE's name lookup resolves ---------------------------------
\ References differ from definitions only in case, which the dictionary folds.
256 constant ES-NAME-CAP
: ES-NAME-READ ( -- n ) ES-NAME-CAP ;

package ES-RESO

2 constant ES-NAME-CAP
: ES-RES-PRIV ( -- n ) 5 ;

s" engine resolution: shadow did not reach the compiled reader" T-LABEL
ES-NAME-READ 256 T=

s" engine resolution: private tail beats the global one" T-LABEL
ES-NAME-CAP 2 T=
s" engine resolution: private tail resolves bare in the package" T-LABEL
ES-RES-PRIV 5 T=

public

: ES-RES-PUB ( -- n ) 4 ;

s" engine resolution: private tail still beats the global one in public" T-LABEL
ES-NAME-CAP 2 T=
s" engine resolution: public tail resolves bare in the package" T-LABEL
ES-RES-PUB 4 T=

: ES-RES-U ( -- n ) 1 ;
undefine ES-RES-U
: ES-RES-U ( -- n ) 2 ;
s" engine resolution: a retired tail gives way to its replacement" T-LABEL
ES-RES-U 2 T=

;package

s" engine resolution: the global tail is back outside the package" T-LABEL
ES-NAME-CAP 256 T=
s" engine resolution: the reference spelling is case-folded" T-LABEL
es-name-cap 256 T=
Es-Name-Cap 256 T=
s" engine resolution: a qualified tail names the public entry" T-LABEL
ES-RESO:ES-RES-PUB 4 T=
s" engine resolution: qualifier and tail fold independently" T-LABEL
es-reso:ES-RES-PUB 4 T=
ES-RESO:es-res-pub 4 T=
es-reso:es-res-pub 4 T=

package ES-RES-REJECT

public

\ The status an undefined word's rejection stops with, which inside
\ evaluate-closed arrives as a catchable throw of the same code.
70 constant UNDEFINED

: OUTCOME ( str -- n ) {: src:str :}
   [: src evaluate-closed ;] catch ;

\ OUTCOME with the records it prints captured, however quiet the caller is.
: CAPTURED ( str -- n ) {: src:str :}
   REJECTION:QUIET@ {: q:n :}
   0 REJECTION:QUIET!  REJECTION:CAPTURE
   src OUTCOME
   REJECTION:BUFFER-OFF  q REJECTION:QUIET! ;
\ Whether the captured records hold the text.
: HAS ( str -- ) {: want:str :}
   REJECTION:BUFFER$ want STR:CONTAINS? TTRUE ;

;package

REJECTION:QUIET@ 1 + REJECTION:QUIET!
s" engine resolution: an accepted source is the control" T-LABEL
s" : ES-RES-CONTROL ( -- n ) ES-NAME-CAP ;" ES-RES-REJECT:OUTCOME 0 T=
s" engine resolution: the control resolved the global entry" T-LABEL
ES-RES-CONTROL 256 T=
s" engine resolution: a public tail is rejected bare outside" T-LABEL
s" : ES-RES-P1 ( -- n ) ES-RES-PUB ;" ES-RES-REJECT:CAPTURED ES-RES-REJECT:UNDEFINED T=
s" error[E-UNDEFINED]" ES-RES-REJECT:HAS  REJECTION:BUFFER$ s" engine-suite.f" 39 s" : ES-RES-P1 ( -- n ) ES-RES-PUB ;" T-PLACED
s" engine resolution: a private tail is rejected qualified" T-LABEL
s" : ES-RES-P2 ( -- n ) ES-RESO:ES-RES-PRIV ;" ES-RES-REJECT:CAPTURED ES-RES-REJECT:UNDEFINED T=
s" error[E-UNDEFINED]" ES-RES-REJECT:HAS  REJECTION:BUFFER$ s" engine-suite.f" 48 s" : ES-RES-P2 ( -- n ) ES-RESO:ES-RES-PRIV ;" T-PLACED
s" engine resolution: a private tail is rejected bare outside" T-LABEL
s" : ES-RES-P3 ( -- n ) ES-RES-PRIV ;" ES-RES-REJECT:CAPTURED ES-RES-REJECT:UNDEFINED T=
s" error[E-UNDEFINED]" ES-RES-REJECT:HAS  REJECTION:BUFFER$ s" engine-suite.f" 40 s" : ES-RES-P3 ( -- n ) ES-RES-PRIV ;" T-PLACED
s" engine resolution: an unknown package qualifier is rejected" T-LABEL
s" : ES-RES-P4 ( -- n ) ES-NO-SUCH-PKG:ES-NAME-CAP ;" ES-RES-REJECT:CAPTURED ES-RES-REJECT:UNDEFINED T=
s" error[E-UNDEFINED]" ES-RES-REJECT:HAS  REJECTION:BUFFER$ s" engine-suite.f" 55 s" : ES-RES-P4 ( -- n ) ES-NO-SUCH-PKG:ES-NAME-CAP ;" T-PLACED
s" engine resolution: a duplicate tail is rejected case-folded" T-LABEL
REJECTION:QUIET@ 1 - REJECTION:QUIET!  REJECTION:CAPTURE
s" 9 constant es-name-cap" ES-RES-REJECT:OUTCOME 70 T=
REJECTION:BUFFER$ s" error[E-DUPLICATE-DEFINITION]" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF  REJECTION:QUIET@ 1 + REJECTION:QUIET!
s" engine resolution: the global entry survived the rejections" T-LABEL
ES-NAME-CAP 256 T=
s" evaluate: a computed 0 throw is rejected as E-THROW-ZERO" T-LABEL
s" 5 5 - throw" ES-RES-REJECT:OUTCOME E-THROW-ZERO T=
variable ES-EVAL-AFTER
: ES-EVAL-SKIPS ( -- n )
   0 ES-EVAL-AFTER !
   [: s" 5 5 - throw" evaluate-closed  1 ES-EVAL-AFTER ! ;] catch drop
   ES-EVAL-AFTER @ ;
s" evaluate: a 0 throw skips the rest of the caller's quotation" T-LABEL
ES-EVAL-SKIPS 0 T=
s" evaluate: a throw after the 0 throws answers its code" T-LABEL
s" 7 throw" ES-RES-REJECT:OUTCOME 7 T=
REJECTION:QUIET@ 1 - REJECTION:QUIET!

\ mid-body ( ... ) comments are comments, never a second signature.
s" CBAD-SIG-TRAIL ( n -- n ) dup dup ( n -- n )" T-CHECK-REJECTS
s" CBAD-SIG-MID ( n -- n ) dup ( n -- n ) dup" T-CHECK-REJECTS
s" COK-SIG-MID-COMMENT ( n -- n ) dup ( scratch note ) drop" T-CHECK-PASSES
s" sigless-mid-comment certifies" T-LABEL
s" COK-SIGLESS-MID-COMMENT dup ( n -- n ) drop" CHECK-QUIET-CANDIDATE! -1 T=
\ escaped-string payloads: the checker accepts exactly the engine's escape set
\ and rejects what the load path rejects.
s\" COK-ESC-GOOD ( -- str ) s\\\" a\\n b\\\\ c\\\" d\\x41 e\\XaF f\\q g\\z\" " T-CHECK-PASSES
s\" CBAD-ESC-LETTER ( -- str ) s\\\" bad\\g\" " T-CHECK-REJECTS
s\" CBAD-ESC-HEX ( -- str ) s\\\" bad\\xZZ\" " T-CHECK-REJECTS
s\" CBAD-ESC-HEX-SHORT ( -- str ) s\\\" bad\\x4\" " T-CHECK-REJECTS
s\" CBAD-ESC-UNTERMINATED ( -- str ) s\\\" no end" T-CHECK-REJECTS
\ A pointer's pointee element type is invariant: the u8->cell/u32 integer
\ widening that applies to top-level scalar cells must NOT apply inside a ptr.
s" COK-PTR-ADD ( ^a n -- ^a ) +" T-CHECK-PASSES
s" COK-PTR-ADD-REV ( n ^a -- ^a ) +" T-CHECK-PASSES
s" COK-PTR-SUB ( ^a n -- ^a ) -" T-CHECK-PASSES
s" COK-PTR-DIFF ( ^a ^a -- n ) -" T-CHECK-PASSES
s" COK-PTR-CELLPLUS ( ^a -- ^a ) cell+" T-CHECK-PASSES
s" COK-PTR-CHARPLUS ( ^a -- ^a ) char+" T-CHECK-PASSES
s" COK-PTR-BYTEADD ( ^u8 n -- ^u8 ) +" T-CHECK-PASSES
s" COK-PTR-VIEW ( ^a -- ^u8 ) BYTE-VIEW" T-CHECK-PASSES
s" COK-PTR-SAME-EQ ( ^u8 ^u8 -- bool ) =" T-CHECK-PASSES
s" COK-PTR-SCALAR-WIDEN ( u8 -- cell )" T-CHECK-PASSES
s" CBAD-PTR-ADD-PP ( ^a ^a -- ^a ) +" T-CHECK-REJECTS
s" CBAD-PTR-WIDEN-CELL ( ^u8 -- ^cell )" T-CHECK-REJECTS
s" CBAD-PTR-WIDEN-U32 ( ^u8 -- ^u32 )" T-CHECK-REJECTS
s" CBAD-PTR-WIDEN-NEST ( ^^u8 -- ^^cell )" T-CHECK-REJECTS
s" CBAD-PTR-UNIFY-EQ ( ^u8 ^cell -- bool ) =" T-CHECK-REJECTS
s" CBAD-PTR-UNIFY-EQ-REV ( ^cell ^u8 -- bool ) =" T-CHECK-REJECTS
s" CBAD-PTR-CELL-ON-BYTE ( ^u8 -- n ) @" T-CHECK-REJECTS
\ A head accessor declared ( -- ^u8 ) whose caller stores a cell with
\ `0 WORD !` must reject, because `!` requires a ^a target.
s" CBAD-PTR-CELL-STORE-ON-BYTE ( ^u8 -- ) 0 swap !" T-CHECK-REJECTS
s" COK-PTR-CELL-STORE ( ^n -- ) 0 swap !" T-CHECK-PASSES
TYPED-VARIABLE ESB-BYTE-P ^u8
: ESB-BYTE-HEAD ( -- ^u8 ) ESB-BYTE-P @ ;
s" CBAD-USIGS-BYTE-STORE ( -- ) 0 ESB-BYTE-HEAD !" T-CHECK-REJECTS
\ REC-SIG rejection is certified-but-unrecorded and must say which word and why.
: T-CHECK-SAYS ( str str -- )
   {: src:str want:str :}
   REJECTION:CAPTURE
   src T-LABEL
   src CHECK-CANDIDATE! 0 T=
   REJECTION:BUFFER$ want STR:CONTAINS? TTRUE
   REJECTION:BUFFER-OFF ;
\ An effect's text renders quotation effects to EFFECT-DEPTH-MAX levels, so a
\ quot nested past a diagnostic's budget still records.
REJECTION:CAPTURE
s" quot nested past the diagnostic budget certifies" T-LABEL
s" RSQ7 [: [: [: [: [: [: [: ;] ;] ;] ;] ;] ;] ;]" CHECK-CANDIDATE! -1 T=
s" quot nested past the diagnostic budget records" T-LABEL
REJECTION:BUFFER$ s" effect not recorded" STR:CONTAINS? TFALSE
\ Past its 23 letters an effect's text names a type variable or binder by its
\ ordinal, so a word with any number of names records.
defer T-V14 ( -- a b c d e g h i j k l m o p )
\ A caller of an unrecorded word is E-UNDEFINED, so RSV28C and RSB24C certify
\ only when RSV28 and RSB24 recorded.
: RSV28 T-V14 T-V14 ;
s" a caller of RSV28 calls the recorded word" T-LABEL
s" RSV28C RSV28" CHECK-QUIET-CANDIDATE! -1 T=
: T-FQ ( forall<p,[ read-view<p,p,u8> -- ]> -- ) drop ;
: T-D23 ( a b c d e g h i j k l m o p q s t u v w x y z -- )
   drop drop drop drop drop drop drop drop drop drop drop drop
   drop drop drop drop drop drop drop drop drop drop drop ;
: RSB24 T-FQ T-D23 ;
s" a caller of RSB24 calls the recorded word" T-LABEL
s" RSB24C RSB24" CHECK-QUIET-CANDIDATE! -1 T=
defer T-Q23 ( -- [ a b c d e g h i j k l m o p q s t u v w x y z -- ] )
: RSQ276 T-Q23 T-Q23 T-Q23 T-Q23 T-Q23 T-Q23 T-Q23 T-Q23 T-Q23 T-Q23 T-Q23 T-Q23 ;
s" a caller of RSQ276 calls the recorded word" T-LABEL
s" RSQ276C RSQ276" CHECK-QUIET-CANDIDATE! -1 T=
\ RSV46's effect names 23 of its type variables by their ordinals, so the help
\ for a body that leaves them offers no declaration.
defer T-V23 ( -- a b c d e g h i j k l m o p q s t u v w x y z )
: RSV46 T-V23 T-V23 ;
REJECTION:CAPTURE
s" a body leaving numbered type variables rejects" T-LABEL
s" RSV46C ( -- ) RSV46" CHECK-CANDIDATE! 0 T=
s" its help leaves nothing" T-LABEL
REJECTION:BUFFER$ S\" = help: leave nothing after `RSV46`\n" STR:CONTAINS? TTRUE
s" its help offers no declaration" T-LABEL
REJECTION:BUFFER$ s" or declare" STR:CONTAINS? TFALSE
REJECTION:CAPTURE
\ RSN7's effect nests quotations past the depth a diagnostic renders, so its
\ text holds `?` and the help for a body that leaves it offers no declaration.
defer T-NEST7 ( -- [ -- [ -- [ -- [ -- [ -- [ -- [ -- ] ] ] ] ] ] ] )
: RSN7 T-NEST7 ;
s" a body leaving an unsaid effect rejects" T-LABEL
s" RSN7C ( -- ) RSN7" CHECK-CANDIDATE! 0 T=
s" its help leaves nothing" T-LABEL
REJECTION:BUFFER$ S\" = help: leave nothing after `RSN7`\n" STR:CONTAINS? TTRUE
s" its help offers no declaration of the unsaid effect" T-LABEL
REJECTION:BUFFER$ s" or declare" STR:CONTAINS? TFALSE
\ RSF33's inferred effect nests one binder per call of T-UN, 33 in all, and is
\ recorded.
defer T-MK ( -- a )
: T-UN ( forall<p,[ a -- ]> -- a ) drop T-MK ;
REJECTION:CAPTURE
: RSF33 T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN T-UN ;
s" 33 nested binders: the effect is recorded" T-LABEL
REJECTION:BUFFER$ s" W-EFFECT-NOT-RECORDED" STR:CONTAINS? TFALSE
REJECTION:BUFFER-OFF
s" a caller of 33 nested binders certifies" T-LABEL
s" RSF33C ( -- ) [: drop ;] RSF33 drop" CHECK-QUIET-CANDIDATE! -1 T=
REJECTION:CAPTURE
\ T-WIDE's inferred effect holds a stale cell, which no effect text can say.
defer T-ST ( -- n )
s" a stale cell certifies" T-LABEL
s" T-WIDE [: T-ST ;] catch" CHECK-CANDIDATE! -1 T=
s" a stale cell: the warning names the word and the reason" T-LABEL
REJECTION:BUFFER$ s" warning[W-EFFECT-NOT-RECORDED]: the effect of `T-WIDE`" STR:CONTAINS? TTRUE
REJECTION:BUFFER$ s" = reason: a cell `catch` may have overwritten, in inferred effect" STR:CONTAINS? TTRUE
s" a stale cell: the help binds a local, never declares" T-LABEL
REJECTION:BUFFER$ s" = help: bind the value to a local before the `catch`" STR:CONTAINS? TTRUE
REJECTION:BUFFER$ s" declare the stack effect" STR:CONTAINS? TFALSE
REJECTION:BUFFER-OFF
\ TRB-W holds 1100 values beside a quotation that drops 1100, which the checker
\ admits: its effect text says every value, declared or inferred.
16384 constant TRB-CAP
create TRB-BUF TRB-CAP allot
variable TRB-U
: TRB+ ( str -- ) {: s:str :}
   TRB-U @ s STR:LEN + TRB-CAP > if
      s" engine-suite: generated definition too long" EXIT-STATUS:FAILURE die
   then
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@  over TRB-U @ + TRB-BUF + c!  1 +
   repeat drop
   TRB-U @ s STR:LEN + TRB-U ! ;
: TRB-N+ ( str n -- ) {: s:str n:n :}  n 0 ?do s TRB+ loop ;
: TRB-BODY ( -- )  s" 1 " 1100 TRB-N+  s" [: " TRB+  s" drop " 1100 TRB-N+  s" ;] ;" TRB+ ;
: TRB$ ( -- str ) TRB-BUF TRB-U @ >str ;
0 TRB-U !  s" : TRB-W " TRB+  TRB-BODY
s" 1100 values beside a quotation: the inferred effect is recorded" T-LABEL
TRB$ ES-RES-REJECT:CAPTURED 0 T=
REJECTION:BUFFER$ s" W-EFFECT-NOT-RECORDED" STR:CONTAINS? TFALSE
s" a caller of 1100 values beside a quotation checks" T-LABEL
s" : TRB-C TRB-W 2drop ;" ES-RES-REJECT:OUTCOME 0 T=
0 TRB-U !  s" : TRB-WD ( -- " TRB+  s" n " 1100 TRB-N+  s" [ " TRB+  s" n " 1100 TRB-N+
s" -- ] ) " TRB+  TRB-BODY
s" 1100 values beside a quotation, declared: loads with no diagnostic" T-LABEL
TRB$ ES-RES-REJECT:CAPTURED 0 T=
REJECTION:BUFFER$ STR:LEN 0 T=
\ RSA27's effect holds 27 fresh identities of one name: the 27th is named by
\ a decimal past z, `fresh-extent-a-26`, and the effect is recorded.
defer T-MK27 ( -- span<space-global,f32,fresh-extent-a> )
REJECTION:CAPTURE
: RSA27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 T-MK27 ;
s" 27 fresh atoms of one name: the effect is recorded" T-LABEL
REJECTION:BUFFER$ s" W-EFFECT-NOT-RECORDED" STR:CONTAINS? TFALSE
REJECTION:BUFFER-OFF
s" a caller of 27 fresh atoms certifies" T-LABEL
s" RSA27C ( -- ) RSA27 drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop" CHECK-QUIET-CANDIDATE! -1 T=
\ T-RQ's effect names 28 rows, the two past Z as `$26` and `$27`.
REJECTION:CAPTURE
: T-RQ [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] [: dup ;] ;
s" 28 named rows: the effect is recorded" T-LABEL
REJECTION:BUFFER$ s" W-EFFECT-NOT-RECORDED" STR:CONTAINS? TFALSE
REJECTION:BUFFER-OFF
s" a caller of T-RQ calls the recorded word" T-LABEL
s" T-RQC ( -- ) T-RQ drop drop drop drop drop drop drop drop drop drop drop drop drop drop" CHECK-QUIET-CANDIDATE! -1 T=
\ T-RR's effect shares each of 27 rows between two quotations, so a declaration
\ must name the 27th as `$26`, which no source signature spells.
defer T-QR ( -- [ A -- A n ] [ A n -- A ] )
: T-RR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR T-QR ;
REJECTION:CAPTURE
s" a body leaving rows past Z rejects" T-LABEL
s" T-RRL ( -- ) T-RR" CHECK-CANDIDATE! 0 T=
s" its help leaves nothing" T-LABEL
REJECTION:BUFFER$ S\" = help: leave nothing after `T-RR`\n" STR:CONTAINS? TTRUE
s" its help offers no declaration of rows past Z" T-LABEL
REJECTION:BUFFER$ s" or declare" STR:CONTAINS? TFALSE
REJECTION:BUFFER-OFF
s" a source signature cannot name a type variable by its ordinal" T-LABEL
s" RSO23 ( 23 -- 23 )" CHECK-QUIET-CANDIDATE! -1 = TFALSE
s" recurse against declared sig certifies" T-LABEL
s" CREC-OK ( n -- n ) dup 2 < if drop 1 exit then 1 - recurse 1 +" CHECK-QUIET-CANDIDATE! -1 T=
s" wrong-effect recursion rejects" T-LABEL
s" CREC-BAD ( n -- n ) dup recurse" CHECK-QUIET-CANDIDATE! 0 T=
s" sig-less recursion stays uncheckable" T-LABEL
s" CREC-SIGLESS dup recurse" CHECK-QUIET-CANDIDATE! 1 T=
\ An effect's text longer than the first render buffer, about 18 KB, records.
VALUE-RECORD rsw3-wide-value-rec f10aaaaaaaaaaaaa n f11aaaaaaaaaaaaa n f12aaaaaaaaaaaaa n f13aaaaaaaaaaaaa n f14aaaaaaaaaaaaa n f15aaaaaaaaaaaaa n f16aaaaaaaaaaaaa n f17aaaaaaaaaaaaa n f18aaaaaaaaaaaaa n f19aaaaaaaaaaaaa n f20aaaaaaaaaaaaa n f21aaaaaaaaaaaaa n f22aaaaaaaaaaaaa n f23aaaaaaaaaaaaa n f24aaaaaaaaaaaaa n f25aaaaaaaaaaaaa n f26aaaaaaaaaaaaa n f27aaaaaaaaaaaaa n f28aaaaaaaaaaaaa n f29aaaaaaaaaaaaa n f30aaaaaaaaaaaaa n f31aaaaaaaaaaaaa n f32aaaaaaaaaaaaa n f33aaaaaaaaaaaaa n f34aaaaaaaaaaaaa n f35aaaaaaaaaaaaa n f36aaaaaaaaaaaaa n f37aaaaaaaaaaaaa n f38aaaaaaaaaaaaa n f39aaaaaaaaaaaaa n f40aaaaaaaaaaaaa n f41aaaaaaaaaaaaa n f42aaaaaaaaaaaaa n f43aaaaaaaaaaaaa n f44aaaaaaaaaaaaa n f45aaaaaaaaaaaaa n f46aaaaaaaaaaaaa n f47aaaaaaaaaaaaa n f48aaaaaaaaaaaaa n f49aaaaaaaaaaaaa n f50aaaaaaaaaaaaa n f51aaaaaaaaaaaaa n f52aaaaaaaaaaaaa n f53aaaaaaaaaaaaa n f54aaaaaaaaaaaaa n f55aaaaaaaaaaaaa n f56aaaaaaaaaaaaa n f57aaaaaaaaaaaaa n f58aaaaaaaaaaaaa n f59aaaaaaaaaaaaa n f60aaaaaaaaaaaaa n f61aaaaaaaaaaaaa n f62aaaaaaaaaaaaa n f63aaaaaaaaaaaaa n f64aaaaaaaaaaaaa n f65aaaaaaaaaaaaa n f66aaaaaaaaaaaaa n f67aaaaaaaaaaaaa n f68aaaaaaaaaaaaa n f69aaaaaaaaaaaaa n END-VALUE-RECORD
: RSW3 ( rsw3-wide-value-rec rsw3-wide-value-rec rsw3-wide-value-rec -- rsw3-wide-value-rec rsw3-wide-value-rec rsw3-wide-value-rec ) ;
s" a caller of a word whose facts text passes 16 KB calls the recorded word" T-LABEL
s" RSW3C RSW3" CHECK-QUIET-CANDIDATE! -1 T=
: x: ( -- n ) 0 ;
: ::x ( -- n ) 0 ;
\ The qualified case names a real public word: a candidate binds the record the
\ engine's lookup binds.
package TQ
public
: TAIL ( -- n ) 0 ;
;package
s" double-colon token rejects" T-LABEL
s" CBAD-QUAL-DOUBLE ( -- n ) a:b:c" CHECK-QUIET-CANDIDATE! 0 T=
s" trailing-second-colon token rejects" T-LABEL
s" CBAD-QUAL-TRAIL ( -- n ) a:b:" CHECK-QUIET-CANDIDATE! 0 T=
s" edge-colon names stay ordinary" T-LABEL
s" COK-QUAL-EDGE ( -- n n ) x: ::x" CHECK-QUIET-CANDIDATE! -1 T=
s" single-colon qualified resolves" T-LABEL
s" COK-QUAL-ONE ( -- n ) TQ:TAIL" CHECK-QUIET-CANDIDATE! -1 T=
: ES-JSON-DIAGS! ( bool -- ) REJECTION:JSON! ;
REJECTION:CAPTURE
0 0= ES-JSON-DIAGS!
s" qualified diag verdict" T-LABEL
s" CBAD-QUAL-DIAG ( -- n ) a:b:c" CHECK-CANDIDATE! 0 T=
0 0= 0= ES-JSON-DIAGS!
s" qualified diag code" T-LABEL
REJECTION:BUFFER$ s" E-BAD-QUALIFIED" STR:CONTAINS? TTRUE
s" qualified diag token" T-LABEL
REJECTION:BUFFER$ s" a:b:c" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
: T-PHASE-ID ( img -- img ) ;
s" COK-PHASE-ID ( img -- img ) T-PHASE-ID" T-CHECK-PASSES
s" CBAD-PHASE-BORROW ( -- ) T-PHASE-ID" T-CHECK-REJECTS
: T-ASM-CODE ( -- asm ) ASM-PHASE ;
: T-BUILD-IMAGE ( asm -- img ) ASM-DROP IMG-PHASE ;
: T-CODESIG2 ( img -- img ) ;
: T-BUILD-SNAP-HDR ( n -- snap n ) drop SNAP-PHASE 0 ;
: T-SNAP-EXTRA-PTR ( -- ^u8 ) NULL-PTR BYTE-VIEW ;
: T-SNAP-EXTRA-SIZE ( -- n ) 0 ;
s" COK-BUILD-IMAGE ( -- img ) T-ASM-CODE T-BUILD-IMAGE" T-CHECK-PASSES
s" COK-CODESIG2 ( -- img ) T-ASM-CODE T-BUILD-IMAGE T-CODESIG2" T-CHECK-PASSES
s" COK-SNAP-HDR ( n -- snap n ) T-BUILD-SNAP-HDR" T-CHECK-PASSES
s" COK-SNAP-EXTRA ( -- ^u8 n ) T-SNAP-EXTRA-PTR T-SNAP-EXTRA-SIZE" T-CHECK-PASSES
s" COK-THROW-GUARD ( i64 -- i64 ) dup 0 < if 1 throw then 1 + >I64" T-CHECK-PASSES
s" COK-DIE-GUARD ( i64 -- i64 ) dup 0 < if here 0 >str 1 die then 1 + >I64" T-CHECK-PASSES
defer T-PTX-LOAD ( span<space-global,f32,extent-n> gridctx<block-256,extent-n,mask-live> -- tile<f32,block-256,mask-live> )
defer T-PTX-ADD ( tile<f32,block-256,mask-live> tile<f32,block-256,mask-live> -- tile<f32,block-256,mask-live> )
defer T-PTX-GRID ( span<space-global,f32,e> -- gridctx<block-256,e,fresh-mask-live> )
defer T-PTX-MLOAD ( span<space-global,f32,e> gridctx<block-256,e,m> -- tile<f32,block-256,m> )
defer T-PTX-MADD ( tile<f32,block-256,m> tile<f32,block-256,m> -- tile<f32,block-256,m> )
defer T-MK-SPAN ( n -- span<space-global,f32,fresh-extent-n> )
defer T-MK-SPAN= ( n -- span<space-global,f32,fresh-extent-n> span<space-global,f32,fresh-extent-n> )
\ 3000 ` 1 +` bind more trail entries than the checker's trail first holds.
12064 constant TRAIL-SRC-CAP
create TRAIL-SRC TRAIL-SRC-CAP allot
: TRAIL-SRC$ ( str -- str )
   {: h:str :}
   h STR:DATA TRAIL-SRC h STR:LEN BYTE-COPY
   3000 0 ?do s"  1 +" STR:DATA TRAIL-SRC h STR:LEN + i 4 * + 4 BYTE-COPY loop
   TRAIL-SRC h STR:LEN 12000 + >str ;
s" trail-arena-grow" T-LABEL
s" COK-TRAIL ( n -- n )" TRAIL-SRC$ CHECK! -1 T=
s" a body past the trail's first capacity still rejects a wrong result" T-LABEL
s" CBAD-TRAIL ( n -- ^u8 )" TRAIL-SRC$ CHECK-QUIET-CANDIDATE! 0 T=
s" COK-POSTDEC ( a -- a ) dup drop" T-CHECK-PASSES
: LOCPROBE ( bool n -- n )
   {: first-local-with-a-long-name:n :}
   if 10 {: second-local-name-longer-than-sixteen:n :} second-local-name-longer-than-sixteen
   else 20 {: c:n :} c then
   {: third-very-long-local-name-after-drop:n :}
   third-very-long-local-name-after-drop first-local-with-a-long-name + ;
s" long local names run in the true arm" T-LABEL
true 5 LOCPROBE 15 T=
s" long local names run in the false arm" T-LABEL
false 5 LOCPROBE 25 T=
4096 constant LOCG-CAP
create LOCG-BUF LOCG-CAP allot
variable LOCG-U
: LOCG-C ( n -- )
   LOCG-U @ LOCG-CAP >= if
      s" engine-suite: generated definition too long" EXIT-STATUS:FAILURE die
   then
   >U8 LOCG-BUF LOCG-U @ + c!  LOCG-U @ 1 + LOCG-U ! ;
: LOCG+ ( str -- )
   {: s:str :}
   0 begin dup s STR:LEN < while  dup s STR:DATA + c@ LOCG-C  1 + repeat drop ;
: LOCG-NAME ( n -- )
   s"  local-name-past-sixteen-" LOCG+
   dup 10 / 48 + LOCG-C  10 mod 48 + LOCG-C ;
\ Builds ": LOC100 ... ;", whose 100 locals hold 5 .. 104 for 5 LOC100.
: LOCG-BUILD ( -- )
   0 LOCG-U !
   s" : LOC100 ( n -- n )" LOCG+
   99 0 ?do  s"  dup 1 +" LOCG+  loop
   s"  {:" LOCG+  100 0 ?do  i LOCG-NAME  loop  s"  :}" LOCG+
   99 LOCG-NAME  0 LOCG-NAME  s"  - ;" LOCG+ ;
\ The definition without its leading ": " and trailing " ;".
: LOCG-DEF$ ( -- str ) LOCG-BUF 2 + LOCG-U @ 4 - >str ;
: LOCG-SRC$ ( -- str ) LOCG-BUF LOCG-U @ >str ;
LOCG-BUILD
s" 100 locals with long names certify" T-LABEL
LOCG-DEF$ CHECK-CANDIDATE! -1 T=
LOCG-SRC$ evaluate
s" 100 locals with long names run" T-LABEL
5 LOC100 99 T=
REJECTION:CAPTURE
s" locals inside a quotation reject" T-LABEL
s" CBAD-LOC-QUOTE ( -- n ) [: 1 {: x:n :} x ;] execute" CHECK-CANDIDATE! 0 T=
s" quotation locals keep E-BAD-LOCAL-SHAPE" T-LABEL
REJECTION:BUFFER$ s" E-BAD-LOCAL-SHAPE" STR:CONTAINS? TTRUE
REJECTION:BUFFER$ s" a local cannot be bound inside a quotation" STR:CONTAINS? TTRUE
defer QL-ACT ( -- )
TYPED-VARIABLE QL-KEPT [ -- ]
: QL-KEEP ( [ -- ] -- ) is QL-ACT ;
: QL-RUN ( [ -- ] -- ) execute ;
REJECTION:CAPTURE
s" a stored reading quotation rejects" T-LABEL
s" CBAD-QL-STORED ( n -- ) {: a:n :} [: a . ;] QL-KEPT !" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" an installed reading quotation rejects" T-LABEL
s" CBAD-QL-INSTALLED ( n -- ) {: a:n :} [: a . ;] is QL-ACT" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation handed to a keeper rejects" T-LABEL
s" CBAD-QL-KEEPER ( n -- ) {: a:n :} [: a . ;] QL-KEEP" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a returned reading quotation rejects" T-LABEL
s" CBAD-QL-RETURNED ( n -- [ -- ] ) {: a:n :} [: a . ;]" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation held past its local's block rejects" T-LABEL
s" CBAD-QL-PAST-BLOCK ( n -- ) 1 = if 7 {: a:n :} [: a . ;] else [: ;] then execute" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" an inner reading quotation left on its enclosing one's stack rejects" T-LABEL
s" CBAD-QL-INNER-LEFT ( n -- ) {: a:n :} [: [: a . ;] ;] execute execute" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
\ A word that returns a quotation literal taking a callback would record its binder.
REJECTION:CAPTURE
s" an inferred effect holding a misplaced binder rejects" T-LABEL
s" CBAD-QB [: T-UN ;]" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a callback binder would sit outside" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a binder only on a word's return row certifies" T-LABEL
s" COK-QB-RET ['] T-FQ >r 1 throw" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" a reading quotation run where it is written certifies" T-LABEL
s" COK-QL-RUN-HERE ( n -- ) {: a:n :} [: a . ;] execute" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" a reading quotation handed to a runner certifies" T-LABEL
s" COK-QL-RUNNER ( n -- ) {: a:n :} [: a . ;] QL-RUN" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" an inner reading quotation run inside its enclosing one certifies" T-LABEL
s" COK-QL-INNER-RUN ( n -- ) {: a:n :} [: [: a . ;] execute ;] execute" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" two arms each making a reading quotation certify" T-LABEL
s" COK-QL-ARMS ( n n -- ) {: a:n :} 0<> if [: a . ;] else [: a 1 + . ;] then execute" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" an inner block's local read and run in that block certifies" T-LABEL
s" COK-QL-INNER-BLOCK ( n -- ) 0<> if 7 {: a:n :} [: a . ;] execute then" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" a reading quotation copied and bound to a local certifies" T-LABEL
s" COK-QL-COPIED ( n -- ) {: a:n :} [: a . ;] dup {: q :} execute q execute" CHECK-CANDIDATE! 0 T<>
\ A pass that narrows a quotation it carried in and ran rejects at the back
\ edge, whichever join narrowed it.
REJECTION:CAPTURE
s" a do loop narrowing a run quotation at its back edge rejects" T-LABEL
s" CBAD-QW-DO ( n -- ) [: ;] swap 0 ?do dup execute drop [: swap ;] loop drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
\ `swap` grows the quotation's window as a stack word, by fresh variables that
\ store no letter, so the found row names them the first letter free
\ (render.f NAME-FREE), not by `swap`'s declared `( a b -- b a )`.
REJECTION:BUFFER$ s" = found: [ B a a -- B a a ]" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a do loop narrowing a quotation finally ran as cleanup rejects at its back edge" T-LABEL
s" CBAD-QW-FINALLY ( n -- ) [: ;] swap 0 ?do [: ;] over finally drop [: swap ;] loop drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" an again edge narrowing a run quotation rejects" T-LABEL
s" CBAD-QW-AGAIN ( -- ) [: ;] begin dup execute drop [: swap ;] again" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a back edge narrowing a quotation catch ran rejects" T-LABEL
s" CBAD-QW-CATCH ( n -- ) [: ;] swap 0 ?do dup catch drop drop [: swap ;] loop drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" an until edge narrowing a run quotation carried on the return stack rejects" T-LABEL
s" CBAD-QW-RET ( n -- ) [: ;] >r begin r> dup execute drop [: swap ;] >r 1- dup 0= until drop r> drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" error[E-LOOP-CARRIED]: this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a repeat edge narrowing a run quotation rejects" T-LABEL
s" CBAD-QW-REPEAT ( n -- ) [: ;] swap begin dup 0 > while 1- >r dup execute drop [: swap ;] r> repeat 2drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" an until edge narrowing a run quotation rejects" T-LABEL
s" CBAD-QW-UNTIL ( n -- ) [: ;] swap begin 1- >r dup execute drop [: swap ;] r> dup 0 <= until 2drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a leave join narrowing a run quotation rejects at the loop" T-LABEL
s" CBAD-QW-LEAVE ( n -- ) [: ;] swap 0 ?do dup execute i 0 > if drop [: swap ;] leave then loop drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a forward join in a loop narrowing a run quotation rejects at the loop" T-LABEL
s" CBAD-QW-THEN ( n -- ) [: ;] swap 0 ?do dup execute i 0 > if drop [: swap ;] then loop drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a back edge narrowing a quotation a carried one returns, after running it, rejects" T-LABEL
s" CBAD-QW-NESTED ( n -- ) [: [: ;] ;] swap 0 ?do dup execute execute drop [: [: swap ;] ;] loop drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a back edge tying a run quotation to a declared row rejects" T-LABEL
s" CBAD-QW-ROW ( [ R -- R ] n -- ) [: ;] swap 0 ?do dup execute dup execute drop dup loop 2drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
STRUCTURE qwbox<a> FIELD v a ;STRUCTURE
: QW-W2 ( [ n n -- n n ] -- ) drop ;
: QW-MKS ( -- [ [ n n -- n n ] -- [ n n -- n n ] [ n n -- n n ] ] ) [: drop [: swap ;] [: swap ;] ;] ;
REJECTION:CAPTURE
s" a back edge narrowing a run quotation in a family argument rejects" T-LABEL
s" CBAD-QW-FAMILY ( n -- ) [: ;] QWBOX:MAKE swap 0 ?do dup QWBOX:UNMAKE execute drop [: swap ;] QWBOX:MAKE loop drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a back edge narrowing a quotation a run bound to a cell, then ran, rejects" T-LABEL
s" CBAD-QW-V6 ( n -- ) [: dup ;] swap 0 ?do 5 [: ;] rot dup >r execute execute drop . r> drop QW-MKS loop drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a loop handing a run quotation to a declared slot, then narrowing it at the back edge, rejects" T-LABEL
s" CBAD-QW-V7 ( n -- ) [: dup ;] swap 0 ?do 5 [: ;] rot dup >r execute execute dup QW-W2 drop . r> drop QW-MKS loop drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a loop inside a quotation literal narrowing a run quotation rejects" T-LABEL
s" CBAD-QW-V4 ( -- ) 1 2 2 [: swap ;] [: swap 0 ?do i 0= if drop [: ;] then dup execute drop [: swap ;] loop drop ;] execute . ." CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" this pass narrows a quotation the body ran on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a loop handing a run quotation to a declared slot that never runs it certifies" T-LABEL
s" COK-QW-CALL ( n -- ) [: ;] swap 0 ?do dup execute dup QW-W2 loop drop" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" a loop narrowing a quotation it never runs certifies" T-LABEL
s" COK-QW-UNRUN ( n -- ) [: ;] swap 0 ?do drop [: 1 + ;] loop 5 swap execute ." CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" a loop putting back a fresh quotation of its type certifies" T-LABEL
s" COK-QW-FRESH ( n -- ) [: ;] swap 0 ?do dup execute drop [: ;] loop drop" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" a loop running a carried quotation and keeping it certifies" T-LABEL
s" COK-QW-SAME ( n -- ) [: ;] swap 0 ?do 7 over execute drop loop drop" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" a loop swapping two carried quotations it runs certifies" T-LABEL
s" COK-QW-SWAP ( n -- ) [: ;] [: ;] rot 0 ?do over execute swap loop 2drop" CHECK-CANDIDATE! 0 T<>
\ A literal or unsigned definition that narrows an input it ran rejects at its
\ end; one it ran and kept free becomes a callback.
REJECTION:CAPTURE
s" an unsigned definition narrowing an input quotation it ran rejects" T-LABEL
s" CBAD-QW-T7 IF drop [: ;] THEN 5 over execute drop swap IF drop [: swap ;] THEN" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" the body narrows an input quotation after running it on any stack" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a literal narrowing an input quotation it ran rejects at its end" T-LABEL
s" CBAD-QW-LIT ( -- ) [: IF drop [: ;] THEN 5 over execute drop swap IF drop [: swap ;] THEN ;] drop" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" the body narrows an input quotation after running it on any stack" STR:CONTAINS? TTRUE
: QW-N1 ( [ n -- n ] -- ) drop ;
: QW-T10 IF drop [: ;] THEN QW-N1 ;
REJECTION:CAPTURE
s" a narrower quotation passed where a handed-on input became a callback rejects" T-LABEL
s" CBAD-QW-T10 ( -- ) [: 1 + ;] false QW-T10" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" error[E-MISMATCH]: `QW-T10` takes [ -- ] bool" STR:CONTAINS? TTRUE
: QW-T6O IF drop [: ;] THEN dup [: ;] swap execute drop ;
REJECTION:CAPTURE
s" a narrower quotation passed where a run input became a callback rejects" T-LABEL
s" CBAD-QW-T6O ( -- ) [: 1 + ;] false QW-T6O 5 swap execute ." CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" error[E-MISMATCH]: `QW-T6O` takes [ -- ] bool" STR:CONTAINS? TTRUE
: QW-T6P IF drop [: ;] THEN ;
REJECTION:CAPTURE
s" a quotation passed through an input never run certifies" T-LABEL
s" COK-QW-T6P ( -- ) 5 [: 1 + ;] false QW-T6P execute ." CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" a signed definition narrowing a quotation it ran certifies" T-LABEL
s" COK-QW-G ( bool -- ) [: ;] swap IF dup execute drop [: swap ;] THEN 1 2 rot execute . ." CHECK-CANDIDATE! 0 T<>
\ A keeper reached through a copied effect record rejects as QL-KEEP does: an EXPORT and a created
\ word, whose every quotation input counts as kept, so it has no runner twin.
package ES-QL
public
EXPORT QL-KEEP
EXPORT QL-RUN
: KEEP ( [ -- ] -- ) is QL-ACT ;
: RUN ( [ -- ] -- ) execute ;
;package
: QL-KEEPER ( -- ) create does> ( [ -- ] -- ) drop is QL-ACT ;
QL-KEEPER QL-MADE-KEEP
REJECTION:CAPTURE
s" a reading quotation handed to an exported keeper rejects" T-LABEL
s" CBAD-QL-EXPORTED ( n -- ) {: a:n :} [: a . ;] ES-QL:QL-KEEP" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation handed to a created keeper rejects" T-LABEL
s" CBAD-QL-CREATED ( n -- ) {: a:n :} [: a . ;] QL-MADE-KEEP" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation handed to a package's keeper rejects" T-LABEL
s" CBAD-QL-PACKAGE ( n -- ) {: a:n :} [: a . ;] ES-QL:KEEP" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation returned through exit rejects" T-LABEL
s" CBAD-QL-EXIT ( n -- [ -- ] ) {: a:n :} [: a . ;] exit" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation held past its loop body's local rejects" T-LABEL
s" CBAD-QL-PAST-LOOP ( n -- ) [: ;] swap 0 ?do drop i {: a:n :} [: a . ;] loop execute" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation handed to an exported runner certifies" T-LABEL
s" COK-QL-EXPORTED ( n -- ) {: a:n :} [: a . ;] ES-QL:QL-RUN" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" a reading quotation handed to a package's runner certifies" T-LABEL
s" COK-QL-PACKAGE ( n -- ) {: a:n :} [: a . ;] ES-QL:RUN" CHECK-CANDIDATE! 0 T<>
\ A field or payload is storage: a constructor keeps its quotation.
STRUCTURE qlbox FIELD act [ -- ] ;STRUCTURE
SUMTYPE qljob VARIANT none ;VARIANT VARIANT some [ -- ] ;VARIANT ;SUMTYPE
REJECTION:CAPTURE
s" a reading quotation handed to a structure's MAKE rejects" T-LABEL
s" CBAD-QL-MAKE ( n -- qlbox ) {: a:n :} [: a . ;] QLBOX:MAKE" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation handed to a variant constructor rejects" T-LABEL
s" CBAD-QL-VARIANT ( n -- qljob ) {: a:n :} [: a . ;] QLJOB:SOME" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation handed to construct rejects" T-LABEL
s" CBAD-QL-CONSTRUCT ( n -- qljob ) {: a:n :} [: a . ;] construct qljob some" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a plain quotation handed to a structure's MAKE certifies" T-LABEL
s" COK-QL-MAKE ( -- qlbox ) [: 7 . ;] QLBOX:MAKE" CHECK-CANDIDATE! 0 T<>
s" a match arm's payload joins a reading quotation" T-LABEL
s" COK-QL-MATCH-JOIN ( n qljob -- ) {: a:n j :} j MATCH qljob none OF [: a . ;] ENDOF some OF ENDOF ;MATCH execute" CHECK-CANDIDATE! 0 T<>
s" a fetched quotation joins a reading quotation" T-LABEL
s" COK-QL-FETCH-JOIN ( n bool -- ) {: a:n b:bool :} b if [: a . ;] else QL-KEPT @ then execute" CHECK-CANDIDATE! 0 T<>
s" an unmade field's quotation joins a reading quotation" T-LABEL
s" COK-QL-UNMAKE-JOIN ( n qlbox bool -- ) {: a:n o b:bool :} b if [: a . ;] else o QLBOX:UNMAKE then execute" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" a fetched quotation joined with a reading one and stored rejects" T-LABEL
s" CBAD-QL-FETCH-STORED ( n bool -- ) {: a:n b:bool :} b if [: a . ;] else QL-KEPT @ then QL-KEPT !" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" an unmade field's quotation joined with a reading one and stored rejects" T-LABEL
s" CBAD-QL-UNMAKE-STORED ( n qlbox bool -- ) {: a:n o b:bool :} b if [: a . ;] else o QLBOX:UNMAKE then QL-KEPT !" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
\ A seed argument rides in the output type and is not stored, so its quotation stays joinable.
STRUCTURE qlpair FIELD x n FIELD y n ;STRUCTURE
STRUCTURE qlbox2<a,b> FIELD q a FIELD w b ;STRUCTURE
STRUCTURE qlbox3<a,b> FIELD k a FIELD w b ;STRUCTURE
s" a seed argument's quotation stays joinable" T-LABEL
s" COK-QL-SEED-JOIN ( n -- ) {: a:n :} [: 7 . ;] {: q :} q 1 2 QLPAIR:MAKE QLBOX2:MAKE 5 swap QLBOX3:MAKE QLBOX3:UNMAKE QLBOX2:UNMAKE QLPAIR:UNMAKE + nip + . q a 1 > IF drop [: a . ;] THEN execute" CHECK-CANDIDATE! 0 T<>
\ A RECURSE call shares the signature's block variables, so it takes no reading
\ quotation.
REJECTION:CAPTURE
s" a reading quotation recursed into and kept at the base rejects" T-LABEL
s" CBAD-QL-RECURSE-LATE ( n [ -- ] -- ) {: a:n q :} a 0 > if a 1- [: a . ;] RECURSE then a 0= if q QL-KEPT ! then" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation recursed into and run rejects" T-LABEL
s" CBAD-QL-RECURSE-RUN ( n [ -- ] -- ) {: a:n q :} q execute a 0 > if a 1- [: a . ;] RECURSE then" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation handed to RECURSE in a quotation rejects" T-LABEL
s" CBAD-QL-RECURSE-QUOT ( n [ -- ] -- ) {: a:n q :} a 0 > if a 1- [: a . ;] [: RECURSE ;] execute then" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a reading quotation RECURSE returns rejects" T-LABEL
s" CBAD-QL-RECURSE-OUT ( n [ -- ] [ -- ] -- [ -- ] ) {: a:n p q :} a 0= if p exit then a 1- [: a . ;] q [: RECURSE ;] execute" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" a quotation that reads a local would outlive it" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" a word passing its own quotation parameter to RECURSE certifies" T-LABEL
s" COK-QL-RECURSE-OWN ( n [ -- ] -- ) {: a:n q :} q execute a 0 > if a 1- q RECURSE then" CHECK-CANDIDATE! 0 T<>
REJECTION:CAPTURE
s" -- in a locals group rejects" T-LABEL
s" CBAD-LOC-DASH ( n -- n ) {: a -- b :} a" CHECK-CANDIDATE! 0 T=
s" -- in a locals group names E-BAD-LOCAL-SHAPE and the reason" T-LABEL
REJECTION:BUFFER$ s" error[E-BAD-LOCAL-SHAPE]: a locals group names only locals; the signature declares the outputs" STR:CONTAINS? TTRUE
REJECTION:BUFFER$ s" `--`" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" | in a locals group rejects" T-LABEL
s" CBAD-LOC-BAR ( n n -- n ) {: a | :} a" CHECK-CANDIDATE! 0 T=
s" | in a locals group names E-BAD-LOCAL-SHAPE and the reason" T-LABEL
REJECTION:BUFFER$ s" error[E-BAD-LOCAL-SHAPE]: a locals group names only locals; Habu has no uninitialised locals" STR:CONTAINS? TTRUE
REJECTION:BUFFER$ s" `|`" STR:CONTAINS? TTRUE
REJECTION:CAPTURE  true REJECTION:JSON!
s" -- in a locals group JSON packet" T-LABEL
s" CBAD-LOC-DASH-JSON ( n -- n ) {: a -- b :} a" CHECK-CANDIDATE! 0 T=
s" -- in a locals group JSON code and reason" T-LABEL
REJECTION:BUFFER$ s\" \"code\":\"E-BAD-LOCAL-SHAPE\"" STR:CONTAINS? TTRUE
REJECTION:BUFFER$ s\" \"message\":\"a locals group names only locals; the signature declares the outputs\"" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF  false REJECTION:JSON!
\ multi-error load mode: rejects do not abort the load; the declared sig is
\ retained so later definitions keep checking.
: TR-ME-BEGIN ( -- ) CHECK:MULTI-ERR-BEGIN ;
: TR-ME-END ( -- n ) CHECK:MULTI-ERR-END ;
TR-ME-BEGIN
s" : MEA1 ( n -- n ) drop ; : MEA2 ( n -- n ) drop drop ; : MEA3 ( n -- n ) MEA1 ;" evaluate
s" multi-err collects both rejects" T-LABEL
TR-ME-END 2 T=
s" multi-err mode cleared after end" T-LABEL
s" : MEA4 ( n -- n ) drop ;" TEST-EVAL:RC 70 T=
DEFTYPE frame-idx
DEFTYPE exposure-us
s" DNI-MK ( n -- frame-idx ) >frame-idx" T-CHECK-PASSES
s" DNI-UN ( frame-idx -- n ) frame-idx>N" T-CHECK-PASSES
s" DNI-RT ( n -- n ) >frame-idx frame-idx>N" T-CHECK-PASSES
s" DNI-KEEP ( frame-idx -- frame-idx )" T-CHECK-PASSES
s" DNI-NOWIDEN ( frame-idx -- n )" T-CHECK-REJECTS
s" DNI-NOCAST ( n -- frame-idx )" T-CHECK-REJECTS
s" DNI-DISTINCT ( frame-idx -- exposure-us )" T-CHECK-REJECTS
s" DNI-XCAST ( n -- exposure-us ) >frame-idx" T-CHECK-REJECTS
\ The needles are the whole rendered fields: the packet also echoes the source
\ text, so a bare 'frame-idx' would be found there even if the type renderer
\ printed '?'.
REJECTION:CAPTURE  true REJECTION:JSON!
s" DNI-RENDER ( frame-idx -- n )" CHECK! drop
s" nominal type renders by name in diagnostic" T-LABEL
REJECTION:BUFFER$ s\" \"found\":\"frame-idx\"" STR:CONTAINS? TTRUE
s" nominal declared effect renders bare" T-LABEL
REJECTION:BUFFER$ s\" \"declared\":\"frame-idx -- n\"" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF  false REJECTION:JSON!
: T-SIGLESS-CERTIFIES ( -- )
   s" sigless nominal certifies" T-LABEL
   s" DNI-SIGLESS >frame-idx" CHECK-QUIET-CANDIDATE! -1 T=
   ;
T-SIGLESS-CERTIFIES
: T-PTX-SAME-EXTENT ( span<space-global,f32,e> span<space-global,f32,e> -- ) drop drop ;
s" COK-PTX-LOAD ( span<space-global,f32,extent-n> gridctx<block-256,extent-n,mask-live> -- tile<f32,block-256,mask-live> ) T-PTX-LOAD" T-CHECK-PASSES
\ A callee the later cases name is compiled: a call binds the record the
\ engine's lookup binds, and a word CHECK! alone records has none (the TFAM
\ cases below).
: COK-PTX-ID ( span<space-global,f32,extent-n> -- span<space-global,f32,extent-n> ) ;
s" COK-PTX-ID-CALL ( span<space-global,f32,extent-n> -- span<space-global,f32,extent-n> ) COK-PTX-ID" T-CHECK-PASSES
s" COK-PTX-RIGID-SHARED ( n -- ) T-MK-SPAN= T-PTX-SAME-EXTENT" T-CHECK-PASSES
s" CBAD-PTX-RIGID-LONE ( n n -- ) T-MK-SPAN swap T-MK-SPAN T-PTX-SAME-EXTENT" T-CHECK-REJECTS
: COK-PTX-RET-SHARED T-MK-SPAN= ;
s" COK-PTX-RET-SHARED-CALL ( n -- ) COK-PTX-RET-SHARED T-PTX-SAME-EXTENT" T-CHECK-PASSES
: COK-PTX-RET-LONE T-MK-SPAN swap T-MK-SPAN ;
s" CBAD-PTX-RET-LONE-CALL ( n n -- ) COK-PTX-RET-LONE T-PTX-SAME-EXTENT" T-CHECK-REJECTS
s" COK-PTX-MASK-SHARED {: s :} s T-PTX-GRID {: g :} s g T-PTX-MLOAD s g T-PTX-MLOAD T-PTX-MADD" T-CHECK-PASSES
s" CBAD-PTX-MASK-DISTINCT {: s :} s T-PTX-GRID {: g1 :} s T-PTX-GRID {: g2 :} s g1 T-PTX-MLOAD s g2 T-PTX-MLOAD T-PTX-MADD" T-CHECK-REJECTS
s" COK-TFAM-SPAN ( span<space-global,f32,extent-n> -- span<space-global,f32,extent-n> )" T-CHECK-PASSES
s" COK-TFAM-PTRPLAIN ( ^u8 -- ) drop" T-CHECK-PASSES
s" COK-TFAM-PTRP ( ptr<space-global,f32> u32 -- ) drop drop" T-CHECK-PASSES
: COK-TFAM-NEST ( acc<t,tile<t,b,m>,b> -- acc<t,tile<t,b,m>,b> ) ;
: COK-TFAM-NEST4 ( matrix<tile<x,y,z>,a,b,c> -- matrix<tile<x,y,z>,a,b,c> ) ;
s" CBAD-TFAM-ARITY ( span<a,b> -- ) drop" T-CHECK-REJECTS
s" CBAD-TFAM-ARITY4 ( tile<a,b,c,d> -- ) drop" T-CHECK-REJECTS
s" CBAD-TFAM-UNKNOWN ( nope<n> -- ) drop" T-CHECK-REJECTS
s" CBAD-TFAM-PTRARITY ( ptr<a> -- ) drop" T-CHECK-REJECTS
\ A stored nested-param sig must not overflow the native stack. The callees
\ above are compiled words, so the stored sig is the one a real caller binds.
s" COK-TFAM-NEST-CALL ( acc<t,tile<t,b,m>,b> -- acc<t,tile<t,b,m>,b> ) COK-TFAM-NEST" T-CHECK-PASSES
s" COK-TFAM-NEST4-CALL ( matrix<tile<x,y,z>,a,b,c> -- matrix<tile<x,y,z>,a,b,c> ) COK-TFAM-NEST4" T-CHECK-PASSES
\ A word CHECK! alone recorded is the checker's, not the engine's: compiled code
\ cannot call COK-TFAM-SPAN, so a candidate naming it binds nowhere (0).
s" a checked-only word binds nowhere in compiled code" T-LABEL
s" CBAD-TFAM-SPAN-CALL ( span<space-global,f32,extent-n> -- span<space-global,f32,extent-n> ) COK-TFAM-SPAN" CHECK-QUIET-CANDIDATE! 0 T=
\ The word CHECK! recorded last binds nowhere either: a check run by hand holds
\ no unpublished definition, so it opens no pending window for the next check.
s" COK-LAST-WORD ( -- n ) 1" CHECK! -1 T=
s" the word CHECK! recorded last binds nowhere in compiled code" T-LABEL
s" CBAD-LAST-WORD-CALL ( -- n ) COK-LAST-WORD" CHECK-QUIET-CANDIDATE! 0 T=
s" nor for the next CHECK!" T-LABEL
s" CBAD-LAST-WORD-CHAIN ( -- n ) COK-LAST-WORD" CHECK! 0 T=
\ VERIFY:SOURCE-BUF verifies its source in a candidate scope of its own. The
\ call follows a second word, so the word recorded last cannot bind it.
: CSP-SCOPE ( -- )
   s" : CSPA ( -- n ) 1 ; : CSPB ( -- n ) 2 ; : CSPC ( -- n n ) CSPA CSPB ;"
   VERIFY:SOURCE-BUF ;
s" a candidate scope's word binds for its later words" T-LABEL
' CSP-SCOPE catch 0 T=
s" and nowhere once the scope has closed" T-LABEL
s" CSP-AFTER ( -- n ) CSPA" CHECK-QUIET-CANDIDATE! 0 T=
s" CBAD-TFAM-ARITY-DIAG ( span<a,b> -- ) drop" s" error[E-WRONG-ARITY]: type family `span` takes 3 type arguments, not 2" T-CHECK-SAYS
s" CBAD-TFAM-ARITY4-DIAG ( tile<a,b,c,d> -- ) drop" s" error[E-WRONG-ARITY]: type family `tile` takes 3 type arguments, not 4" T-CHECK-SAYS
s" COK-PTR-IN-FAM ( span<space-global,ptr<space-global,f32>,extent-n> -- ) drop" T-CHECK-PASSES
s" CBAD-PTR-OVERARITY ( ptr<a,b,c> -- ) drop" s" error[E-WRONG-ARITY]: type family `ptr` takes 2 type arguments, not 3" T-CHECK-SAYS
s" CBAD-PTR-BARE-ROWEND ( a ^ -- ) drop" s" error[E-BARE-PTR-SIGNATURE]: `^` needs an element type" T-CHECK-SAYS
s" CBAD-PTR-BARE-IN-FAM ( span<space-global,^,extent-n> -- ) drop" T-CHECK-REJECTS
NEWTYPE tfam6r-big<a,b,c,d,e,g>
: COK-BIG6 ( tfam6r-big<a,b,c,d,e,f> -- tfam6r-big<a,b,c,d,e,f> ) ;
s" COK-BIG6-CALL ( tfam6r-big<a,b,c,d,e,f> -- tfam6r-big<a,b,c,d,e,f> ) COK-BIG6" T-CHECK-PASSES
s" COK-BIG6-NEST ( tfam6r-big<a,tfam6r-big<t,u,v,w,x,y>,c,d,e,f> -- tfam6r-big<a,tfam6r-big<t,u,v,w,x,y>,c,d,e,f> )" T-CHECK-PASSES
s" CBAD-BIG6-A5-DIAG ( tfam6r-big<a,b,c,d,e> -- ) drop"
   s" error[E-WRONG-ARITY]: type family `tfam6r-big` takes 6 type arguments, not 5" T-CHECK-SAYS
s" CBAD-BIG6-A7-DIAG ( tfam6r-big<a,b,c,d,e,f,g> -- ) drop"
   s" error[E-WRONG-ARITY]: type family `tfam6r-big` takes 6 type arguments, not 7" T-CHECK-SAYS
NEWTYPE scq-fam<a,b>
: COK-SCQ ( scq-fam<[ n -- n ],f32> -- scq-fam<[ n -- n ],f32> ) ;
s" COK-SCQ-CALL ( scq-fam<[ n -- n ],f32> -- scq-fam<[ n -- n ],f32> ) COK-SCQ" T-CHECK-PASSES
s" COK-SCQ-RET ( scq-fam<[ n -- n | U -- U ],f32> -- scq-fam<[ n -- n | U -- U ],f32> )" T-CHECK-PASSES
s" COK-SCQ-QNEST ( scq-fam<[ [ n -- n ] -- n ],f32> -- scq-fam<[ [ n -- n ] -- n ],f32> )" T-CHECK-PASSES
\ Malformed cases assert their first cause: a missing ']' first meets the stray
\ ',' as an unknown type.
s" CBAD-SCQ-NODASH ( scq-fam<[ n n ],f32> -- ) drop" s" error[E-BAD-SIGNATURE]: bad signature at `]`" T-CHECK-SAYS
s" CBAD-SCQ-NOCLOSE ( scq-fam<[ n -- n ,f32> -- ) drop" s" error[E-UNKNOWN-SIGNATURE-TYPE]: unknown type `,` in signature" T-CHECK-SAYS
s" CBAD-SCQ-RETCLOSE ( scq-fam<[ n -- n | U -- U -- ],f32> -- ) drop" s" error[E-BAD-SIGNATURE]: bad signature at `--`" T-CHECK-SAYS
\ A mismatch diagnostic must render an SC-QUOT arg's din/dout rows, where a
\ neutral return clause renders as none.
defer T-BIG6-MK ( -- tfam6r-big<n,f32,u8,u16,i64,bool> )
defer T-SCQ-MK ( -- scq-fam<[ n -- n | U -- U ],f32> )
REJECTION:CAPTURE
s" arity-6 mismatch diagnostic rejects" T-LABEL
s" CBAD-BIG6-REND ( -- n ) T-BIG6-MK" CHECK-CANDIDATE! 0 T=
s" arity-6 diagnostic renders all six args" T-LABEL
REJECTION:BUFFER$ s" tfam6r-big<n,f32,u8,u16,i64,bool>" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
s" SC-QUOT mismatch diagnostic rejects" T-LABEL
s" CBAD-SCQ-REND ( -- n ) T-SCQ-MK" CHECK-CANDIDATE! 0 T=
s" SC-QUOT diagnostic renders quot rows" T-LABEL
REJECTION:BUFFER$ s" scq-fam<[ n -- n ],f32>" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
: T-NEED-I64 ( i64 -- ) drop ;
: T-NEED-U32 ( u32 -- ) drop ;
: T-NEED-U16 ( u16 -- ) drop ;
: T-NEED-U8 ( u8 -- ) drop ;
: T-GIVE-U16 ( -- u16 ) 0 ;
: T-GIVE-U8 ( -- u8 ) 0 ;
: T-GIVE-I64 ( -- i64 ) 0 ;
s" COK-U8-WIDEN-IN ( u8 -- ) T-NEED-I64" T-CHECK-PASSES
s" COK-U8-WIDEN-OUT ( -- i64 ) T-GIVE-U8" T-CHECK-PASSES
s" COK-U16-WIDEN-IN ( u16 -- ) T-NEED-U32" T-CHECK-PASSES
s" COK-U16-WIDEN-OUT ( -- u32 ) T-GIVE-U16" T-CHECK-PASSES
s" CBAD-I64-NARROW-IN ( i64 -- ) T-NEED-U8" T-CHECK-REJECTS
s" CBAD-I64-NARROW-OUT ( -- u8 ) T-GIVE-I64" T-CHECK-REJECTS
s" CBAD-U32-NARROW-IN ( u32 -- ) T-NEED-U16" T-CHECK-REJECTS
DEFTYPE node
: T->NODE ( n -- node ) >node ;
: T-NODE>N ( node -- n ) drop 0 ;
: T-NEED-NODE ( node -- ) drop ;
s" COK-NODE-ROLE ( n -- n ) T->NODE T-NODE>N" T-CHECK-PASSES
s" CBAD-NODE-LEN ( n -- len ) T->NODE" T-CHECK-REJECTS
s" CBAD-NODE-IDX ( n -- ) >IDX T-NEED-NODE" T-CHECK-REJECTS
s" CBAD-UNKNOWN-ROLE ( n -- track ) T->NODE" T-CHECK-REJECTS
\ The cases name the type and both words by their qualified spelling, which a
\ typed local reads exactly as a signature does.
package ES-OWN
public
DEFLINEAR ES-OWN:own
private
LINEAR: N>OWN ( n -- ES-OWN:own )
LINEAR: OWN>N ( ES-OWN:own -- n )
public
: T-MAKE-OWN ( -- ES-OWN:own ) 0 N>OWN ;
: T-FREE-OWN ( ES-OWN:own -- ) OWN>N drop ;
;package
s" COK-OWN-PASS ( ES-OWN:own -- ES-OWN:own )" T-CHECK-PASSES
s" COK-OWN-MAKE ( -- ES-OWN:own ) ES-OWN:T-MAKE-OWN" T-CHECK-PASSES
s" COK-OWN-FREE ( ES-OWN:own -- ) ES-OWN:T-FREE-OWN" T-CHECK-PASSES
s" CBAD-OWN-DUP ( ES-OWN:own -- ES-OWN:own ES-OWN:own ) dup" T-CHECK-REJECTS
s" CBAD-OWN-DROP ( ES-OWN:own -- ) drop" T-CHECK-REJECTS
s" CBAD-OWN-OVER ( ES-OWN:own n -- ES-OWN:own n ES-OWN:own ) over" T-CHECK-REJECTS
s" CBAD-OWN-FETCH ( ^ES-OWN:own -- ES-OWN:own ) @" T-CHECK-REJECTS
s" CBAD-OWN-STORE ( ES-OWN:own ^ES-OWN:own -- ) !" T-CHECK-REJECTS
s" COK-OWN-EXEC-FREE ( ES-OWN:own -- ) [: ES-OWN:T-FREE-OWN ;] execute" T-CHECK-PASSES
s" COK-OWN-EXEC-ID ( ES-OWN:own -- ES-OWN:own ) [: ;] execute" T-CHECK-PASSES
s" COK-OWN-EXEC-MAKE ( -- ES-OWN:own ) [: ES-OWN:T-MAKE-OWN ;] execute" T-CHECK-PASSES
s" COK-N-EXEC-DUP ( n -- n n ) [: dup ;] execute" T-CHECK-PASSES
s" CBAD-OWN-EXEC-DUP ( ES-OWN:own -- ES-OWN:own ES-OWN:own ) [: dup ;] execute" T-CHECK-REJECTS
s" CBAD-OWN-EXEC-DROP ( ES-OWN:own -- ) [: drop ;] execute" T-CHECK-REJECTS
s" CBAD-OWN-EXEC-NEST ( ES-OWN:own -- ES-OWN:own ES-OWN:own ) [: [: dup ;] execute ;] execute" T-CHECK-REJECTS
s" COK-OWN-FRAME-WORK ( -- ) ES-OWN:T-MAKE-OWN [: ;] execute ES-OWN:T-FREE-OWN" T-CHECK-PASSES
s" CBAD-OWN-FRAME-LEAK ( -- ) ES-OWN:T-MAKE-OWN [: ;] execute" T-CHECK-REJECTS
s" CBAD-OWN-FRAME-DOUBLE ( -- ) ES-OWN:T-MAKE-OWN [: ;] execute ES-OWN:T-FREE-OWN ES-OWN:T-FREE-OWN" T-CHECK-REJECTS
\ A linear copied or dropped while its type is still a polymorphic var is
\ rejected, even though concrete-count conservation stays neutral.
s" CBAD-OWN-KEEP-LAUNDER ( ES-OWN:own -- ES-OWN:own ) [: ES-OWN:T-FREE-OWN ;] KEEP" T-CHECK-REJECTS
s" CBAD-OWN-BI-LAUNDER ( ES-OWN:own -- ES-OWN:own ) [: ;] [: ES-OWN:T-FREE-OWN ;] BI" T-CHECK-REJECTS
s" CBAD-OWN-QUOT-DUP-FREE ( ES-OWN:own -- ES-OWN:own ) [: dup ES-OWN:T-FREE-OWN ;] execute" T-CHECK-REJECTS
s" CBAD-OWN-QUOT-OVER-FREE ( ES-OWN:own n -- ES-OWN:own n ) [: over ES-OWN:T-FREE-OWN ;] execute" T-CHECK-REJECTS
s" COK-N-KEEP ( n -- n ) [: 1+ ;] KEEP drop" T-CHECK-PASSES
s" COK-OWN-DIP-PASS ( n ES-OWN:own -- n ES-OWN:own ) [: 1+ ;] DIP" T-CHECK-PASSES
\ A local reference re-pushes its binding outside the count discipline, so
\ a linear local would hide duplication, a leak and a double consume.
s" CBAD-OWN-LOCAL-DUP ( ES-OWN:own -- ES-OWN:own ES-OWN:own ) {: x:ES-OWN:own :} x x" T-CHECK-REJECTS
s" CBAD-OWN-LOCAL-LEAK ( ES-OWN:own -- ) {: x:ES-OWN:own :}" T-CHECK-REJECTS
s" CBAD-OWN-LOCAL-DOUBLE-FREE ( ES-OWN:own -- ) {: x:ES-OWN:own :} x ES-OWN:T-FREE-OWN x ES-OWN:T-FREE-OWN" T-CHECK-REJECTS
s" CBAD-OWN-LOCAL-ONCE ( ES-OWN:own -- ) {: x:ES-OWN:own :} x ES-OWN:T-FREE-OWN" T-CHECK-REJECTS
s" CBAD-OWN-LOCAL-UNTYPED ( ES-OWN:own -- ES-OWN:own ES-OWN:own ) {: x :} x x" T-CHECK-REJECTS
s" CBAD-OWN-LOCAL-BRANCH ( bool ES-OWN:own -- ) {: x:ES-OWN:own :} if x ES-OWN:T-FREE-OWN then" T-CHECK-REJECTS
s" CBAD-OWN-LOCAL-MAKE ( -- ) ES-OWN:T-MAKE-OWN {: x:ES-OWN:own :} x ES-OWN:T-FREE-OWN" T-CHECK-REJECTS
s" CBAD-OWN-LOCAL-POLY-DUP ( a -- ) {: x :} x x ES-OWN:T-FREE-OWN ES-OWN:T-FREE-OWN" T-CHECK-REJECTS
s" COK-OWN-STACK-KEEP ( ES-OWN:own -- ) ES-OWN:T-FREE-OWN" T-CHECK-PASSES
s" COK-N-LOCAL-DUP ( n -- n n ) {: x:n :} x x" T-CHECK-PASSES
s" COK-POLY-LOCAL-DUP ( a -- a a ) {: x :} x x" T-CHECK-PASSES
REJECTION:CAPTURE
s" linear-local reject carries E-LINEAR-LOCAL" T-LABEL
s" CBAD-OWN-LOCAL-DIAG ( ES-OWN:own -- ES-OWN:own ES-OWN:own ) {: x:ES-OWN:own :} x x" CHECK-CANDIDATE! 0 T=
s" linear-local diagnostic names E-LINEAR-LOCAL" T-LABEL
REJECTION:BUFFER$ s" E-LINEAR-LOCAL" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
s" CBAD-LOCAL-QUAL-UNKNOWN ( n -- ) {: x:ES-OWN:nosuch :}" s" error[E-UNKNOWN-SIGNATURE-TYPE]: unknown type `ES-OWN:nosuch` in the annotation of local `x`" T-CHECK-SAYS
\ A bare family tail two used packages make public is ambiguous, not unknown.
package ES-AMB-A public NEWTYPE es-amb<a> ;package
package ES-AMB-B public NEWTYPE es-amb<a> ;package
using ES-AMB-A using ES-AMB-B
REJECTION:CAPTURE
s" a family two used packages make public is rejected" T-LABEL
s" CBAD-FAM-AMBIG ( es-amb<n> -- ) drop" CHECK-CANDIDATE! 0 T=
s" its record says the family is ambiguous" T-LABEL
REJECTION:BUFFER$ s" error[E-USING-AMBIGUOUS]: type family `es-amb` is public in more than one used package" STR:CONTAINS? TTRUE
REJECTION:BUFFER$ s" ^^^^^^ ambiguous here" STR:CONTAINS? TTRUE
s" its note names both packages" T-LABEL
REJECTION:BUFFER$ s" = packages: ES-AMB-A, ES-AMB-B" STR:CONTAINS? TTRUE
s" its help gives each qualified spelling" T-LABEL
REJECTION:BUFFER$ s" = help: write the package's name before the type family, as `ES-AMB-A:es-amb` or `ES-AMB-B:es-amb`" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
\ A local's annotation verdict is pinned at the local's token `x:es-amb<n>`:
\ the help spells the family, never that token.
REJECTION:CAPTURE
s" a family two used packages make public is rejected in a local's annotation" T-LABEL
s" CBAD-LOCAL-AMBIG ( n -- ) {: x:es-amb<n> :}" CHECK-CANDIDATE! 0 T=
s" its record names the family and the local" T-LABEL
REJECTION:BUFFER$ s" type family `es-amb` in the annotation of local `x` is public in more than one used package" STR:CONTAINS? TTRUE
s" its help gives each qualified spelling of the family" T-LABEL
REJECTION:BUFFER$ s" = help: write the package's name before the type family, as `ES-AMB-A:es-amb` or `ES-AMB-B:es-amb`" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
\ A built definition's type naming that family is ambiguous too.
: ES-AMB-READ ( -- n ) [: s" es-amb<n>" EFFECT:READ-TYPE drop ;] catch ;
REJECTION:CAPTURE
s" a built type naming that family is rejected" T-LABEL
ES-AMB-READ 70 T=
s" its record says the family is ambiguous" T-LABEL
REJECTION:BUFFER$ s" error[E-USING-AMBIGUOUS]: ambiguous type family 'es-amb' in the type 'es-amb<n>'" STR:CONTAINS? TTRUE
s" its note names both packages" T-LABEL
REJECTION:BUFFER$ s" = packages: ES-AMB-A, ES-AMB-B" STR:CONTAINS? TTRUE
s" its help gives each qualified spelling" T-LABEL
REJECTION:BUFFER$ s" = help: write the package's name before the type family, as `ES-AMB-A:es-amb` or `ES-AMB-B:es-amb`" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
\ A variant payload naming that family is ambiguous too.
s" a variant payload naming that family is rejected" T-LABEL
s" SUMTYPE es-amb-sum VARIANT one es-amb<n> ;VARIANT ;SUMTYPE" ES-RES-REJECT:CAPTURED 70 T=
s" its record says the family is ambiguous" T-LABEL
s" error[E-USING-AMBIGUOUS]: bad sumtype declaration `es-amb-sum`" ES-RES-REJECT:HAS
s" ^^^^^^ ambiguous type family" ES-RES-REJECT:HAS
s" its note names both packages" T-LABEL
s" = packages: ES-AMB-A, ES-AMB-B" ES-RES-REJECT:HAS
s" its help gives each qualified spelling" T-LABEL
s" = help: write the package's name before the type family, as `ES-AMB-A:es-amb` or `ES-AMB-B:es-amb`" ES-RES-REJECT:HAS
;using ;using
VALUE-RECORD point x n y n END-VALUE-RECORD
VALUE-RECORD rect w n h n END-VALUE-RECORD
VALUE-RECORD box value a END-VALUE-RECORD
VALUE-RECORD hdl owner ES-OWN:own raw ^u8 END-VALUE-RECORD
: T->POINT ( n n -- point ) ;
: T-POINT> ( point -- n n ) ;
: T-POINT-DUP ( point -- point point ) over over ;
: T-POINT-X ( point -- n ) drop ;
: T-POINT-Y ( point -- n ) nip ;
: T-POINT-X! ( n point -- point ) swap drop ;
: T-POINT-Y! ( point n -- point ) >r drop r> ;
: T->BOX ( a -- box ) ;
: T-BOX> ( box -- a ) ;
\ Loads only when a lone field cell's atoms read back from its facts text.
: T-POINT-XCELL T->POINT drop ;
3 4 T->POINT T-POINT> 4 T= 3 T=
3 4 T->POINT T-POINT-DUP T-POINT> 4 T= 3 T= T-POINT> 4 T= 3 T=
3 4 T->POINT T-POINT-X 3 T=
3 4 T->POINT T-POINT-Y 4 T=
9 3 4 T->POINT T-POINT-X! T-POINT> 4 T= 9 T=
3 4 T->POINT 8 T-POINT-Y! T-POINT> 8 T= 3 T=
55 T->BOX T-BOX> 55 T=
s" COK-POINT-ID ( point -- point )" T-CHECK-PASSES
s" COK-POINT-DUP ( point -- point point ) over over" T-CHECK-PASSES
s" COK-POINT-ROUNDTRIP ( n n -- n n ) T->POINT T-POINT>" T-CHECK-PASSES
s" COK-POINT-X ( point -- n ) drop" T-CHECK-PASSES
s" COK-POINT-Y ( point -- n ) nip" T-CHECK-PASSES
s" COK-POINT-X-SET ( n point -- point ) swap drop" T-CHECK-PASSES
s" COK-POINT-Y-SET ( point n -- point ) >r drop r>" T-CHECK-PASSES
s" COK-BOX-ROUNDTRIP ( n -- n ) T->BOX T-BOX>" T-CHECK-PASSES
s" COK-HDL-PASS ( hdl -- hdl )" T-CHECK-PASSES
s" CBAD-POINT-RECT ( point -- rect )" T-CHECK-REJECTS
s" CBAD-POINT-DUP ( point -- point point ) dup" T-CHECK-REJECTS
s" CBAD-POINT-PARTIAL ( n -- point )" T-CHECK-REJECTS
s" CBAD-BOX-RECT ( box -- rect )" T-CHECK-REJECTS
s" CBAD-HDL-DUP ( hdl -- hdl hdl ) over over" T-CHECK-REJECTS
VALUE-RECORD tfam6r-vr q tfam6r-big<a,b,c,d,e,f> END-VALUE-RECORD
: T->BIG6VR ( tfam6r-big<a,b,c,d,e,f> -- tfam6r-vr ) ;
: T-BIG6VR> ( tfam6r-vr -- tfam6r-big<a,b,c,d,e,f> ) ;
s" COK-BIG6VR-ID ( tfam6r-vr -- tfam6r-vr )" T-CHECK-PASSES
s" COK-BIG6VR-ROUNDTRIP ( tfam6r-big<a,b,c,d,e,f> -- tfam6r-big<a,b,c,d,e,f> ) T->BIG6VR T-BIG6VR>" T-CHECK-PASSES
VALUE-RECORD scq-vr q scq-fam<[ n -- n ],f32> END-VALUE-RECORD
: T->SCQVR ( scq-fam<[ n -- n ],f32> -- scq-vr ) ;
: T-SCQVR> ( scq-vr -- scq-fam<[ n -- n ],f32> ) ;
s" COK-SCQVR-ID ( scq-vr -- scq-vr )" T-CHECK-PASSES
s" COK-SCQVR-ROUNDTRIP ( scq-fam<[ n -- n ],f32> -- scq-fam<[ n -- n ],f32> ) T->SCQVR T-SCQVR>" T-CHECK-PASSES
: TR-RB-SCOPE ( -- )
   s" VALUE-RECORD tfam6r-rb q tfam6r-big<a,b,c,d,e,f> END-VALUE-RECORD : TR-RB-ID ( tfam6r-rb -- tfam6r-rb ) ;"
   VERIFY:SOURCE-BUF ;
s" a record declared in a scope binds inside it" T-LABEL
' TR-RB-SCOPE catch 0 T=
s" and is gone once the scope has closed" T-LABEL
s" CBAD-TR-RB-AFTER ( tfam6r-rb -- tfam6r-rb )" CHECK-QUIET-CANDIDATE! 0 T=
s" surviving record instantiates after rollback" T-LABEL
s" COK-BIG6VR-POSTRB ( tfam6r-vr -- tfam6r-vr )" CHECK-QUIET-CANDIDATE! -1 T=
s" CBAD-DIP ( i64 i64 -- i64 ) [: 1+ ;] DIP" T-CHECK-REJECTS
s" CBAD-KEEP ( i64 -- i64 ) [: 1+ ;] KEEP" T-CHECK-REJECTS
s" CBAD-BI ( i64 -- i64 ) [: 1+ ;] [: drop ;] BI" T-CHECK-REJECTS
s" CBAD-TIMES ( i64 -- i64 i64 ) 5 [: 1+ ;] TIMES" T-CHECK-REJECTS
s" CBAD-MAP ( ^i64 i64 -- i64 ) [: 1+ ;] MAP" T-CHECK-REJECTS
s" COK-CASE ( i64 -- i64 ) case 1 of 10 endof 2 of 20 endof 30 swap endcase >I64" T-CHECK-PASSES
s" CBAD-CASE-ARM ( i64 -- i64 ) case 1 of 10 11 endof 20 swap endcase" T-CHECK-REJECTS
s" CBAD-CASE-MISSING ( i64 -- i64 ) case 1 of 10 endof" T-CHECK-REJECTS
s" CBAD-CASE-ORPHAN ( i64 -- i64 ) 1 of 2 endof" T-CHECK-REJECTS
s" CBAD-IF-MISSING ( i64 -- i64 ) dup 0 > if 1" T-CHECK-REJECTS
s" CBAD-THEN-ORPHAN ( i64 -- i64 ) 1 then" T-CHECK-REJECTS
s" CBAD-I-ORPHAN ( -- i64 ) i" T-CHECK-REJECTS
s" CBAD-LEAVE-ORPHAN ( -- ) leave" T-CHECK-REJECTS
s" CBAD-PTX-SPACE ( span<space-shared,f32,extent-n> gridctx<block-256,extent-n,mask-live> -- tile<f32,block-256,mask-live> ) T-PTX-LOAD" T-CHECK-REJECTS
s" CBAD-PTX-EXTENT ( span<space-global,f32,extent-m> gridctx<block-256,extent-n,mask-live> -- tile<f32,block-256,mask-live> ) T-PTX-LOAD" T-CHECK-REJECTS
s" CBAD-PTX-MASK ( tile<f32,block-256,mask-a> tile<f32,block-256,mask-b> -- tile<f32,block-256,mask-a> ) T-PTX-ADD" T-CHECK-REJECTS
s" CBAD-PTX-ID-SPACE ( span<space-shared,f32,extent-n> -- span<space-global,f32,extent-n> ) COK-PTX-ID" T-CHECK-REJECTS
: TROLE-REG ( n -- n ) >REG REG>N ;
7 TROLE-REG 7 T=
: TROLE-LABEL ( n -- n ) >LABEL LABEL>N ;
8 TROLE-LABEL 8 T=
: TROLE-VA ( n -- n ) >VA VA>N ;
9 TROLE-VA 9 T=
: TROLE-SYMIDX ( n -- n ) >SYMIDX SYMIDX>N ;
10 TROLE-SYMIDX 10 T=
s" CBAD-REG-LABEL ( reg label -- reg ) nip" T-CHECK-REJECTS
s" CBAD-VA-SYMIDX ( va symidx -- va ) nip" T-CHECK-REJECTS
s" CBAD-BUILD-IMAGE ( -- ) T-BUILD-IMAGE" T-CHECK-REJECTS
s" CBAD-BUILD-IMAGE-STALE ( -- img ) T-ASM-CODE T-BUILD-IMAGE T-BUILD-IMAGE" T-CHECK-REJECTS
s" CBAD-CODESIG2 ( -- ) T-CODESIG2" T-CHECK-REJECTS
s" CBAD-SNAP-HDR ( n -- n ) T-BUILD-SNAP-HDR" T-CHECK-REJECTS
s" CBAD-THROW-DUMMY ( i64 -- i64 ) dup 0 < if 1 throw 0 then 1 +" T-CHECK-REJECTS
s" CBAD-DIE-DUMMY ( i64 -- i64 ) dup 0 < if here 0 >str 1 die 0 then 1 +" T-CHECK-REJECTS
s" CBAD-EXIT-DUMMY ( i64 -- i64 ) exit 0" T-CHECK-REJECTS
: T-LINUX-DUP2-FD ( reg fd reg -- ) drop drop drop ;
: T-LINUX-SPAWN ( reg reg reg reg reg reg reg -- ) drop drop drop drop drop drop drop ;
: T-SPAWN-DUP2-ACTION ( reg fd -- ) drop drop ;
: T-SPAWN-DARWIN-FINISH ( label label -- ) drop drop ;
s" TROLE-LINUX-DUP2 ( reg fd reg -- ) T-LINUX-DUP2-FD" T-CHECK-PASSES
s" CBAD-LINUX-DUP2-FD ( reg reg reg -- ) T-LINUX-DUP2-FD" T-CHECK-REJECTS
s" CBAD-LINUX-SPAWN ( reg reg reg fd reg reg reg -- ) T-LINUX-SPAWN" T-CHECK-REJECTS
s" TROLE-DARWIN-DUP2 ( reg fd -- ) T-SPAWN-DUP2-ACTION" T-CHECK-PASSES
s" TROLE-DARWIN-FINISH ( label label -- ) T-SPAWN-DARWIN-FINISH" T-CHECK-PASSES
s" CBAD-DARWIN-DUP2 ( reg reg -- ) T-SPAWN-DUP2-ACTION" T-CHECK-REJECTS
s" CBAD-DARWIN-FINISH ( reg label -- ) T-SPAWN-DARWIN-FINISH" T-CHECK-REJECTS
: ES-BYTE-FIELD ( ^n -- ^^u8 ) 0 ptr-field ;
s" CBAD-FIELD ( ^n n -- ) swap ES-BYTE-FIELD !" T-CHECK-REJECTS
s" CBAD-LOCAL-SCOPE ( i64 bool -- i64 ) if {: drop:i64 :} drop else drop 0 then drop" T-CHECK-REJECTS
s" CBAD-LOCAL-DEAD ( i64 -- i64 ) exit {: x:i64 :} x" T-CHECK-REJECTS

\ spawn-fds: the child's descriptor table is exactly the request's map, through
\ the primitive itself, its answer read as every caller reads it.
require src/habu/spawn-abi.f
require src/lib/fs.f
require src/lib/os-process.f
1 constant ES-F-GETFD
16 constant ES-SF-SCRIPT
create ES-SFZ 64 allot
create ES-SFARGV 4 cells allot
create ES-SFENV 1 cells allot
create ES-SFMAP 10 cells allot
create ES-SFREQ SPAWN-ABI:BYTES allot
create ES-SFBUF 16 allot
variable ES-SFPID
variable ES-R1  variable ES-W1  variable ES-R2  variable ES-W2
variable ES-FA  variable ES-FB
: ES-ADDR ( ^a -- n ) NULL-PTR - ;
: ES-REQ! ( n n -- ) ES-SFREQ + ! ;               \ ( value field -- )
: ES-SFZ! ( str n -- ) {: s:str off:n :}
   0 begin dup s STR:LEN < while  dup s STR:DATA + c@  over off + ES-SFZ + c!  1 + repeat drop
   0 ES-SFZ off s STR:LEN + + c! ;
: ES-SFDIGIT ( n n -- ) {: fd:n off:n :}  fd 48 + >U8  ES-SFZ ES-SF-SCRIPT off + + c! ;
: ES-SFSETUP ( -- )
   s" /bin/sh" 0 ES-SFZ!  s" -c" 8 ES-SFZ!
   ES-SFZ ES-ADDR ES-SFARGV !
   ES-SFZ 8 + ES-ADDR ES-SFARGV cell+ !
   ES-SFZ ES-SF-SCRIPT + ES-ADDR ES-SFARGV cell+ cell+ !
   0 ES-SFARGV 3 cells + !
   0 ES-SFENV !
   ES-SFZ ES-ADDR SPAWN-ABI:PATH ES-REQ!
   ES-SFARGV ES-ADDR SPAWN-ABI:ARGV ES-REQ!
   ES-SFENV ES-ADDR SPAWN-ABI:ENVP ES-REQ!
   0 SPAWN-ABI:CWD ES-REQ!
   0 SPAWN-ABI:PGROUP ES-REQ!
   0 SPAWN-ABI:BLOCKED ES-REQ!
   0 SPAWN-ABI:DATA-LIMIT ES-REQ!
   ES-SFMAP ES-ADDR SPAWN-ABI:FDS ES-REQ! ;
: ES-SFMAP! ( n n -- ) cells ES-SFMAP + ! ;       \ ( parent-fd slot -- )
: ES-SFUNMAP ( n -- ) {: n:n :}                    \ slots 0 .. n-1 closed
   0 begin dup n < while  -1 over ES-SFMAP!  1+ repeat drop ;
: ES-SFSCRIPT ( str -- ) ES-SF-SCRIPT ES-SFZ! ;
: ES-SFSPAWN ( n -- n ) SPAWN-ABI:NFDS ES-REQ!  ES-SFREQ dup spawn-fds OS-PROCESS:STARTED ;
: ES-FREE-FD ( n -- n ) begin dup ES-F-GETFD 0 fcntl 0 < 0= while 1+ repeat ;
: ES-SFREAD ( n -- n ) ES-SFBUF 16 SPAN:MAKE read ;
: ES-SFLINE? ( str n -- bool ) {: s:str got:n :}
   got s STR:LEN 1+ =  ES-SFBUF s STR:LEN >str s T-STR= and  ES-SFBUF s STR:LEN + c@ 10 = and ;
ES-SFSETUP

s" spawn-fds-pipe-on-stdout" T-LABEL
pipe 0 T=  ES-W1 !  ES-R1 !
0 0 ES-SFMAP!  ES-W1 @ 1 ES-SFMAP!  2 2 ES-SFMAP!
s" echo out" ES-SFSCRIPT  3 ES-SFSPAWN ES-SFPID !
ES-W1 @ close
s" out" ES-R1 @ ES-SFREAD ES-SFLINE? TTRUE
ES-R1 @ ES-SFREAD 0 T=
ES-R1 @ close
ES-SFPID @ wait-status 0 T=

\ Two slots below NFDS swap descriptors that sit on those same slots: placing
\ slot a from fd b and then slot b from fd a would hand both slots one pipe.
s" spawn-fds-crossing-map" T-LABEL
pipe 0 T=  ES-W1 !  ES-R1 !
pipe 0 T=  ES-W2 !  ES-R2 !
3 ES-FREE-FD ES-FA !  ES-FA @ 1+ ES-FREE-FD ES-FB !
ES-FB @ 10 < TTRUE
ES-W1 @ ES-FA @ dup2 ES-FA @ T=  ES-W1 @ close
ES-W2 @ ES-FB @ dup2 ES-FB @ T=  ES-W2 @ close
ES-FB @ 1+ ES-SFUNMAP
ES-FB @ ES-FA @ ES-SFMAP!  ES-FA @ ES-FB @ ES-SFMAP!
s" echo a >&_; echo b >&_" ES-SFSCRIPT  ES-FA @ 9 ES-SFDIGIT  ES-FB @ 21 ES-SFDIGIT
ES-FB @ 1+ ES-SFSPAWN ES-SFPID !
ES-FA @ close  ES-FB @ close
s" b" ES-R1 @ ES-SFREAD ES-SFLINE? TTRUE
s" a" ES-R2 @ ES-SFREAD ES-SFLINE? TTRUE
ES-R1 @ close  ES-R2 @ close
ES-SFPID @ wait-status 0 T=

\ A descriptor open in the parent at or above NFDS and absent from the map is
\ closed in the child.
s" spawn-fds-closes-unmapped" T-LABEL
pipe 0 T=  ES-W1 !  ES-R1 !
3 ES-FREE-FD ES-FA !
ES-FA @ 10 < TTRUE
ES-W1 @ ES-FA @ dup2 ES-FA @ T=  ES-W1 @ close
3 ES-SFUNMAP
s" echo x >&_ || exit 9" ES-SFSCRIPT  ES-FA @ 9 ES-SFDIGIT
3 ES-SFSPAWN ES-SFPID !
ES-FA @ close
ES-R1 @ ES-SFREAD 0 T=
ES-R1 @ close
ES-SFPID @ wait-status $900 T=

\ A -1 slot below NFDS closes a descriptor the parent has open there.
s" spawn-fds-closes-minus-one" T-LABEL
pipe 0 T=  ES-W1 !  ES-R1 !
3 ES-FREE-FD ES-FA !
ES-FA @ 10 < TTRUE
ES-W1 @ ES-FA @ dup2 ES-FA @ T=  ES-W1 @ close
ES-FA @ 1+ ES-SFUNMAP
s" echo x >&_ || exit 9" ES-SFSCRIPT  ES-FA @ 9 ES-SFDIGIT
ES-FA @ 1+ ES-SFSPAWN ES-SFPID !
ES-FA @ close
ES-R1 @ ES-SFREAD 0 T=
ES-R1 @ close
ES-SFPID @ wait-status $900 T=

s" spawn-fds-missing-path" T-LABEL
0 0 ES-SFMAP!  1 1 ES-SFMAP!  2 2 ES-SFMAP!
s" /nonexistent-habu-x" PATH0 ES-ADDR SPAWN-ABI:PATH ES-REQ!
3 ES-SFSPAWN -2 T=
s" spawn-fds-negative-nfds" T-LABEL
-1 ES-SFSPAWN -22 T=

create ES-STB 256 allot
create DBUF 4096 allot
create RLB 64 allot
create ES-TARGETZ
   65 c, 71 c, 69 c, 78 c, 84 c, 83 c, 46 c, 109 c, 100 c, 0 c,
create DIRBASE 8 allot
\ Two gates share one machine, and a fixed /tmp name collides with the other
\ run's mkdir (EEXIST) or rmdir.
create ES-ROOT PATH-CAP allot
variable ES-ROOT-U
create ES-JOIN PATH-CAP allot
: ES-ROOT$ ( -- str ) ES-ROOT ES-ROOT-U @ >str ;
: ES-ROOT! ( str -- ) {: s:str :}  s STR:DATA ES-ROOT s STR:LEN BYTE-COPY  s STR:LEN ES-ROOT-U ! ;
: ES-TMPZ ( str -- ^u8 ) {: name:str :}
   ES-ROOT$ name ES-JOIN FS:JOIN-PATH {: u:n :}  ES-JOIN u >str FS:>PATHZ ;
variable DFD
: U16@ ( ^u8 -- n ) {: a:^ :} a c@ a 1 + c@ 8 lshift or ;
: MODE@ ( -- n ) ES-STB 4 + U16@ ;
s" AGENTS.md" PATH0 0 access 0 T=
s" /nonexistent-habu-fs" PATH0 0 access -1 T=
package ES-PATH
: NUL ( -- ) s\" a\zb" PATH0 drop ;
s" PATH0 rejects a path holding a 0 byte" T-LABEL
' NUL E-PATH-NUL TTHROWSQ
;package
s" AGENTS.md" PATH0 ES-STB stat64 0 T=
MODE@ $F000 and $8000 = TTRUE
s" src" PATH0 ES-STB stat64 0 T=
MODE@ $F000 and $4000 = TTRUE
s" src/os/macos" PATH0 open-rd DFD !
DFD @ 0 >= TTRUE
0 DIRBASE !
DFD @ DBUF 4096 SPAN:MAKE DIRBASE getdirentries64 0 > TTRUE
DFD @ close
s" engine-suite" FS:MKTEMP-DIR ES-ROOT!
s" dir" ES-TMPZ 493 mkdir 0 T=
s" dir" ES-TMPZ ES-STB stat64 0 T=
MODE@ $F000 and $4000 = TTRUE
s" dir" ES-TMPZ rmdir 0 T=
ES-TARGETZ s" link" ES-TMPZ symlink 0 T=
s" link" ES-TMPZ ES-STB lstat64 0 T=
MODE@ $F000 and $A000 = TTRUE
s" link" ES-TMPZ RLB 64 SPAN:MAKE readlink 9 T=
RLB c@ 65 T=
s" link" ES-TMPZ unlink 0 T=
ES-ROOT$ FS:>PATHZ rmdir 0 T=

\ mmap answers an address as a number; a private cast makes it a byte pointer.
package ENGINE-SUITE
CAST: MAP>BYTES ( n -- ^u8 )
0 4096 3 $1002 -1 0 mmap dup 0 < TFALSE MAP>BYTES dup 65 swap c! c@ 65 T=
;package

: TFP ( -- bool ) 1.5 2.5 f+ 4.0 f= ;
TFP TTRUE
: TFL ( -- bool ) 1.5 2.5 f< ;
TFL TTRUE
: TFNEG ( -- bool ) -1.5 -2.5 f+ -4.0 f= ;
TFNEG TTRUE

\ exit inside a quotation targets the QUOTATION's epilogue
: TQX ( n -- n ) [: dup 0 > if exit then drop 99 ;] execute ;
5 TQX 5 T=
0 TQX 99 T=

s" " STR:LEN 0 T=

$80000000 constant ES-LINUX-DATA-VA
$44000000000 constant ES-MACOS-DATA-VA
: ES-TARGET-UNKNOWN ( -- )
   s" engine-suite: unknown target" EXIT-STATUS:FAILURE die ;

: ES-DATA-VA ( -- n )
   HB-TARGET-LINUX? if ES-LINUX-DATA-VA exit then
   HB-TARGET-MACOS? if ES-MACOS-DATA-VA exit then
   ES-TARGET-UNKNOWN ;
dbase@ rbase > TTRUE                                 \ the code region sits above __text
dbase@ PROT-PAGE-MAX 1 - and 0= TTRUE
dbase@ REGION + rbase - BL-REACH < TTRUE             \ whole region within BL's +/-128 MiB of __text
variable ES-IN-DATA                                  \ DATA sits at the target's fixed address
ES-IN-DATA NULL-PTR - ES-DATA-VA >= TTRUE
ES-IN-DATA NULL-PTR - ES-DATA-VA DATA-SIZE + < TTRUE
cp@ dbase@ - 0 > TTRUE
ndict@ 0 > TTRUE

\ time primitives: deterministic shape/range only, never exact wall time
epoch-seconds 1600000000 > TTRUE
: TEPOCH ( -- bool ) epoch-seconds 1600000000 > ;
TEPOCH TTRUE
: TEPOCH-DEPTH ( -- bool ) depth >r epoch-seconds drop depth r> = ;
TEPOCH-DEPTH TTRUE
create TEPOCH-BYTE 120 c,
: TEPOCH-AFTER-WRITEERR ( -- bool )
   99 TEPOCH-BYTE 1 >str write drop epoch-seconds 1600000000 > ;
TEPOCH-AFTER-WRITEERR TTRUE
: TEPOCH-NS ( -- bool ) epoch-seconds epoch-ns 1000000000 / swap - abs 1 <= ;
TEPOCH-NS TTRUE
\ epoch-ns advances as mono-ns does over 20 ms, to within 1 ms; reading
\ mono, epoch, mono at each end lets preemption only widen the bracket.
: TEPOCH-NS-STEP ( -- bool )
   mono-ns epoch-ns mono-ns {: m0:n e0:n m1:n :}
   begin mono-ns m1 - 20000000 >= until
   mono-ns epoch-ns mono-ns {: m2:n e1:n m3:n :}
   e1 e0 - m2 m1 - 1000000 - >=
   e1 e0 - m3 m0 - 1000000 + <=  and ;
TEPOCH-NS-STEP TTRUE
mono-ns mono-ns <= TTRUE
: TMONO-ELAPSED ( -- n ) mono-ns 0 100000 0 do i + loop drop mono-ns swap - ;
TMONO-ELAPSED 0 > TTRUE

\ register pool stress: 14 live VS values exceed the 13-reg pool
\ mid-expression -> the 14th allocation takes the spill path
: TRP ( -- n )
   1 2 3 4 5 6 7 8 9 10 11 12 13 14  + + + + + + + + + + + + + ;
TRP 105 T=

\ loop-resident registers: 12 loop-carried values + the counter (13 = the
\ full pool) survive a BEGIN/UNTIL back edge
: TLR ( -- n )
   1 2 3 4 5 6 7 8 9 10 11 12  0 begin 1 + dup 3 = until drop
   + + + + + + + + + + + ;
TLR 78 T=

: TJF ( -- n ) 2 3 +  10 4 -  +  6 7 *  + ;   \ fold: 5 + 6 + 42
TJF 53 T=
: TJB ( -- n ) 12 10 and  12 10 or  12 10 xor  +  + ;   \ fold: 8 + 14 + 6
TJB 28 T=
: TJI ( n -- n ) 100 + ;        \ imm12 mode 3: add rd, rn, #100
5 TJI 105 T=
: TJIHI ( n -- n ) 4095 + ;     \ imm12 mode 3, top of the imm12 range
1 TJIHI 4096 T=
: TJIOVER ( n -- n ) 4096 + ;   \ out of range -> probe tail-branches to base
1 TJIOVER 4097 T=
: TJINEG ( n -- n ) -1 + ;      \ negative top -> probe tail-branches to base
5 TJINEG 4 T=
\ 33 values live at once, more than a body keeps in registers: first integers,
\ then floats.
: TJSI ( -- n )
   1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
   + + + + + + + + + + + + + + + + + + + + + + + + + + + + + + + + ;
TJSI 33 T=
: TJSF ( -- bool )
   1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0
   1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0 1.0
   f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+
   f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+ f+  33.0 f= ;
TJSF TTRUE

\ A local's repeated reads, a read after a call, and reads in a loop's body:
: KL ( n -- n ) {: a:n :} a a + a + ;
5 KL 15 T=
: KC-SPILL ( -- n ) 5 ;
: KC ( n -- n ) {: a:n :} KC-SPILL drop a ;
3 KC 3 T=
: KR ( n -- n ) {: a:n :} 0 begin a + dup 15 < 0= until ;
5 KR 15 T=
: KW ( n -- n ) {: a:n :} 0 begin dup 12 < while a + repeat ;
4 KW 12 T=
\ `@` of a local's read with 15 values live, which hold every integer vreg on
\ arm64: the cell, not the address, reaches the sum.
variable KP-CELL
: KP {: a:n b:n c:n d:n e:n f:n g:n h:n i:n j:n k:n l:n m:n o:n p:^n :}
   a b c d e f g h i j k l m o p @
   + + + + + + + + + + + + + + ;
1000 KP-CELL !
1 2 3 4 5 6 7 8 9 10 11 12 13 14 KP-CELL KP 1105 T=

\ Public parser primitive: runtime and immediate paths both use the native
\ tokenizer and advance the caller's input cursor.
: TPN1 ( -- ) parse-name dup STR:LEN 5 T= STR:DATA c@ 97 T= ;
TPN1 alpha
: TPNI ( -- ) parse-name dup STR:LEN 4 T= STR:DATA c@ 98 T= ; immediate
parses: TPNI 1
: TPN2 ( -- n ) TPNI beta 7 ;
TPN2 7 T=

\ The evaluator's stack-frame pointer stays outside the virtual value stack.
EVAL-TOP-CELL VVAL-OFF VSMAX cells + >= TTRUE
EVAL-TOP-CELL CELL + DATA-START <= TTRUE
s" : TEVAL-HI-CALLEE ( n n n n n n n -- ) {: a:n b:n c:n d:n e:n f:n g:n :} a drop b drop c drop d drop e drop f drop g drop ; : TEVAL-HI-CALL ( -- ) 1 2 3 4 5 6 7 TEVAL-HI-CALLEE ;" evaluate
: TEVAL-PARSE ( -- )
   parse-name dup STR:LEN 5 T= STR:DATA c@ 103 T= ;
TEVAL-PARSE gamma

\ float VS: d-reg binops (FADD path), dup of a float constant, and a
\ loop-resident float accumulator surviving BEGIN back edges in a d-reg
: TFD ( -- bool ) 2.0 dup f+ 4.0 f= ;
TFD TTRUE
: ES-TFA ( n -- bool ) {: n:n :} 0.0 0 begin 1 + swap 1.5 f+ swap dup n = until drop 6.0 f= ;
4 ES-TFA TTRUE
\ a call spills the float (bits to the memory stack); the prim path finishes
: TF5 ( -- n ) 5 ;
: TFC ( -- bool ) 0.5 TF5 drop 0.5 f+ 1.0 f= ;
TFC TTRUE

\ float pool: deep expression spills past d8..d15 (10 live floats), the other
\ binops, and a float carried through a quotation
: TFS ( -- bool )
   1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0 10.0
   f+ f+ f+ f+ f+ f+ f+ f+ f+ 55.0 f= ;
TFS TTRUE
: TFM ( -- bool ) 3.0 4.0 f* 12.0 f= ;
TFM TTRUE
: TFV ( -- bool ) 10.0 4.0 f/ 2.5 f= ;
TFV TTRUE
: TFQ ( -- bool ) 2.0 [: 3.0 f+ ;] execute 5.0 f= ;
TFQ TTRUE
: TFG ( -- bool ) 5.0 3.0 f> ;
TFG TTRUE

\ A definition the checker rejects inside evaluate throws 70 and adds no record.
variable ES-CPX-ND
\ unsigned body with an unsafe token: the checker rejects it E-UNSAFE
: ES-CPX-BAD$ ( -- str ) s" : CPX-BAD evaluate ;" ;
\ a name longer than DNAME-INL: the definer copies it into code space before
\ the entry
: ES-CPX-BAD-EXT$ ( -- str ) s" : ES-CPX-BAD-EXTENDED-NAME evaluate ;" ;
TRUSTED: ES-CPX-BAD-EVAL ( -- ) ES-CPX-BAD$ str> evaluate ;
TRUSTED: ES-CPX-BAD-EXT-EVAL ( -- ) ES-CPX-BAD-EXT$ str> evaluate ;
: ES-CPX-BAD-RUN ( -- )
   ['] ES-CPX-BAD-EVAL catch 70 T= ;
: ES-CPX-BAD-EXT-RUN ( -- )
   ['] ES-CPX-BAD-EXT-EVAL catch 70 T= ;
REJECTION:QUIET@ 1 + REJECTION:QUIET!
ndict@ ES-CPX-ND !
ES-CPX-BAD-RUN
ES-CPX-BAD-RUN
ES-CPX-BAD-RUN
ES-CPX-BAD-RUN
s" cpx-reject-ndict" T-LABEL ndict@ ES-CPX-ND @ T=
ES-CPX-BAD-EXT-RUN
ES-CPX-BAD-EXT-RUN
ES-CPX-BAD-EXT-RUN
s" cpx-reject-ext-ndict" T-LABEL ndict@ ES-CPX-ND @ T=
REJECTION:QUIET@ 1 - REJECTION:QUIET!
: CPX-GOOD ( n -- n ) 1 + ;
6 CPX-GOOD 7 T=
: ES-CPX-GOOD-EXTENDED-NAME ( n -- n ) 2 + ;
6 ES-CPX-GOOD-EXTENDED-NAME 8 T=

: ES-SMOKE-SQ ( i64 -- i64 ) dup * >I64 ;
s" smoke-checked-compile-run" T-LABEL 7 ES-SMOKE-SQ 49 T=
s" smoke-baked-word-resolves" T-LABEL ' spawn-argv-env-cwd-io drop true TTRUE

\ After body checking, every declared type-variable quantifier must still
\ resolve to a DISTINCT variable.
NEWTYPE esnp
4 LAYOUT-BUFFER ESNP-AT esnp                  \ ESNP-AT ( n -- ^esnp ) accessor
: ESNP-ID ( esnp -- esnp ) ;
: ESNP-MERGE ( g g -- g ) nip ;

s" specialize declared quantifier to a nominal family rejects" T-LABEL
s" ESNP-SPEC ( a -- a ) ESNP-ID" CHECK-QUIET-CANDIDATE! 0 T=
s" specialize declared pointee to a nominal family rejects" T-LABEL
s" ESNP-PSPEC ( -- ^a ) 0 ESNP-AT" CHECK-QUIET-CANDIDATE! 0 T=
s" aliasing two declared quantifiers rejects" T-LABEL
s" ESNP-ALIAS ( a b -- a ) ESNP-MERGE" CHECK-QUIET-CANDIDATE! 0 T=

s" generic ID wrapper certifies" T-LABEL
s" ESNP-GEN-ID ( a -- a )" CHECK-QUIET-CANDIDATE! -1 T=
s" generic LOAD wrapper certifies" T-LABEL
s" ESNP-GEN-LOAD ( ^a -- a ) @" CHECK-QUIET-CANDIDATE! -1 T=
s" generic pointee cannot be specialized to n" T-LABEL
s" ESNP-FETCH-N ( ^a -- n ) @" CHECK-QUIET-CANDIDATE! 0 T=
s" concrete numeric pointee fetch certifies" T-LABEL
s" ESNP-FETCH-N-OK ( ^n -- n ) @" CHECK-QUIET-CANDIDATE! -1 T=

REJECTION:CAPTURE
s" ESNP-SPEC ( a -- a ) ESNP-ID" CHECK-CANDIDATE! 0 T=
s" specialize diag: E-NONPARAMETRIC-EFFECT code" T-LABEL
REJECTION:BUFFER$ s" E-NONPARAMETRIC-EFFECT" STR:CONTAINS? TTRUE
s" specialize diag: names the offending quantifier" T-LABEL
REJECTION:BUFFER$ s" type variable `a`" STR:CONTAINS? TTRUE
s" specialize diag: names the forged family" T-LABEL
REJECTION:BUFFER$ s" family `esnp`" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF

REJECTION:CAPTURE
s" ESNP-ALIAS ( a b -- a ) ESNP-MERGE" CHECK-CANDIDATE! 0 T=
s" aliasing diag: E-NONPARAMETRIC-EFFECT code" T-LABEL
REJECTION:BUFFER$ s" E-NONPARAMETRIC-EFFECT" STR:CONTAINS? TTRUE
s" aliasing diag: names both quantifiers" T-LABEL
REJECTION:BUFFER$ s" `a` and `b`" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF

REJECTION:CAPTURE
s" ESNP-ROW-PAIR ( R [ R -- S ] -- S ) drop" CHECK-CANDIDATE! 0 T=
s" row alias diag: names both rows" T-LABEL
REJECTION:BUFFER$ s" `R` and row `S`" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
REJECTION:CAPTURE
s" ESNP-ROW-BASE ( R n -- ) drop" CHECK-CANDIDATE! 0 T=
s" row alias diag: names the unnamed row" T-LABEL
REJECTION:BUFFER$ s" `R` and the unnamed row" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
REJECTION:CAPTURE
s" ESNP-ROW-CELLS ( R -- S ) 1" CHECK-CANDIDATE! 0 T=
s" row cells diag: names the row" T-LABEL
REJECTION:BUFFER$ s" `S` is bound to fixed cells" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
REJECTION:CAPTURE
true REJECTION:JSON!
s" ESNP-ROW-JSON ( R [ R -- S ] -- S ) drop" CHECK-CANDIDATE! 0 T=
false REJECTION:JSON!
s" row alias JSON: the message names both rows" T-LABEL
REJECTION:BUFFER$ s\" \"message\":\"declared row variable `R` and row `S` are unified" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
REJECTION:CAPTURE
s" ESNP-ROW-UNNAMED ( R -- ) 1" CHECK-CANDIDATE! 0 T=
s" row cells diag: names the unnamed row" T-LABEL
REJECTION:BUFFER$ s" the unnamed row is bound to fixed cells" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
REJECTION:CAPTURE
true REJECTION:JSON!
s" ESNP-ROW-UNNAMED-JSON ( R -- ) 1" CHECK-CANDIDATE! 0 T=
false REJECTION:JSON!
s" row cells JSON: the message names the unnamed row, not a quantifier" T-LABEL
REJECTION:BUFFER$ s\" \"code\":\"E-NONPARAMETRIC-EFFECT\"" STR:CONTAINS? TTRUE
REJECTION:BUFFER$ s\" \"message\":\"the unnamed row is bound to fixed cells" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF

\ the ptr instance rejects via the mismatch diagnostic, which names the family.
REJECTION:CAPTURE
s" ESNP-PSPEC ( -- ^a ) 0 ESNP-AT" CHECK-CANDIDATE! 0 T=
s" ptr-family diag names the forged family" T-LABEL
REJECTION:BUFFER$ s" esnp" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF

s" reject then re-reject is stable" T-LABEL
s" ESNP-SPEC-2 ( a -- a ) ESNP-ID" CHECK-QUIET-CANDIDATE! 0 T=
s" clean generic check after a reject certifies (state rolled back)" T-LABEL
s" ESNP-GEN-ID-2 ( a -- a )" CHECK-QUIET-CANDIDATE! -1 T=
s" plain-scalar fetch after a reject certifies" T-LABEL
s" ESNP-FETCH-N-2 ( ^n -- n ) @" CHECK-QUIET-CANDIDATE! -1 T=

\ x18 is Darwin-reserved: XNU zeroes it on any trap return, so an escaped
\ literal whose copy crosses a DATA page or a code page must not depend on it.
\ The fixtures sit at top level: evaluate cannot carry escaped literals.
: TX18-CHK ( str -- ) dup STR:LEN 150 T=  STR:DATA c@ [char] A T= ;
: TX18-QCHK ( str -- ) dup STR:LEN 180 T=  STR:DATA c@ [char] B T= ;
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" TX18-CHK
: TX18-DA ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DB ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DC ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DD ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DE ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DF ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DG ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DH ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DI ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DJ ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DK ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DL ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DM ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DN ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DO ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DP ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DQ ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DR ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DS ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DT ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DU ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DV ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DW ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
: TX18-DX ( -- )
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   S\" BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB" TX18-QCHK
   ;
TX18-DA TX18-DB TX18-DC TX18-DD TX18-DE TX18-DF TX18-DG TX18-DH TX18-DI TX18-DJ TX18-DK TX18-DL
TX18-DM TX18-DN TX18-DO TX18-DP TX18-DQ TX18-DR TX18-DS TX18-DT TX18-DU TX18-DV TX18-DW TX18-DX

package ES-SWL

\ An entry's index is ndict@ in the instant before it is published, which is how
\ a case here can name an entry without searching for it.
: REC-ADDR ( n -- n )   DREC * dbase@ + ;
\ A dictionary entry's address is an integer offset from dbase@.
CAST: N>REC ( n -- ^n )

0 constant XT-SLOT          \ a word's code address; a package entry's PUBLIC wid
1 constant PRI-WID-SLOT     \ a package entry's PRIVATE wid
5 constant WL-SLOT

variable NS-IDX
variable RET1-IDX
variable RET2-IDX

public

: ENTRY-CELL ( n n -- n ) {: idx:n slot:n :}
   idx REC-ADDR N>REC slot cells + @ ;

: ENTRY-XT ( n -- n )    XT-SLOT ENTRY-CELL ;
: ENTRY-WID ( n -- n )   WL-SLOT ENTRY-CELL ;

: MARK-NS ( -- )    ndict@ NS-IDX ! ;
: MARK-RET1 ( -- )  ndict@ RET1-IDX ! ;
: MARK-RET2 ( -- )  ndict@ RET2-IDX ! ;

: NS-WID ( -- n )       NS-IDX @ ENTRY-WID ;
: PKG-PUB-WID ( -- n )  NS-IDX @ ENTRY-XT ;
: PKG-PRI-WID ( -- n )  NS-IDX @ PRI-WID-SLOT ENTRY-CELL ;
: NS-XT ( -- n )        NS-IDX @ ENTRY-XT ;
: RET-WID ( -- n )      RET1-IDX @ ENTRY-WID ;
: RET1-XT ( -- n )      RET1-IDX @ ENTRY-XT ;
: RET2-XT ( -- n )      RET2-IDX @ ENTRY-XT ;

;package

ES-SWL:MARK-NS
package ES-SWL-NS
: ES-SWL-PRIV ( -- n ) 6 ;
public
: ES-SWL-PUB ( -- n ) 7 ;
;package

s" search-wl: a package entry carries the namespace marker" T-LABEL
ES-SWL:NS-WID -1 T=
s" search-wl: the namespace key names the package entry" T-LABEL
s" ES-SWL-NS" ES-SWL:NS-WID search-wl  ES-SWL:NS-XT T=
s" search-wl: a package name is not a global tail" T-LABEL
s" ES-SWL-NS" 0 search-wl 0 T=
s" search-wl: a public tail lives in the public wordlist only" T-LABEL
s" ES-SWL-PUB" ES-SWL:PKG-PRI-WID search-wl 0 T=
s" ES-SWL-PUB" 0 search-wl 0 T=
s" search-wl: a private tail lives in the private wordlist only" T-LABEL
s" ES-SWL-PRIV" ES-SWL:PKG-PUB-WID search-wl 0 T=
s" search-wl: the reference spelling is case-folded" T-LABEL
s" ES-NAME-CAP" 0 search-wl 0 T<>
s" ES-NAME-CAP" 0 search-wl  s" es-name-cap" 0 search-wl T=
s" search-wl: a prefix of a live tail is not that tail" T-LABEL
s" ES-NAME-CA" 0 search-wl 0 T=
s" ES-NAME-CAPX" 0 search-wl 0 T=

\ Evaluating a source publishes what it defines and nothing else, so an entry's
\ index is still ndict@ in the instant before it.
ES-SWL:MARK-RET1
s" : ES-SWL-U ( -- n ) 1 ;" ES-RES-REJECT:OUTCOME 0 T=
s" search-wl: a live global tail is its own entry" T-LABEL
s" ES-SWL-U" 0 search-wl  ES-SWL:RET1-XT T=
undefine ES-SWL-U
s" search-wl: a retired entry leaves the wordlist it was published in" T-LABEL
s" ES-SWL-U" 0 search-wl 0 T=
s" search-wl: the retired key still names it" T-LABEL
s" ES-SWL-U" ES-SWL:RET-WID search-wl  ES-SWL:RET1-XT T=
ES-SWL:MARK-RET2
s" : ES-SWL-U ( -- n ) 2 ;" ES-RES-REJECT:OUTCOME 0 T=
s" search-wl: the replacement owns the tail" T-LABEL
s" ES-SWL-U" 0 search-wl  ES-SWL:RET2-XT T=
s" search-wl: one retired entry is still the retired key's answer" T-LABEL
s" ES-SWL-U" ES-SWL:RET-WID search-wl  ES-SWL:RET1-XT T=
undefine ES-SWL-U
s" search-wl: with both entries retired the LAST one is the answer" T-LABEL
s" ES-SWL-U" ES-SWL:RET-WID search-wl  ES-SWL:RET2-XT T=
s" search-wl: and the tail is gone from the wordlist" T-LABEL
s" ES-SWL-U" 0 search-wl 0 T=

\ With the odd allots between them, an engine that does not align cannot place
\ both B and C on a cell boundary.
create ES-ALIGN-A 1 allot
create ES-ALIGN-B 1 allot
create ES-ALIGN-C 3 allot
variable ES-ALIGN-V
s" create: a data field after a byte-sized allot is cell-aligned" T-LABEL
ES-ALIGN-B NULL-PTR - CELL 1- and 0 T=
s" create: consecutive byte-sized allots each start on a cell" T-LABEL
ES-ALIGN-C NULL-PTR - CELL 1- and 0 T=
s" variable: a variable after byte-sized storage is cell-aligned" T-LABEL
ES-ALIGN-V NULL-PTR - CELL 1- and 0 T=

\ The three regions sit at consecutive odd offsets from one another on an engine
\ that does not align, so at least two of the three cases fail there.
package ES-ALIGN-TEST
public
SUMTYPE esal
   VARIANT value n ;VARIANT
;SUMTYPE
create PAD-LB 1 allot
1 LAYOUT-BUFFER LB esal
create PAD-TV 1 allot
TYPED-VARIABLE TV esal
DEFER-LAYOUT-BUFFER DC esal
create PAD-DC 1 allot
2 DC-BIND
;package
s" layout-buffer: a layout buffer after a byte-sized allot is cell-aligned" T-LABEL
0 ES-ALIGN-TEST:LB NULL-PTR - CELL 1- and 0 T=
s" typed-variable: a typed variable after a byte-sized allot is cell-aligned" T-LABEL
ES-ALIGN-TEST:TV NULL-PTR - CELL 1- and 0 T=
s" defer-layout-buffer: a column bound after a byte-sized allot is cell-aligned" T-LABEL
0 ES-ALIGN-TEST:DC NULL-PTR - CELL 1- and 0 T=

\ An interpreted `s"` allots its bytes, so the label goes down before the align.
create ES-ALIGN-D 1 allot
s" align: rounds the data pointer up to a cell" T-LABEL
align here NULL-PTR - CELL 1- and 0 T=
s" align: leaves an aligned data pointer in place" T-LABEL
align here align here - 0 T=

T-REPORT
