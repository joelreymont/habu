\ string.f - checked byte-string helpers over pointer and length (package STR);
\ no word assumes NUL termination. It loads in the kernel after cell.f and
\ pointer-storage.f and requires nothing.
\ STORAGE CLASS: pure.

package STR
public
EXPORT STR:data
EXPORT STR:len
9 constant TAB
10 constant LF
13 constant CR
32 constant SPACE
96 constant BEFORE-LOWER-A
123 constant AFTER-LOWER-Z
43 constant PLUS
45 constant MINUS
48 constant ZERO
10 constant BASE
97 constant LOWER-A
102 constant LOWER-F
16 constant HEX-BASE
16 constant HEX-MAX-DIGITS
19 constant I64-DIGITS
255 constant BYTE-MAX
$7FFFFFFFFFFFFFFF constant MAX-I64
MAX-I64 negate 1 - constant MIN-I64
create MAX-I64$ 57 c, 50 c, 50 c, 51 c, 51 c, 55 c, 50 c, 48 c, 51 c, 54 c, 56 c, 53 c, 52 c, 55 c, 55 c, 53 c, 56 c, 48 c, 55 c,
create MIN-I64$ 57 c, 50 c, 50 c, 51 c, 51 c, 55 c, 50 c, 48 c, 51 c, 54 c, 56 c, 53 c, 52 c, 55 c, 55 c, 53 c, 56 c, 48 c, 56 c,

: TRUE ( -- bool )
   0 0= ;

: FALSE ( -- bool )
   TRUE 0= ;

\ Only A-Z change: a byte less 65, modulo 256, less 26 is negative for them
\ alone, and its sign bits shifted down to bit 5 make SPACE. Without a branch
\ T0 copies the word into its callers.
: ASCII-LOWER ( u8 -- u8 )
   dup [char] A - BYTE-MAX and 26 - 58 rshift SPACE and or >U8 ;

private
\ A byte lowers as ASCII-LOWER lowers it; any other n stays.
: ASCII-LOWER-N ( n -- n )
   dup >U8 over = if >U8 ASCII-LOWER then ;

public
\ The guarded lowercase range shifts to 65..90, below the u8 limit.
: ASCII-UPPER ( u8 -- u8 )
   dup BEFORE-LOWER-A > over AFTER-LOWER-Z < and if SPACE - >U8 then ;

: =CI ( str str -- bool ) {: s:str t:str :}
   s STR:LEN t STR:LEN <> if 0 0= 0= exit then
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ ASCII-LOWER over t STR:DATA + c@ ASCII-LOWER <> if
         drop 0 0= 0= exit
      then
      1+
   repeat drop 0 0= ;

: COUNT-CHAR ( str n -- n ) {: s:str c :}
   0 0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ c = if swap 1+ swap then
      1+
   repeat drop ;

: LTRIM ( str -- str ) {: s:str :}
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@
      dup SPACE = over TAB = or over LF = or swap CR = or
      0= if dup s STR:DATA + s STR:LEN rot - >str exit then
      1+
   repeat drop s STR:DATA 0 >str ;

: RTRIM ( str -- str ) {: s:str :}
   s STR:LEN begin dup 0 > while
      s STR:DATA over 1- + c@
      dup SPACE = over TAB = or over LF = or swap CR = or
      if 1- else s STR:DATA swap >str exit then
   repeat drop s STR:DATA 0 >str ;

: TRIM ( str -- str )
   LTRIM RTRIM ;

\ The COUNT bytes from OFFSET; OFFSET + COUNT is at most the text's length.
: SLICE ( str n n -- str ) {: s:str off:n count:n :}
   s STR:DATA off + count >str ;

: SPLIT-NEXT ( str n n -- str n bool ) {: s:str sep start :}
   start 0 < if s STR:DATA 0 >str start FALSE exit then
   start s STR:LEN > if s STR:DATA 0 >str start FALSE exit then
   start begin dup s STR:LEN < while
      dup s STR:DATA + c@ sep = if
         s STR:DATA start + over start - >str swap 1+ TRUE exit
      then
      1+
   repeat drop
   s STR:DATA start + s STR:LEN start - >str s STR:LEN 1+ TRUE ;

\ Calls the quotation with each piece SPLIT-NEXT gives, in order, from 0.
: EACH-SPLIT ( str n [ str -- ] -- ) {: s:str sep:n q :}
   0 begin s sep rot SPLIT-NEXT while
      swap q execute
   repeat 2drop ;

\ The text before the first byte c and the text after it, and whether the
\ text holds c; without c, the whole text, an empty text and false.
: CUT ( str n -- str str bool )
   {: s:str c:n :}
   s c 0 SPLIT-NEXT drop {: before:str next:n :}
   next s STR:LEN > if
      before s STR:DATA s STR:LEN + 0 >str FALSE exit
   then
   before s next s STR:LEN next - SLICE TRUE ;

: DIGIT? ( n -- bool )
   dup ZERO 1- > swap ZERO BASE + < and ;

: DIGIT-VALUE ( n -- n )
   ZERO - ;

: HEX-DIGIT? ( n -- bool )   \ 0-9, A-F or a-f
   dup DIGIT? if drop TRUE exit then
   ASCII-LOWER-N dup LOWER-A < swap LOWER-F > or 0= ;

: ALNUM? ( n -- bool )   \ 0-9, A-Z or a-z
   dup DIGIT? if drop TRUE exit then
   ASCII-LOWER-N dup BEFORE-LOWER-A >
   swap AFTER-LOWER-Z < and ;

: HEX-DIGIT-VALUE ( n -- n )   \ the value of a byte HEX-DIGIT? accepts
   dup DIGIT? if DIGIT-VALUE exit then
   ASCII-LOWER-N LOWER-A - BASE + ;

: DIGITS? ( str -- bool ) {: s:str :}
   s STR:LEN 0= if FALSE exit then
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ DIGIT? 0= if drop FALSE exit then
      1+
   repeat drop TRUE ;

: DIGITS<= ( str str -- bool ) {: s:str t:str :}
   s STR:LEN t STR:LEN < if TRUE exit then
   s STR:LEN t STR:LEN > if FALSE exit then
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ over t STR:DATA + c@ <> if
         dup s STR:DATA + c@ swap t STR:DATA + c@ < exit
      then
      1+
   repeat drop TRUE ;

: = ( str str -- bool )
   {: s:str t:str :}
   s STR:LEN t STR:LEN <> if 0 0= 0= exit then
   s STR:LEN CELL - {: last:n :}
   0
   \ Read only the complete-cell prefix.
   begin dup last <= while
      dup s STR:DATA + CELL-VIEW @ over t STR:DATA + CELL-VIEW @ <> if
         drop 0 0= 0= exit
      then
      CELL +
   repeat
   begin dup s STR:LEN < while
      dup s STR:DATA + c@ over t STR:DATA + c@ <> if drop 0 0= 0= exit then
      1+
   repeat drop 0 0= ;

: STARTS-WITH? ( str str -- bool ) {: s:str t:str :}
   s STR:LEN t STR:LEN < if 0 0= 0= exit then
   s STR:DATA t STR:LEN >str t = ;

: ENDS-WITH? ( str str -- bool ) {: s:str t:str :}
   s STR:LEN t STR:LEN < if 0 0= 0= exit then
   s STR:DATA s STR:LEN t STR:LEN - + t STR:LEN >str t = ;

\ Whether no byte of s is above 0x7F.
: ASCII? ( str -- bool ) {: s:str :}
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ $7F > if drop FALSE exit then
      1+
   repeat drop TRUE ;

private
EXPORT BOOT:cell-mark-room
EXPORT POINTER-STORAGE:SCRATCH-CELLS

\ TWO-WAY is Crochemore-Perrin Two-Way, as glibc's memmem: time linear in
\ both texts, no storage. The needle t, m bytes, splits after offset ell
\ at its critical factorization: the right part is the shorter of t's
\ maximal suffixes under the byte order and under its reverse, and p is its
\ period. Each window of the haystack is compared right of the split first,
\ then leftward. A right mismatch at i shifts the window by i - ell. A left
\ mismatch shifts it by p when t's first ell + 1 bytes repeat p bytes on,
\ and the shifted window's first m - p bytes are then known equal (the
\ memory); otherwise by one more than the longer part, nothing known.
\ Where nothing is known, the windows that lack t's pair are passed first,
\ eight at a time: the byte right of the split and the one after it, or t's
\ first where the right part is one byte.
\ With ci set every comparison, order included, is of bytes folded as =CI
\ folds them, so the search runs on that folded alphabet.

\ The byte folded as =CI folds it when ci is set.
: FOLD ( u8 bool -- u8 )
   if ASCII-LOWER then ;

\ x[j+k] minus x[ms+k], negated when inv: the maximal-suffix order.
: SUF-ORDER ( str bool bool n n n -- n )
   {: x:str inv:bool ci:bool ms:n j:n k:n :}
   x STR:DATA j k + + c@ ci FOLD x STR:DATA ms k + + c@ ci FOLD -
   inv if negate then ;

\ The suffix scan's next state after a comparison of order d: a smaller
\ byte lengthens the period to the whole scan, an equal one steps within
\ it, a larger one moves the suffix to start after j.
: SUF-NEXT ( n n n n n -- n n n n )
   {: d:n ms:n j:n k:n p:n :}
   d 0< if ms j k + 1 j k + ms - exit then
   d 0 > if j j 1+ 1 1 exit then
   k p <> if ms j k 1+ p exit then
   ms j p + 1 p ;

\ The offset before x's maximal suffix in the order, and its period.
: MAX-SUF ( str bool bool -- n n )
   {: x:str inv:bool ci:bool :}
   -1 0 1 1 begin {: ms:n j:n k:n p:n :}
      x STR:LEN j k + > 0= if ms p exit then
      x inv ci ms j k SUF-ORDER ms j k p SUF-NEXT
   again ;

\ The critical factorization: t splits after offset ell, and p is the
\ period of the part right of it.
: CRIT-FACTOR ( str bool -- n n )
   {: t:str ci:bool :}
   t FALSE ci MAX-SUF t TRUE ci MAX-SUF {: e1:n p1:n e2:n p2:n :}
   e1 e2 > if e1 p1 else e2 p2 then ;

\ The window shift after a left mismatch and the last offset it leaves
\ known equal: p and m - p - 1 when the left part repeats p bytes on, else
\ one more than the longer part and -1.
: TW-SHIFT ( str bool n n -- n n )
   {: t:str ci:bool ell:n p:n :}
   t STR:DATA ell 1+ >str  t STR:DATA p + ell 1+ >str
   ci if =CI else = then if
      p  t STR:LEN p - 1- exit
   then
   ell 1+ t STR:LEN ell - 1- max 1+  -1 ;

\ Byte i of the bytes at p, folded.
: BYTE-AT ( n ^u8 bool -- u8 )
   {: i:n p:^u8 ci:bool :} p i + c@ ci FOLD ;

\ Where w first differs from t split after ell, offsets 0 to mem known
\ equal: an offset right of the split, t's length when the left part
\ differs, or -1 when w is t.
: TW-CHECK ( str str bool n n -- n )
   {: w:str t:str ci:bool ell:n mem:n :}
   ell mem max 1+ begin dup t STR:LEN < while
      dup w STR:DATA ci BYTE-AT  over t STR:DATA ci BYTE-AT <> if exit then
   1+ repeat drop
   ell begin dup mem > while
      dup w STR:DATA ci BYTE-AT  over t STR:DATA ci BYTE-AT <> if
         drop t STR:LEN exit
      then
   1- repeat drop -1 ;

$0101010101010101 constant EACH-1
$8080808080808080 constant EACH-80
$DFDFDFDFDFDFDFDF constant EACH-CASELESS

\ The top bit of each zero byte of x, and maybe of bytes above the first; a
\ borrow runs only upward, so the lowest is exact.
: ZERO-BYTES ( n -- n )
   dup EACH-1 - swap invert and EACH-80 and ;

\ Where x differs from a or y from b, in the bits of keep.
: PAIR-DIFF ( n n n n n -- n )
   {: x:n y:n a:n b:n keep:n :}
   x a xor  y b xor  or keep and ;

\ The first window of s from j0 on that may hold t's pair, else one past the
\ last. With ci set no byte's case bit counts, so it may still lack the pair.
: NEXT-WINDOW ( str str bool n n -- n )
   {: s:str t:str ci:bool ell:n j0:n :}
   ell 1+  ell 2 + dup t STR:LEN < 0= if drop 0 then {: o1:n o2:n :}
   t STR:DATA o1 + c@ EACH-1 *  t STR:DATA o2 + c@ EACH-1 * {: a:n b:n :}
   ci if EACH-CASELESS else -1 then {: keep:n :}
   s STR:DATA o1 +  s STR:DATA o2 +  s STR:LEN t STR:LEN -
   {: p:^u8 q:^u8 last:n :}
   \ Cells are read only while eight windows are left, so they end inside s.
   j0 begin dup 7 + last <= while
      dup p + CELL-VIEW @  over q + CELL-VIEW @
      a b keep PAIR-DIFF ZERO-BYTES
      dup 0<> if trailing-zeros 3 rshift + exit then drop
   CELL + repeat
   begin dup last <= while
      dup p + c@  over q + c@
      a b keep PAIR-DIFF BYTE-MAX and 0= if exit then
   1+ repeat ;

\ The first offset of t in s at or after start, else -1; t is not empty
\ and start is in [0, s's length].
: TWO-WAY ( str str n bool -- n )
   {: s:str t:str start:n ci:bool :}
   s STR:LEN t STR:LEN - {: last:n :}
   start last > if -1 exit then
   t ci CRIT-FACTOR {: ell:n p:n :}
   t ci ell p TW-SHIFT {: per:n rem:n :}
   start -1 begin {: j0:n mem:n :}
      mem 0< if s t ci ell j0 NEXT-WINDOW else j0 then {: j:n :}
      j last > if -1 exit then
      s j t STR:LEN SLICE t ci ell mem TW-CHECK {: c:n :}
      c 0< if j exit then
      t STR:LEN c > if j c + ell - -1 else j per + rem then
   again ;

public

\ Each search starts at the end of the last hit, so hits never overlap.
\ A search costs time linear in the text it passes and in t, and the text
\ holds at most its length over t's of them, so the count is linear too.
: COUNT-SUB ( str str -- n )     \ non-overlapping occurrences of b in a; empty needle -> 0
   {: s:str t:str :}
   t STR:LEN 0= if 0 exit then
   0 0 begin {: n:n j:n :}
      s t j FALSE TWO-WAY {: k:n :}
      k 0< if n exit then
      n 1+ k t STR:LEN +
   again ;

\ Unsigned byte order, a shorter equal prefix first; no case, locale or UTF-8.
: < ( str str -- bool )
   {: s:str t:str :}
   s STR:LEN t STR:LEN min {: common:n :}
   common CELL - {: last:n :}
   0
   \ Skips the prefix's equal complete cells. An unequal cell's first unequal
   \ byte decides; past the last complete cell, bytes, then lengths, decide.
   begin
      dup last <= if
         dup s STR:DATA + CELL-VIEW @ over t STR:DATA + CELL-VIEW @ xor
         dup 0<> if
            \ Every target is little-endian: the lowest set bit's byte
            \ is the first unequal one.
            trailing-zeros 3 rshift +
            dup s STR:DATA + c@ swap t STR:DATA + c@ < exit
         then drop 0 0=
      else 0 0= 0= then
   while CELL + repeat
   begin dup common < while
      dup s STR:DATA + c@ over t STR:DATA + c@
      2dup <> if < swap drop exit then
      2drop 1+
   repeat drop s STR:LEN t STR:LEN < ;

global

: SCRATCH-BUFFER: ( n -- )
   here over SCRATCH-CELLS cell-mark-room
   create SCRATCH-ALLOT does> ( -- ^u8 ) ;

;package

: BUFFER: ( n -- )
   create allot does> ( -- ^u8 ) ;
