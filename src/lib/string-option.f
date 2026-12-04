\ string-option.f - the STR words that answer option<a> and the string builders.
\ They load after the kernel: option<a> is an ENUM, and kernel files build ENUM
\ with STR's folded comparison; the builders throw error.f's E-STR-CAPACITY
\ instead of truncating, and the SB builder keeps its text in task data.
\ STORAGE CLASS: the SB builder is TASK-LOCAL (SB-BUF); the BUF-* family is
\ CALLER-OWNED, the builder for one shared by two tasks; the rest is pure.
\
\ FIND-SUB-FROM is Crochemore-Perrin Two-Way, as glibc's memmem: time linear
\ in both texts, no storage. The needle t, m bytes, splits after offset ell
\ at its critical factorization: the right part is the shorter of t's
\ maximal suffixes under the byte order and under its reverse, and p is its
\ period. Each window of the haystack is compared right of the split first,
\ then leftward. A right mismatch at i shifts the window by i - ell. A left
\ mismatch shifts it by p when t's first ell + 1 bytes repeat p bytes on,
\ and the shifted window's first m - p bytes are then known equal (the
\ memory); otherwise by one more than the longer part, nothing known.

s" src/lib/error.f" required
s" src/lib/adt/option.f" required
s" src/lib/string.f" required

STRING-ABI:SB-BUF-BYTES constant SB-CAP

package STR
private EXPORT BOOT:data-base
EXPORT STRING-ABI:SB-BUF-OFF
EXPORT STRING-ABI:SB-LEN-OFF
public
\ Here a bare = or < is STR's string word, so integer tests avoid both.

: INDEX-OF ( str n -- option<idx> ) {: s:str c:n :}   \ SOME first index of byte c, else NONE
   0 begin s STR:LEN over > while
      dup s STR:DATA + c@ c <> 0= if >IDX OPTION:SOME exit then
      1+
   repeat drop OPTION:NONE ;

private
: SIGNIFICANT ( str -- str ) {: s:str :}   \ digits s holds after its leading zeros, at least one
   0 begin s STR:LEN 1- over > if dup s STR:DATA + c@ ZERO <> 0= else FALSE then while
      1+
   repeat s STR:DATA over + s STR:LEN rot - >str ;
public

: PARSE-POS ( str -- option<n> ) {: s:str :}   \ SOME parsed nonnegative bounded i64, else NONE
   s DIGITS? 0= if OPTION:NONE exit then
   s SIGNIFICANT MAX-I64$ I64-DIGITS >str DIGITS<= 0= if OPTION:NONE exit then
   0 0 begin s STR:LEN over > while
      swap BASE * over s STR:DATA + c@ DIGIT-VALUE + swap
      1+
   repeat drop OPTION:SOME ;

: PARSE-NEG ( str -- option<n> ) {: s:str :}   \ SOME parsed negative bounded i64, else NONE
   s DIGITS? 0= if OPTION:NONE exit then
   s SIGNIFICANT MIN-I64$ I64-DIGITS >str DIGITS<= 0= if OPTION:NONE exit then
   0 0 begin s STR:LEN over > while
      swap BASE * over s STR:DATA + c@ DIGIT-VALUE - swap
      1+
   repeat drop OPTION:SOME ;

: >NUMBER? ( str -- option<n> ) {: s:str :}   \ SOME optional-sign bounded i64, else NONE
   s STR:LEN 0= if OPTION:NONE exit then
   s STR:DATA c@ MINUS <> 0= if
      s STR:LEN 1 <> 0= if OPTION:NONE exit then
      s STR:DATA 1+ s STR:LEN 1- >str PARSE-NEG exit
   then
   s STR:DATA c@ PLUS <> 0= if
      s STR:LEN 1 <> 0= if OPTION:NONE exit then
      s STR:DATA 1+ s STR:LEN 1- >str PARSE-POS exit
   then
   s PARSE-POS ;

\ Sixteen digits fill the cell, so the top digit sets the sign bit and
\ FFFFFFFFFFFFFFFF is -1: the bit pattern, not a bounded magnitude.
: HEX>NUMBER? ( str -- option<n> )   \ SOME the cell the 1..16 hex digits spell, else NONE
   {: s:str :}
   s STR:LEN 0= if OPTION:NONE exit then
   s STR:LEN HEX-MAX-DIGITS > if OPTION:NONE exit then
   0 0 begin s STR:LEN over > while
      dup s STR:DATA + c@ dup HEX-DIGIT? 0= if drop 2drop OPTION:NONE exit then
      HEX-DIGIT-VALUE rot HEX-BASE * + swap
      1+
   repeat drop OPTION:SOME ;

private

\ x[j+k] minus x[ms+k], negated when inv: the maximal-suffix order.
: SUF-ORDER ( str bool n n n -- n )
   {: x:str inv:bool ms:n j:n k:n :}
   x STR:DATA j k + + c@ x STR:DATA ms k + + c@ -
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
: MAX-SUF ( str bool -- n n )
   {: x:str inv:bool :}
   -1 0 1 1 begin {: ms:n j:n k:n p:n :}
      x STR:LEN j k + > 0= if ms p exit then
      x inv ms j k SUF-ORDER ms j k p SUF-NEXT
   again ;

\ The critical factorization: t splits after offset ell, and p is the
\ period of the part right of it.
: CRIT-FACTOR ( str -- n n )
   {: t:str :}
   t FALSE MAX-SUF t TRUE MAX-SUF {: e1:n p1:n e2:n p2:n :}
   e1 e2 > if e1 p1 else e2 p2 then ;

\ The window shift after a left mismatch and the last offset it leaves
\ known equal: p and m - p - 1 when the left part repeats p bytes on, else
\ one more than the longer part and -1.
: TW-SHIFT ( str n n -- n n )
   {: t:str ell:n p:n :}
   t STR:DATA ell 1+ >str  t STR:DATA p + ell 1+ >str = if
      p  t STR:LEN p - 1- exit
   then
   ell 1+ t STR:LEN ell - 1- max 1+  -1 ;

\ Whether byte i of the window w is byte i of t.
: SAME? ( str str n -- bool )
   {: w:str t:str i:n :}
   w STR:DATA i + c@ t STR:DATA i + c@ <> 0= ;

\ The first offset from i0 where w and t differ, else t's length.
: SCAN-RIGHT ( str str n -- n )
   {: w:str t:str i0:n :}
   i0 begin {: i:n :} i
      t STR:LEN i > if w t i SAME? else FALSE then
   while 1+ repeat ;

\ The first offset down from i0 above lo where w and t differ; at most lo
\ when none does.
: SCAN-LEFT ( str str n n -- n )
   {: w:str t:str i0:n lo:n :}
   i0 begin {: i:n :} i
      i lo > if w t i SAME? else FALSE then
   while 1- repeat ;

\ Where w first differs from t split after ell, offsets 0 to mem known
\ equal: an offset right of the split, t's length when the left part
\ differs, or -1 when w is t.
: TW-CHECK ( str str n n -- n )
   {: w:str t:str ell:n mem:n :}
   w t ell mem max 1+ SCAN-RIGHT {: i:n :}
   t STR:LEN i > if i exit then
   w t ell mem SCAN-LEFT mem > if i exit then
   -1 ;

\ The first offset of t in s at or after start, with t not empty.
: TWO-WAY ( str str n -- option<idx> )
   {: s:str t:str start:n :}
   t CRIT-FACTOR {: ell:n p:n :}
   t ell p TW-SHIFT {: per:n rem:n :}
   start -1 begin {: j:n mem:n :}
      j s STR:LEN t STR:LEN - > if OPTION:NONE exit then
      s j t STR:LEN SLICE t ell mem TW-CHECK {: c:n :}
      c 0< if j >IDX OPTION:SOME exit then
      t STR:LEN c > if j c + ell - -1 else j per + rem then
   again ;

public

\ An offset into the whole text; NONE for a start outside [0, length].
: FIND-SUB-FROM ( str str n -- option<idx> )   \ SOME first offset of b in a at or after start, else NONE
   {: s:str t:str start:n :}
   start 0< start s STR:LEN > or if OPTION:NONE exit then
   t STR:LEN 0= if start >IDX OPTION:SOME exit then
   s t start TWO-WAY ;

: FIND-SUB ( str str -- option<idx> )   \ SOME first offset of b in a (empty needle -> SOME 0), else NONE
   0 FIND-SUB-FROM ;

: CONTAINS? ( str str -- bool )
   FIND-SUB MATCH option
     none OF FALSE ENDOF
     some OF drop TRUE ENDOF
   ;MATCH ;

: CONTAINS-CI? ( str str -- bool )   \ whether a holds b, letters compared as =CI compares them
   {: s:str t:str :}
   0 begin dup s STR:LEN t STR:LEN - <= while
      dup s STR:DATA + t STR:LEN >str t =CI if drop TRUE exit then
      1+
   repeat drop FALSE ;

global

\ TASK-LOCAL: `data-base` is the running task's DATA region, at STRING-ABI's
\ offsets (src/habu/layout.f). A fresh region is zeroed, so a new task's cursor
\ starts at zero.
: SB-BUF ( -- ^u8 )
   data-base SB-BUF-OFF + BYTE-VIEW ;

: SB-LEN ( -- ^n )
   data-base SB-LEN-OFF + ;
;package

: STR-LEN ( n -- len )
   >LEN ;

: STR-OFF ( n -- off )
   >OFF ;

: STR-COUNT ( n -- count )
   >COUNT ;

: SB-CHECK-LEN-ROOM ( len -- ) {: add :}
   add LEN>N SB-CAP SB-LEN @ - > if E-STR-CAPACITY throw then ;

: SB-CHECK-ROOM ( n -- )
   STR-LEN SB-CHECK-LEN-ROOM ;

: SB-RESET ( -- )
   0 SB-LEN ! ;

: SB-APPEND ( str -- ) {: s:str :}
   s STR:LEN SB-CHECK-ROOM
   s STR:DATA SB-BUF SB-LEN @ + s STR:LEN BYTE-COPY
   SB-LEN @ s STR:LEN + SB-LEN ! ;

: SB-APPEND-C ( n -- ) {: c :}
   1 SB-CHECK-ROOM
   c SB-BUF SB-LEN @ + c!
   SB-LEN @ 1+ SB-LEN ! ;

: SB$ ( -- str )
   SB-BUF SB-LEN @ >str ;

: BUF-CHECK-LEN ( len len ^len -- )
   {: add cap lenp:^ :}
   lenp @ LEN>N cap LEN>N > if E-STR-CAPACITY throw then
   add LEN>N cap LEN>N lenp @ LEN>N - > if E-STR-CAPACITY throw then ;

: BUF-RESET ( ^len -- )
   0 >LEN swap ! ;

: BUF-LEN@ ( ^len -- n )
   @ LEN>N ;

: BUF-APPEND-LEN ( str ^u8 len ^len -- )
   {: src:str dst:^ cap lenp:^ :}
   src STR:LEN STR-LEN cap lenp BUF-CHECK-LEN
   src STR:DATA dst lenp @ LEN>N + src STR:LEN BYTE-COPY
   lenp @ LEN>N src STR:LEN + >LEN lenp ! ;

: BUF-APPEND ( str ^u8 n ^len -- )
   {: src:str dst:^ cap lenp:^ :}
   src dst cap STR-LEN lenp BUF-APPEND-LEN ;

: BUF-APPEND-C ( n ^u8 n ^len -- )
   {: c dst:^ cap lenp:^ :}
   1 >LEN cap STR-LEN lenp BUF-CHECK-LEN
   c dst lenp @ LEN>N + c!
   lenp @ LEN>N 1+ >LEN lenp ! ;
