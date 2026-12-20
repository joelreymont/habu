\ t0-addr.f - tier 0's data addresses kept in vregs within a word, package
\ T0-ADDR. Each case gives a wrong value on arm64 when a mention takes a vreg
\ that no longer holds its address; the leaf loop's also fails there when it
\ builds its address inside the loop, and the task slot's when its read or
\ write takes more words than a variable's.

require src/lib/test/assert.f
require src/lib/task.f
HB-TARGET-ARM64? [if] require src/habu/code-bytes.f [then]

package T0-ADDR
private

variable TA-X                           \ TA-Y's address, as a number
variable TA-Y
variable TA-Z
variable TA-P
variable TA-D
variable TA-Q
variable TA-R
variable TA-B
variable TA-V
TASK:+USER TA-U n                       \ more than a page below its area's end
TYPED-VARIABLE TA-S str
TASK:+USER TA-PS str

\ Thirteen values leave one free vreg, so TA-X's fetch writes over its address and the second
\ mention builds it again; `execute` keeps WRITTEN from being replayed.
: WRITTEN ( n n n n n n n n n n n n n -- n )
   {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n a12:n :}
   a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12
   TA-X @  TA-X @  -
   + + + + + + + + + + + + + ;

\ Each arm keeps an address in the same vreg, so the join keeps neither.
: JOINED ( bool -- n )
   if TA-X @ drop else TA-Z @ TA-Z @ - drop then  TA-X @ ;

\ Thirteen values leave one free vreg. Each arm ends with TA-P's address, plus 8 or
\ not, as a number in the same entry: the join keeps no address there.
: CASED ( n n n n n n n n n n n n n n -- n )
   {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n a12:n s:n :}
   s case
      1 of a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 TA-P NULL-PTR - 8 + endof
      >r a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 TA-P NULL-PTR - r>
   endcase
   TA-P @ >r 2drop 2drop 2drop 2drop 2drop 2drop 2drop r> ;

\ The loop's head keeps TA-Q's address; an odd round's thirteen values leave only its vreg
\ free, so TA-R's address goes there and the back edge builds TA-Q's again.
: OVERRUN ( n -- n )
   TA-Q @ swap begin
      swap TA-Q @ + swap
      dup 1 and 0<> if
         dup 2 * dup 3 * dup 4 * dup 5 * dup 6 * dup 7 * dup 8 * dup 9 * dup 10 *
         dup 11 * dup 12 *  TA-R NULL-PTR -  + + + + + + + + + + +
         rot + swap
      then
   1- dup 0= until drop ;

\ A copy word whose replay builds TA-D's address twice.
: TA-DOWN ( -- ) TA-D @ 1 - TA-D ! ;
: DOWNED ( -- n ) TA-DOWN TA-DOWN TA-D @ ;

\ A leaf loop whose body alone mentions TA-B: its entry builds the address once.
: LOOPED ( n -- n ) 0 swap 0 ?do TA-B @ + loop ;

: U@ ( -- n ) TA-U @ ;
: U! ( n -- ) TA-U ! ;
: V@ ( -- n ) TA-V @ ;
: V! ( n -- ) TA-V ! ;
: PS@ ( -- str ) TA-PS @ ;
: PS! ( str -- ) TA-PS ! ;
: S@ ( -- str ) TA-S @ ;
: S! ( str -- ) TA-S ! ;

HB-TARGET-ARM64? [if]
CAST: XT>N ( [ R -- S ] -- n )
variable BUILT-AT                       \ the offset of the address's last `movk`
variable HEAD-AT                        \ the lowest target of a backward branch

\ The code of the word that starts at xt.
: CODE-OF ( n -- str ) {: xt:n :}
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec XREF-RETIRED? 0=  rec XREF-START xt = and  rec XREF-CODE-BYTES 0 > and if
         xt rec XREF-CODE-BYTES CODE-BYTES:AT unloop exit
      then
   loop
   s" " ;

\ The low bits of v, sign-extended.
: SEXT ( n n -- n ) {: v:n bits:n :}
   1 bits 1- lshift {: h:n :}
   v  h 2 * 1- and  dup h and 0<> if h 2 * - then ;

\ The target of the `b` or `b.cond` w at offset o when it branches back, else -1.
: BACK-TARGET ( n n -- n ) {: w:n o:n :}
   w $FC000000 and $14000000 = if w $3FFFFFF and 26 SEXT 4 * else
   w $FF000010 and $54000000 = if w 5 rshift $7FFFF and 19 SEXT 4 * else 0 then then
   {: d:n :}
   d 0< if o d + else -1 then ;

\ Whether the code of xt puts address a's low half by a `movk` only before the
\ target of each backward branch, of which it has one at least.
: BUILT-BEFORE? ( n n -- bool ) {: xt:n a:n :}
   xt CODE-OF {: s:str :}
   $F2800000  a $FFFF and 5 lshift or {: mk:n :}
   -1 BUILT-AT !  s STR:LEN HEAD-AT !
   s STR:LEN 4 / 0 ?do
      s STR:DATA i 4 * + LE:u32@ {: w:n :}
      w $FFFFFFE0 and mk = if i 4 * BUILT-AT ! then
      w i 4 * BACK-TARGET {: t:n :}
      t 0 >=  t HEAD-AT @ < and if t HEAD-AT ! then
   loop
   BUILT-AT @ 0 >=  BUILT-AT @ HEAD-AT @ < and  HEAD-AT @ s STR:LEN < and ;

: LOOPED-SHAPE ( -- ) ['] LOOPED XT>N  TA-B NULL-PTR -  BUILT-BEFORE? TTRUE ;

: CODE-LEN ( n -- n ) CODE-OF STR:LEN ;

: SLOT-SHAPE ( -- )
   ['] U@ XT>N CODE-LEN  ['] V@ XT>N CODE-LEN  <= TTRUE
   ['] U! XT>N CODE-LEN  ['] V! XT>N CODE-LEN  <= TTRUE
   ['] PS@ XT>N CODE-LEN  ['] S@ XT>N CODE-LEN  <= TTRUE
   ['] PS! XT>N CODE-LEN  ['] S! XT>N CODE-LEN  <= TTRUE ;
[then]
HB-TARGET-ARM64? 0= [if]
: LOOPED-SHAPE ( -- ) ;
: SLOT-SHAPE ( -- ) ;
[then]

public

: ADDRS ( -- )
   TA-Y NULL-PTR - TA-X !  77 TA-Y !  55 TA-Z !
   s" tier 0 builds again an address whose vreg a fetch wrote over" T-LABEL
   1 2 3 4 5 6 7 8 9 10 11 12 13 ['] WRITTEN execute 91 T=
   s" tier 0's join keeps no address an arm reaches it without" T-LABEL
   false JOINED  TA-X @ T=
   true JOINED  TA-X @ T=
   1111 TA-P !
   s" tier 0's `case` join keeps no address an arm's end writes over" T-LABEL
   1 2 3 4 5 6 7 8 9 10 11 12 13 1 ['] CASED execute 1111 T=
   1 2 3 4 5 6 7 8 9 10 11 12 13 2 ['] CASED execute 1111 T=
   1000 TA-Q !
   s" tier 0's loop head keeps no address an arm wrote over" T-LABEL
   3 ['] OVERRUN execute
   522956312 4 *  4000 +  TA-R NULL-PTR - 2 * +  T=
   10 TA-D !
   s" tier 0 keeps an address a replay builds twice" T-LABEL
   DOWNED 8 T=
   7 TA-B !
   s" tier 0 builds a leaf loop's address at its entry" T-LABEL
   5 LOOPED 35 T=
   LOOPED-SHAPE
   s" tier 0 reads and writes a task slot in a variable's words" T-LABEL
   91 U!  U@ 91 T=  -3 U!  U@ -3 T=
   s" slot" PS!  PS@ s" slot" T$=
   SLOT-SHAPE ;

;package
