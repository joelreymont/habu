\ t0-addr.f - tier 0's data addresses kept in vregs within a word, package
\ T0-ADDR. Each case gives a wrong value on arm64 when a mention takes a vreg
\ that no longer holds its address.

require src/lib/test/assert.f

package T0-ADDR
private

variable TA-X                           \ TA-Y's address, as a number
variable TA-Y
variable TA-Z
variable TA-P
variable TA-D
variable TA-Q
variable TA-R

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
   DOWNED 8 T= ;

;package
