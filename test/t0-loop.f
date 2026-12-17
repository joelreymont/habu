\ t0-loop.f - tier 0's locals and counted limits kept in vregs across the head
\ of a loop that calls nothing and across a join, package T0-LOOP. Each case
\ gives a wrong sum on arm64 when the head trusts a vreg its back edge does not
\ make hold again, or the join one an arm writes before it leaves.

require src/lib/test/assert.f

package T0-LOOP
private

\ `while`'s head moves up a slot with the facts it keeps: each kept vreg a
\ `-` writes in place after its local's last read holds it again at the
\ `repeat`.
: WHILE-KEPT ( n n n n n n n n n n n n -- n )
   {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n :}
   0 3 begin dup 0 > while
      1- swap
      a0 a1 - +  a2 a3 - +  a4 a5 - +  a6 a7 - +  a8 a9 - +  a10 a11 - +
      swap
   repeat drop  a0 + ;

\ The pending compare's codes survive the back edge's loads.
: UNTIL-KEPT ( n n n n n n n n n n n n -- n )
   {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n :}
   0 3 begin
      1- swap
      a0 a1 - +  a2 a3 - +  a4 a5 - +  a6 a7 - +  a8 a9 - +  a10 a11 - +
      swap
   dup 0= until drop ;

\ The head keeps only the facts its back edge restores: x's vreg, which holds
\ the sum by the back edge, is no fact there.
: CUT-UNTIL ( n -- n ) {: x:n :} x begin x + dup 100 > until ;

: CUT-WHILE ( n -- n ) {: x:n :} x begin dup 100 < while x + repeat ;

\ A call, which `do` makes a word, writes every vreg.
: SPIN ( n -- n ) 1 0 do loop ;

\ A loop that calls keeps no facts at its head.
: CALL-LOOP ( n -- n ) {: x:n :} x begin x + SPIN dup 100 > until ;

\ The `?do` head keeps two vregs outside its facts for the `+loop` step and
\ scratch, and the step goes to neither of them.
: STEP-KEPT ( n n n n n n n n n n n n n n -- n )
   {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n a12:n a13:n :}
   0  a1 a0 ?do
      a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11 + a12 + a13 +
   a2 +loop ;

: LOOP-KEPT ( n n n n n n n n n n n n n n -- n )
   {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n a12:n a13:n :}
   0  a1 a0 ?do
      a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11 + a12 + a13 +
   loop ;

\ A reading quotation's loop keeps its record's cells and loads them back.
: QUOT-KEPT ( n n n n n n n n n n n n -- n )
   {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n :}
   [: a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 + + + + + + + + + + + drop
      0 3 begin
         1- swap
         a0 a1 - +  a2 a3 - +  a4 a5 - +  a6 a7 - +  a8 a9 - +  a10 a11 - +
         swap
      dup 0= until drop ;] execute ;

\ The first arm's end spills its 14 cells with no integer vreg spare, writing
\ x's in place, and the join takes x from memory.
: ARM-KEPT ( n n n n n n n n n n n n n n n -- n n n n n n n n n n n n n n n )
   {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n a12:n s:n x:n :}
   s case
      1 of a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 x 8 + endof
      >r a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 x r>
   endcase x ;

\ Thirteen indexes and the sum fill every integer vreg, the kept limit's too,
\ which the back edge loads again.
: LIMIT-PRESSED ( n -- n )
   0 swap 0 ?do
      i i i i i i i i i i i i i  + + + + + + + + + + + + +
   loop ;

\ The inner level's push drops the outer limit's fact; the outer back edge
\ loads it again.
: LIMIT-NESTED ( n n -- n ) {: a:n b:n :}
   0  a 0 ?do  b 0 ?do 1+ loop  loop ;

: LIMIT-DOWN ( n -- n ) 0 0 rot ?do i + -1 +loop ;

\ The limit's vreg is the layout's, which the body writes: the head keeps a
\ copy.
: LIMIT-SHARED ( n -- n ) dup 0 ?do 1+ loop ;

public

: LOOPS ( -- )
   s" tier 0's `while` loop keeps a local it writes over" T-LABEL
   1 2 3 4 5 6 7 8 9 10 11 12 WHILE-KEPT -17 T=
   s" tier 0's `until` loop keeps a compare across its back edge" T-LABEL
   1 2 3 4 5 6 7 8 9 10 11 12 UNTIL-KEPT -18 T=
   s" tier 0's `until` loop's head trusts no vreg its back edge writes" T-LABEL
   1 CUT-UNTIL 101 T=
   s" tier 0's `while` loop's head trusts no vreg its back edge writes" T-LABEL
   1 CUT-WHILE 100 T=
   s" tier 0's loop that calls keeps no facts at its head" T-LABEL
   1 CALL-LOOP 101 T=
   s" tier 0's `+loop` keeps its step and scratch apart from its kept locals" T-LABEL
   0 3 2 3 4 5 6 7 8 9 10 11 12 13 STEP-KEPT 186 T=
   s" tier 0's `loop` keeps its scratch apart from its kept locals" T-LABEL
   0 3 2 3 4 5 6 7 8 9 10 11 12 13 LOOP-KEPT 279 T=
   s" tier 0's loop in a reading quotation keeps its record's cells" T-LABEL
   1 2 3 4 5 6 7 8 9 10 11 12 QUOT-KEPT -18 T=
   s" tier 0's `?do` loads its limit again where its body writes the vreg" T-LABEL
   10 LIMIT-PRESSED 585 T=
   s" tier 0's outer counted loop runs its turns around an inner one" T-LABEL
   3 4 LIMIT-NESTED 12 T=
   s" tier 0's `+loop` counts down to its limit" T-LABEL
   10 LIMIT-DOWN 55 T=
   s" tier 0's `dup 0 ?do` keeps its limit apart from the value it counts" T-LABEL
   5 LIMIT-SHARED 10 T=
   s" tier 0's `case` join trusts no vreg an arm's end writes" T-LABEL
   0 1 2 3 4 5 6 7 8 9 10 11 12 1 1111 ARM-KEPT 1111 T= 1119 T=
   + + + + + + + + + + + + 78 T= ;

;package
