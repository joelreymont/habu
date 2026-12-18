\ t0-homes.f - tier 0's homes, x21 to x24 on arm64, which keep a local's cell
\ across a call (THE HOMES in src/habu/t0.f), package T0-HOMES. Each case reads
\ homed locals after something that writes the homes or could take one: a
\ callee's binds, a throw, `execute`, a frame past an `stp`'s reach, a bind
\ while a home's value waits on the stack and a join that ends the frame,
\ restoring the homes, while one's value waits on the stack. A copy word's
\ locals that its replay reads after its call take the homes its caller leaves.
\ A float local bound where the path has no frame stays in its vreg past an
\ exit guard (the cells vregs hold, in src/habu/t0-emit.f) until a call or a
\ write of that vreg makes the frame, and is read after the call, or after a
\ replayed `if` one arm of which calls. An exit guard whose test finds every
\ integer vreg holding a cell spills the value under it. Slot, home and float
\ locals held past an `if` come back after an arm's call, from either arm, a
\ replayed `if`, a throw and an `else` arm past a dead first arm. A homed
\ local bound where the path has no frame stays in its vreg past an exit guard
\ and a read, until a call moves it into its home, saved first, which a throw
\ past it leaves for the catch; two homed locals bound from one vreg with no
\ frame keep both cells. A local bound into a home after the frame is made
\ leaves no copy that a later local in that home reads. A replay's local
\ borrows only the slot or home of a caller's local, never one the replay's
\ own binds take. A local whose scope ended on a path that made the frame
\ leaves no cell for a `then` to put back.

require src/lib/test/assert.f
require src/lib/adt/nullable.f

package T0-HOMES
private

\ A word every mention calls: `do` keeps it from being a copy word.
: SPIN ( n -- n ) 1 0 do loop ;

\ Binds a, a+1, a+2 and a+3 into the four homes, each read after a call: a
\ group binds no home a local in scope holds.
: CLOBBER ( n -- n )
   {: a:n :}  a 1+ {: b:n :}  a 2 + {: c:n :}  a 3 + {: d:n :}
   a SPIN drop  a b + c + d + ;

: AFTER-CALLEE ( n n n n -- n ) {: a:n b:n c:n d:n :}
   100 CLOBBER  a b + c + d + + ;

\ Throws from under its own homes, past every epilogue.
: THROWER ( n -- )
   {: a:n :}  a 1+ {: b:n :}  a 2 + {: c:n :}  a 3 + {: d:n :}
   a SPIN drop  a b + c + d + throw ;

: AFTER-THROW ( n n n n -- n ) {: a:n b:n c:n d:n :}
   [: 100 THROWER ;] catch drop  a b + c + d + ;

\ Each xt is a reading quotation's, whose `execute` loads its code over the
\ register it is in: a homed xt is copied first.
: EXEC-HOMED ( n n -- n ) {: a:n b:n :}
   [: a ;] {: p :}  [: b ;] {: q :}
   p execute  q execute +  p execute +  q execute + ;

\ 64 cells, four of them homed: the second home pair lies past an `stp`'s reach.
: WIDE-HOMED ( n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n -- n )
   {: a0:n a1:n a2:n a3:n a4:n a5:n a6:n a7:n a8:n a9:n a10:n a11:n a12:n a13:n a14:n a15:n a16:n a17:n a18:n a19:n a20:n a21:n a22:n a23:n a24:n a25:n a26:n a27:n a28:n a29:n a30:n a31:n a32:n a33:n a34:n a35:n a36:n a37:n a38:n a39:n a40:n a41:n a42:n a43:n a44:n a45:n a46:n a47:n a48:n a49:n a50:n a51:n a52:n a53:n a54:n a55:n a56:n a57:n a58:n a59:n a60:n a61:n a62:n a63:n :}
   100 CLOBBER drop
   a0 a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 +
   a10 + a11 + a12 + a13 + a14 + a15 + a16 + a17 + a18 + a19 +
   a20 + a21 + a22 + a23 + a24 + a25 + a26 + a27 + a28 + a29 +
   a30 + a31 + a32 + a33 + a34 + a35 + a36 + a37 + a38 + a39 +
   a40 + a41 + a42 + a43 + a44 + a45 + a46 + a47 + a48 + a49 +
   a50 + a51 + a52 + a53 + a54 + a55 + a56 + a57 + a58 + a59 +
   a60 + a61 + a62 + a63 + ;

\ After `then` a's value waits in its home on the stack while b binds: b takes
\ another home. P1, DEAD-FIRST and DEAD-FIRST-LAST are marked `keep-call`, so
\ each is called and runs its own join, never copied into its caller.
: P1 ( n n -- n )
   0= if drop 1000 exit else {: a:n :} a SPIN drop a 5 then
   {: b:n :} b SPIN drop b + ; keep-call

\ The first arm leaves by `exit`, so `then` keeps the second's stack, where x's
\ value waits in its home; no use follows, so the join ends the frame the
\ second arm made and restores the caller's home.
: DEAD-FIRST ( n -- n )
   dup 0= if drop 0 exit else {: x:n :} x SPIN drop x then 1+ ; keep-call

: DEAD-FIRST-LAST ( n -- n )
   dup 0= if drop 0 exit else {: x:n :} x SPIN drop x then ; keep-call

\ A niche MATCH is an `if` on its cell: the same join at `;MATCH`.
: NICHE-DEAD-FIRST ( nullable<n> -- n )
   MATCH nullable
      none OF 0 exit ENDOF
      some OF @ {: x:n :} x SPIN drop x ENDOF
   ;MATCH 1+ ;

variable FIVE  5 FIVE !

\ Each holds 777 in its own first home across the call; `keep-call` keeps each
\ called, never replayed into HOMED.
: AROUND-DEAD ( n -- n n ) 777 {: y:n :} DEAD-FIRST y ; keep-call
: AROUND-LAST ( n -- n n ) 777 {: y:n :} DEAD-FIRST-LAST y ; keep-call
: AROUND-NICHE ( -- n n ) 777 {: y:n :} FIVE NULLABLE:SOME NICHE-DEAD-FIRST y ; keep-call

\ A copy word whose call, CLOBBER's, binds every home: a and b, read after it,
\ take the homes the replaying caller leaves, else slots.
: RA ( n n -- n ) {: a:n b:n :} a CLOBBER drop  a b - ;

\ `do` keeps each replaying caller a call.
: RA-HOMED ( n n -- n ) RA  1 0 do loop ;

\ p, q and r hold three homes: RA's a takes the fourth and b a slot.
: RA-ONE-HOME ( n n n n n -- n ) {: p:n q:n r:n :} RA  p + q + r +  1 0 do loop ;

\ RB's b, bound after its first call, takes no home a holds.
: RB ( n -- n ) {: a:n :} a CLOBBER {: b:n :} b CLOBBER drop  a b - ;
: RB-HOMED ( n -- n ) RB  1 0 do loop ;

\ RA's a is a constant, which its read after the call rebuilds.
: RA-CONST ( n -- n ) 100 swap RA  1 0 do loop ;

\ Nine cells, seven passed in registers, so a and b bind from memory: a local
\ no step reads binds nowhere, U9's a as the last cell popped, V9's b before.
: RU9 ( n n n n n n n n n -- n ) {: a:n b:n c:n d:n e:n f:n g:n h:n k:n :} b 10 * h + ;
: RV9 ( n n n n n n n n n -- n ) {: a:n b:n c:n d:n e:n f:n g:n h:n k:n :} a 10 * h + ;
: U9 ( n n n n n n n n n -- n ) RU9  1 0 do loop ;
: V9 ( n n n n n n n n n -- n ) RV9  1 0 do loop ;

\ b and a bind the one vreg `dup` leaves: a's bind makes the frame and stores b.
: DUP-HELD ( r n -- r ) {: k:n :} dup {: a:r b:r :} k 0< if a exit then  0 SPIN drop  a b f+ ;

\ Reading x as an integer moves its cell to an integer vreg, which the call's
\ argument then writes: the write makes the frame and stores x first.
CAST: R>BITS ( r -- n )
CAST: N>R ( n -- r )
: CROSS-HELD ( n n -- n n ) {: k:n :} s>f {: x:r :} k 0< if 0 0 exit then  x R>BITS 1+  0 SPIN drop  x f>s ;

\ IF-HELD's x, held at the replayed `if`, is put back by the join ending the first arm's
\ frame; `keep-call` keeps IF-HELD from being copied with x a constant.
: SPIN-IF ( n -- n ) dup 0< if SPIN else 1+ then ;
: IF-HELD ( n r -- n r ) {: x:r :} SPIN-IF x ; keep-call

\ Fourteen locals, held with no frame, fill every free integer vreg, so the
\ guard's SNAPSHOT, which leaves no value in a holder (SETTLE), spills the 5
\ under its test.
: GUARD-FULL ( n n n n n n n n n n n n n n -- n ) {: x1:n x2:n x3:n x4:n x5:n x6:n x7:n x8:n x9:n x10:n x11:n x12:n x13:n x14:n :} 5 x1 0< if drop 0 exit then x1 x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11 + x12 + x13 + x14 + + ;

\ k and x take the first two homes and stay HELD past the guard and x's read
\ until SPIN's call places them; k 0= throws from under them.
\ x's home cell, HELD, crosses to a float vreg and back before SPIN's call places it.
: CROSS-HOME ( n n -- n n ) {: k:n x:n :} k 0< if 0 0 exit then  x N>R 1.0 f+ R>BITS  x 1+ SPIN drop  x ; keep-call
: HELD-HOMES ( n n -- n ) {: k:n x:n :} k 0< if x exit then  x 1+ SPIN  x +  k 0= if throw then ; keep-call

\ a to d take the four homes, e a slot, x a float one; held past the `if`, each is put
\ back when its join ends an arm's frame, IF-TWO-ARMS' a in a vreg its `then` avoids.
: IF-ONE-ARM ( n n n n n r n -- n r ) {: a:n b:n c:n d:n e:n x:r k:n :}
   k 0< if k SPIN drop then  a b + c + d + e +  x ; keep-call
: IF-TWO-ARMS ( n n n n n r n -- n r ) {: a:n b:n c:n d:n e:n x:r k:n :}
   k 0< if k SPIN drop a else k 1+ SPIN drop b then  a + b + c + d + e +  x ; keep-call
: IF-REPLAYED ( n n n n n r n -- n r ) {: a:n b:n c:n d:n e:n x:r k:n :}
   k SPIN-IF drop  a b + c + d + e +  x ; keep-call

\ The arm's call throws past the frame it makes, from under IF-THROWS' homes.
: THROW-IF ( n -- ) SPIN throw ;
: IF-THROWS ( n n n n n -- n ) {: a:n b:n c:n d:n k:n :}
   k 0< if k THROW-IF then  a b + c + d + ; keep-call

\ y holds 777 in the first home, which IF-THROWS' a takes, across its throw.
: AROUND-IF-THROW ( n -- n n ) {: k:n :} 777 {: y:n :} [: 1 2 3 4 k IF-THROWS drop ;] catch y ; keep-call

\ Past a dead first arm, an `exit`'s or a tail call's, the `then` ending the `else` arm's
\ frame puts back x and, in the -SLOT and -FLOAT words, a to d in the four homes.
: DEAD-ARM ( n n -- n ) {: x:n k:n :} k 0< if 0 exit else k SPIN drop then x 1+ ; keep-call
: DEAD-INNER ( n n -- n ) {: x:n k:n :} k 0< if k -5 < if 0 exit else k SPIN drop then then x 1+ ; keep-call
: DEAD-TAIL ( n n -- n ) {: x:n k:n :} k -100 = if k SPIN exit else k SPIN drop then x 1+ ; keep-call
: DEAD-ARM-SLOT ( n n n n n n -- n ) {: a:n b:n c:n d:n x:n k:n :}
   k 0< if 0 exit else k SPIN drop then  x 1+ a + b + c + d + ; keep-call
: DEAD-INNER-SLOT ( n n n n n n -- n ) {: a:n b:n c:n d:n x:n k:n :}
   k 0< if k -5 < if 0 exit else k SPIN drop then then  x 1+ a + b + c + d + ; keep-call
: DEAD-TAIL-SLOT ( n n n n n n -- n ) {: a:n b:n c:n d:n x:n k:n :}
   k -100 = if k SPIN exit else k SPIN drop then  x 1+ a + b + c + d + ; keep-call
: DEAD-ARM-FLOAT ( n n n n r n -- r n ) {: a:n b:n c:n d:n x:r k:n :}
   k 0< if 0.0 0 exit else k SPIN drop then  x 1.0 f+  a b + c + d + ; keep-call
: DEAD-INNER-FLOAT ( n n n n r n -- r n ) {: a:n b:n c:n d:n x:r k:n :}
   k 0< if k -5 < if 0.0 0 exit else k SPIN drop then then  x 1.0 f+  a b + c + d + ; keep-call
: DEAD-TAIL-FLOAT ( n n n n r n -- r n ) {: a:n b:n c:n d:n x:r k:n :}
   k -100 = if 0.0 k SPIN exit else k SPIN drop then  x 1.0 f+  a b + c + d + ; keep-call

\ R's and P's c, bound in the first arm with the frame made, is out of scope at the
\ `else` that ends that frame, so the `then` puts back no cell of it.
: R ( n n -- n ) 0< if SPIN {: c:n :} c c 0< if drop c exit else then else SPIN then 1+ ; keep-call
: P ( n n -- n ) 0< if SPIN dup {: c:n :} else SPIN then 1+ ; keep-call

\ y holds 777 in the first home, which HELD-HOMES' k takes, across its throw.
: AROUND-HELD ( -- n n ) 777 {: y:n :} [: 0 5 HELD-HOMES drop ;] catch y ; keep-call

\ b and a, read after SPIN's call, take homes and bind the one vreg `dup`
\ leaves: a's bind makes the frame and moves b into its home.
: DUP-HOMES ( n n -- n ) {: k:n :} dup {: a:n b:n :} k 0< if a exit then  0 SPIN drop  a b + ; keep-call

\ y and z hold 777 and 888 in the first two homes, DUP-HOMES' a and b's, across its call.
: AROUND-DUP ( -- n n n ) 777 {: y:n :} 888 {: z:n :} 21 1 DUP-HOMES y z ; keep-call

\ x, bound with the frame made, leaves its vreg holding a copy on the `while`
\ exit; y, bound from a constant into x's home, reads 7, not that copy.
: WHILE-HOME ( n -- n ) {: c:n :}
   c SPIN drop
   c begin  dup 100 xor {: x:n :}  dup 0 >  while  1- x SPIN drop x drop  repeat drop
   7 {: y:n :}  y 1+ SPIN y + ; keep-call

\ V's replay binds b from a's read, a cell of the replay's own earlier group
\ HELD with no frame: b borrows no key but the caller's, so a's last read
\ there, which drops the fact, leaves b its own cell.
: V ( n -- n ) {: a:n :} a {: b:n :} a b + ;
: TV ( n -- n ) 1+ V ; keep-call
: VF ( r -- r ) {: a:r :} a {: b:r :} a b f+ ;
: TVF ( r -- r ) 1.0 f+ VF ; keep-call

\ W's replay gives p a home, then judges q, whose vreg holds a stale copy of
\ x's home: q borrows only a home the caller's locals held when the replay
\ began, never the one p takes.
: CALLY ( n -- n ) 1+ ; keep-call
: CALLX ( n -- n ) 2 + ; keep-call
: W ( n n -- n ) {: p:n q:n :} q CALLY p + ;
: T ( n -- n )
   begin dup {: x:n :} dup 5 < while 0 CALLX drop x drop 1+ repeat
   dup 1+ swap W ; keep-call

public

: HOMED ( -- )
   s" tier 0's homed locals survive a callee that binds homes" T-LABEL
   1 2 3 4 AFTER-CALLEE 416 T=
   s" tier 0's homed locals come back from a caught throw" T-LABEL
   1 2 3 4 AFTER-THROW 10 T=
   s" tier 0's `execute` of a homed xt keeps the xt" T-LABEL
   3 4 EXEC-HOMED 14 T=
   s" tier 0's homes are saved past 504 bytes of frame" T-LABEL
   0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29
   30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 WIDE-HOMED 2016 T=
   s" tier 0's bind takes no home a value on the stack holds" T-LABEL
   7 1 P1 12 T=
   s" tier 0's join that ends the frame keeps a home's value on the stack" T-LABEL
   5 AROUND-DEAD 777 T= 6 T=
   s" tier 0's join just before the return keeps a home's value on the stack" T-LABEL
   5 AROUND-LAST 777 T= 5 T=
   s" tier 0's niche MATCH join keeps a home's value on the stack" T-LABEL
   AROUND-NICHE 777 T= 6 T=
   s" tier 0's replayed locals read after the replay's call keep their homes" T-LABEL
   50 8 RA-HOMED 42 T=
   s" tier 0's replayed local takes the home its caller's locals leave" T-LABEL
   50 8 1 2 3 RA-ONE-HOME 48 T=
   s" tier 0's replay's later bind takes no home its earlier locals hold" T-LABEL
   5 RB-HOMED -21 T=
   s" tier 0's replayed constant local is rebuilt after the call" T-LABEL
   8 RA-CONST 92 T=
   s" tier 0's replay binds a local no step reads nowhere, from memory too" T-LABEL
   1 2 3 4 5 6 7 8 9 U9 28 T=
   1 2 3 4 5 6 7 8 9 V9 18 T=
   s" tier 0's two locals bound from one vreg with no frame keep both cells" T-LABEL
   21.0 1 DUP-HELD f>s 42 T=
   21.0 -1 DUP-HELD f>s 21 T=
   s" tier 0's held float local read as an integer survives a write of its vreg" T-LABEL
   7 1 CROSS-HELD 7 T=  7.0 R>BITS 1+ T=
   7 -1 CROSS-HELD 0 T= 0 T=
   s" tier 0's held float local survives a replayed `if` whose arm calls" T-LABEL
   -1 5.0 IF-HELD  1 9.0 IF-HELD  f>s 9 T= 2 T=  f>s 5 T= -1 T=
   s" tier 0's exit guard with every integer vreg held spills the value under its test" T-LABEL
   1 2 3 4 5 6 7 8 9 10 11 12 13 14 GUARD-FULL 110 T=
   -1 2 3 4 5 6 7 8 9 10 11 12 13 14 GUARD-FULL 0 T=
   s" tier 0's homed locals bound with no frame keep their cells past a guard, a call and a throw" T-LABEL
   -1 5 HELD-HOMES 5 T=
   1 2.0 R>BITS CROSS-HOME 2.0 R>BITS T= 3.0 R>BITS T=
   1 5 HELD-HOMES 11 T=
   AROUND-HELD 777 T= 11 T=
   s" tier 0's held locals survive an `if` whose arm calls, read after `then`" T-LABEL
   1 2 3 4 5 6.0 -1 IF-ONE-ARM f>s 6 T= 15 T=
   1 2 3 4 5 6.0 1 IF-ONE-ARM f>s 6 T= 15 T=
   s" tier 0's held locals survive an `if` both of whose arms call" T-LABEL
   1 2 3 4 5 6.0 -1 IF-TWO-ARMS f>s 6 T= 16 T=
   1 2 3 4 5 6.0 1 IF-TWO-ARMS f>s 6 T= 17 T=
   s" tier 0's held locals survive a replayed `if` whose arm calls" T-LABEL
   1 2 3 4 5 6.0 -1 IF-REPLAYED f>s 6 T= 15 T=
   1 2 3 4 5 6.0 1 IF-REPLAYED f>s 6 T= 15 T=
   s" tier 0's held homes come back from a throw past an `if` arm's call" T-LABEL
   1 2 3 4 5 IF-THROWS 10 T=
   -5 AROUND-IF-THROW 777 T= -5 T=
   5 AROUND-IF-THROW 777 T= 0 T=
   s" tier 0's held locals survive a `then` past a dead first arm and the `else` arm's call" T-LABEL
   5 1 DEAD-ARM 6 T=  5 -1 DEAD-ARM 0 T=
   5 -1 DEAD-INNER 6 T=  5 1 DEAD-INNER 6 T=  5 -9 DEAD-INNER 0 T=
   5 1 DEAD-TAIL 6 T=  5 -100 DEAD-TAIL -100 T=
   1 2 3 4 5 1 DEAD-ARM-SLOT 16 T=  1 2 3 4 5 -1 DEAD-ARM-SLOT 0 T=
   1 2 3 4 5 -1 DEAD-INNER-SLOT 16 T=  1 2 3 4 5 -9 DEAD-INNER-SLOT 0 T=
   1 2 3 4 5 1 DEAD-TAIL-SLOT 16 T=  1 2 3 4 5 -100 DEAD-TAIL-SLOT -100 T=
   1 2 3 4 5.0 1 DEAD-ARM-FLOAT 10 T= f>s 6 T=
   1 2 3 4 5.0 -1 DEAD-INNER-FLOAT 10 T= f>s 6 T=
   1 2 3 4 5.0 1 DEAD-TAIL-FLOAT 10 T= f>s 6 T=
   1 2 3 4 5.0 -100 DEAD-TAIL-FLOAT -100 T= f>s 0 T=
   s" tier 0's `then` puts back no cell of a local out of scope where the frame ends" T-LABEL
   5 -1 R 6 T=  5 1 R 6 T=  -7 -1 R -7 T=
   5 -1 P 6 T=
   s" tier 0's two homed locals bound from one vreg with no frame keep both cells" T-LABEL
   AROUND-DUP 888 T= 777 T= 42 T=
   21 -1 DUP-HOMES 21 T=
   s" tier 0's bind into a home drops the copy an earlier local there left" T-LABEL
   3 WHILE-HOME 15 T=
   s" tier 0's replay borrows no slot its own earlier group took" T-LABEL
   7 TV 16 T=
   7.0 TVF f>s 16 T=
   s" tier 0's replay borrows no home its group's earlier cell takes" T-LABEL
   7 T 16 T= ;

;package
