\ t0-homes.f - tier 0's homes, x21 to x24 on arm64, which keep a local's cell
\ across a call (THE HOMES in src/habu/t0.f), package T0-HOMES. Each case reads
\ homed locals after something that writes the homes or could take one: a
\ callee's binds, a throw, `execute`, a frame past an `stp`'s reach and a bind
\ while a home's value waits on the stack.

require src/lib/test/assert.f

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
\ another home.
: P1 ( n n -- n )
   0= if drop 1000 exit else {: a:n :} a SPIN drop a 5 then
   {: b:n :} b SPIN drop b + ;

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
   7 1 P1 12 T= ;

;package
