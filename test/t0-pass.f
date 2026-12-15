\ t0-pass.f - tier 0's calls that pass a word's top cells and its results in
\ registers, x9 to x15 on arm64, package T0-PASS. A word answers the same
\ however it is reached: called, by `execute`, through a deferred word or under
\ `catch`, its cells coming from registers, memory or homes and its results
\ going to any of them.

require src/lib/test/assert.f

package T0-PASS
private

\ A word every mention calls: `do` keeps it from being a copy word.
: SPIN ( n -- n ) 1 0 do loop ;

\ Seven cells in and out, every one in a register.
: SEV ( n n n n n n n -- n n n n n n n ) swap rot 1+ ;

\ Nine in, eight out: the two deepest come and the deepest goes in memory.
: NINE ( n n n n n n n n n -- n n n n n n n n ) + ;

\ The same through locals, a call and the frame.
: NINE-BOUND ( n n n n n n n n n -- n n n n n n n n )
   {: a:n b:n c:n d:n e:n f:n g:n h:n i:n :}
   a SPIN b c d e f g  h i * SPIN ;

\ Eight in, nine out.
: EIGHT ( n n n n n n n n -- n n n n n n n n n ) over ;

\ The cells, deepest first, as one number in base 10.
: D7 ( n n n n n n n -- n )
   {: a:n b:n c:n d:n e:n f:n g:n :}
   a 10 * b + 10 * c + 10 * d + 10 * e + 10 * f + 10 * g + ;

: D8 ( n n n n n n n n -- n ) >r D7 10 * r> + ;

: BY-XT ( n n n n n n n [ n n n n n n n -- n n n n n n n ] -- n n n n n n n ) execute ;
: NINE-BY-XT ( n n n n n n n n n [ n n n n n n n n n -- n n n n n n n n ] -- n n n n n n n n ) execute ;

defer SEV-D ( n n n n n n n -- n n n n n n n )
defer NINE-D ( n n n n n n n n n -- n n n n n n n n )
: BIND-DEFERRED ( -- ) ['] SEV is SEV-D  ['] NINE-BOUND is NINE-D ;

\ The inputs come from the homes, two of them twice, and the last token tail-
\ calls SEV, whose results are the word's own.
: FROM-HOMES ( n n n n -- n n n n n n n ) {: a:n b:n c:n d:n :}
   0 SPIN drop  a b c d a b c SEV ;

\ The results bind into locals the next call keeps in homes.
: INTO-HOMES ( n -- n ) {: x:n :}
   x 1 2 3 4 5 6 SEV {: p:n q:n r:n s:n t:n u:n v:n :}
   0 SPIN drop  p q r s t u v D7 ;

\ Tail calls of a word that gives back as many results, and calls, last, of
\ words that give back fewer or more.
: TAIL-SAME ( n n n n n n n -- n n n n n n n ) 1+ SEV ;
: ONE ( n n -- n ) - ;
: TWO ( n -- n n ) dup 1+ ;
: TAIL-FEWER ( n n n -- n n ) ONE ;
: TAIL-MORE ( n n -- n n n ) TWO ;
variable SUNK
: SINK ( n n -- ) - SUNK ! ;
: TAIL-NONE ( n n n -- n ) SINK ;
: TAIL-ZERO ( n n -- ) SINK ;

\ Recursion by `recurse`, which leaves early by `exit`, and from a quotation.
: TRI ( n n -- n n ) dup 0= if exit then dup 1- -rot + swap recurse ;
: COUNT-DOWN ( n -- n ) dup 0= if exit then [: 1- recurse ;] execute 1+ ;

\ A throw from a word that took its cells in registers, caught by a word that
\ runs it through memory.
: THROW7 ( n n n n n n n -- n n n n n n n ) dup 0= if 5 throw then SEV ;
variable Z
variable OUT
: RUN7 ( -- ) 1 2 3 4 5 6 Z @ THROW7 D7 OUT ! ;
: CATCH7 ( n -- n n ) Z !  0 OUT !  ['] RUN7 catch  OUT @ ;

public

: PASSED ( -- )
   BIND-DEFERRED
   s" tier 0 passes seven cells and results in registers" T-LABEL
   1 2 3 4 5 6 7 SEV D7 1234766 T=
   1 2 3 4 5 6 7 ['] SEV BY-XT D7 1234766 T=
   1 2 3 4 5 6 7 SEV-D D7 1234766 T=
   s" tier 0 passes nine cells and eight results, the deepest in memory" T-LABEL
   1 2 3 4 5 6 7 8 9 NINE D8 12345687 T=
   1 2 3 4 5 6 7 8 9 ['] NINE NINE-BY-XT D8 12345687 T=
   1 2 3 4 5 6 7 8 9 NINE-BOUND D8 12345742 T=
   1 2 3 4 5 6 7 8 9 ['] NINE-BOUND NINE-BY-XT D8 12345742 T=
   1 2 3 4 5 6 7 8 9 NINE-D D8 12345742 T=
   s" tier 0 passes eight cells and nine results" T-LABEL
   1 2 3 4 5 6 7 8 EIGHT 7 T= D8 12345678 T=
   s" tier 0 passes cells from homes and binds results into them" T-LABEL
   1 2 3 4 FROM-HOMES D7 1234322 T=
   9 INTO-HOMES 9123655 T=
   s" tier 0 tail-calls a word that gives back as many results" T-LABEL
   1 2 3 4 5 6 7 TAIL-SAME D7 1234866 T=
   s" tier 0 calls a word that gives back fewer results last" T-LABEL
   9 5 2 TAIL-FEWER 3 T= 9 T=
   9 5 TAIL-MORE 6 T= 5 T= 9 T=
   7 9 5 TAIL-NONE 7 T= SUNK @ 4 T=
   9 2 TAIL-ZERO SUNK @ 7 T=
   s" tier 0 recursion passes its cells" T-LABEL
   0 10 TRI 0 T= 55 T=
   6 COUNT-DOWN 6 T=
   s" tier 0 throws and catches through a word that passes cells" T-LABEL
   7 CATCH7 1234766 T= 0 T=
   0 CATCH7 0 T= 5 T= ;

;package
