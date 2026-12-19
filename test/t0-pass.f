\ t0-pass.f - tier 0's calls that pass a word's top cells and its results in
\ registers, x9 to x15 on arm64 and d16 to d22 for a float, package T0-PASS. A
\ word answers the same however it is reached: called, by `execute`, through a
\ deferred word or under `catch`, its cells coming from registers, memory or
\ homes and its results going to any of them.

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

\ Float cells pass beside integer ones, each in its own register file.
: FSEV ( r n r n r n r -- r n r n r n r )
   {: a:r b:n c:r d:n e:r f:n g:r :}
   g f e d c b a 1.0 f+ ;

\ The cells, deepest first, as one number in base 10.
: FD7 ( r n r n r n r -- r )
   {: a:r b:n c:r d:n e:r f:n g:r :}
   a 10.0 f* b s>f f+ 10.0 f* c f+ 10.0 f* d s>f f+ 10.0 f*
   e f+ 10.0 f* f s>f f+ 10.0 f* g f+ ;

: FD8 ( r r r r r r r r -- r )
   {: a:r b:r c:r d:r e:r f:r g:r h:r :}
   a 10.0 f* b f+ 10.0 f* c f+ 10.0 f* d f+ 10.0 f* e f+ 10.0 f*
   f f+ 10.0 f* g f+ 10.0 f* h f+ ;

\ Nine floats in, eight out: the two deepest come and the deepest goes in memory.
: FNINE ( r r r r r r r r r -- r r r r r r r r ) f+ ;

: FBY-XT ( r n r n r n r [ r n r n r n r -- r n r n r n r ] -- r n r n r n r ) execute ;
defer FSEV-D ( r n r n r n r -- r n r n r n r )

\ A tail call of a word that gives back the same cells in the same registers.
: FTAIL-SAME ( r n r n r n r -- r n r n r n r ) 1.0 f+ FSEV ;

\ A generic word passes and gives back its cells in x registers, so a float
\ word calls it, last too, and floats meet it there: the callee's record says
\ where each cell is, for every caller.
: KEEP-T ( t -- t ) ; keep-call
: SWAP-T ( t u -- u t ) swap ; keep-call
: FSUB ( r r -- r ) f- ; keep-call
: TAIL-T ( r -- r ) 1.0 f+ KEEP-T ;
: FROM-T ( r r -- r ) SWAP-T FSUB ;
\ A copy word's call step carries its callee's record of the cells.
: FSUB-COPY ( r r -- r ) FSUB ;
: VIA-COPY ( r r -- r ) 2.0 f+ FSUB-COPY ;

\ Float locals a call crosses, then passed on.
: FCROSS ( r r -- r ) {: a:r b:r :}  0 SPIN drop  a b FSUB ;

\ Recursion that passes a float and an integer.
: FTRI ( r n -- r n ) dup 0= if exit then  dup s>f rot f+ swap 1- recurse ;

\ A throw from a word that took float cells in registers.
: FTHROW7 ( r n r n r n r -- r n r n r n r ) Z @ 0= if 5 throw then FSEV ;
: FRUN7 ( -- ) 1.0 2 3.0 4 5.0 6 7.0 FTHROW7 FD7 f>s OUT ! ;
: FCATCH7 ( n -- n n ) Z !  0 OUT !  ['] FRUN7 catch  OUT @ ;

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
   0 CATCH7 0 T= 5 T=
   ['] FSEV is FSEV-D
   s" tier 0 passes float cells and results in registers" T-LABEL
   1.0 2 3.0 4 5.0 6 7.0 FSEV FD7 f>s 7654322 T=
   1.0 2 3.0 4 5.0 6 7.0 ['] FSEV FBY-XT FD7 f>s 7654322 T=
   1.0 2 3.0 4 5.0 6 7.0 FSEV-D FD7 f>s 7654322 T=
   1.0 2 3.0 4 5.0 6 7.0 FTAIL-SAME FD7 f>s 8654322 T=
   s" tier 0 passes nine floats and eight results, the deepest in memory" T-LABEL
   1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0 FNINE FD8 f>s 12345687 T=
   s" tier 0 passes floats to and from a generic word" T-LABEL
   1.5 TAIL-T 2.5 f= TTRUE
   1.5 4.0 FROM-T 2.5 f= TTRUE
   4.0 1.5 VIA-COPY 0.5 f= TTRUE
   4.0 1.5 ['] VIA-COPY execute 0.5 f= TTRUE
   4.0 1.5 FCROSS 2.5 f= TTRUE
   s" tier 0 recursion passes float cells" T-LABEL
   0.0 10 FTRI 0 T= f>s 55 T=
   s" tier 0 throws and catches through a word that passes float cells" T-LABEL
   7 FCATCH7 7654322 T= 0 T=
   0 FCATCH7 0 T= 5 T= ;

;package
