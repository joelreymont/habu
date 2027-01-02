\ checker-prop-gen.f - generators of checker programs, package
\ CHECKER-PROP-GEN. PROP draws a case; EMIT writes it. Rank 0 of
\ every draw is the simplest form, so reduction shortens a case
\ toward one word of one family. Later workstreams re-emit a
\ drawn case, rename its type and row variables, and read TEXT$.
\
\ Families: concrete identities, swaps, integer widening, roles,
\ pointers, parametric variables, rows, NEWTYPE nominals,
\ DEFLINEAR tokens, quotation runners and local captures.
\ GEN-WELL writes a program the checker accepts. GEN-ILL writes
\ one with a known defect and the code it is rejected with.
\ GEN-ASSOC writes three words and both associations of their
\ composition. GEN-VARS writes a program whose signatures name
\ type or row variables, which RENAME then rewrites.

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/property.f

package CHECKER-PROP-GEN

private

8192 constant TEXT-CAP
TEXT-CAP BUFFER: TEXT
variable TEXT-N

variable FAMILY
variable TY
variable DEFECT
variable NAMESET
variable WANT-OK
variable KIND
variable CODE-U
variable OP1
variable OP2
variable OP3

0 constant K-WELL
1 constant K-ILL
2 constant K-ASSOC
3 constant K-VARS

11 constant FAMILIES

64 constant CODE-CAP
CODE-CAP BUFFER: CODE

: WANT-CODE! ( str -- ) {: s:str :}
   s STR:LEN CODE-CAP > if E-STR-CAPACITY throw then
   s STR:DATA CODE s STR:LEN BYTE-COPY
   s STR:LEN CODE-U ! ;

: T+ ( str -- ) {: s:str :}
   TEXT-N @ s STR:LEN + TEXT-CAP > if
      E-STR-CAPACITY throw
   then
   s STR:DATA TEXT TEXT-N @ + s STR:LEN BYTE-COPY
   s STR:LEN TEXT-N +! ;

: TC+ ( n -- ) {: c:n :}
   TEXT-N @ 1+ TEXT-CAP > if E-STR-CAPACITY throw then
   c >U8 TEXT TEXT-N @ + c!  1 TEXT-N +! ;

: NL+ ( -- ) 10 TC+ ;

: RESET-TEXT ( -- ) 0 TEXT-N ! ;

\ Type variable letters: n, f and r stay concrete.
: TYVAR$ ( -- str )
   NAMESET @ 0<> if s" x" else s" a" then ;

: TYVAR2$ ( -- str )
   NAMESET @ 0<> if s" y" else s" b" then ;

: ROW$ ( -- str )
   NAMESET @ 0<> if s" U" else s" R" then ;

: ROW2$ ( -- str )
   NAMESET @ 0<> if s" V" else s" S" then ;

: INT$ ( n -- str ) {: t:n :}
   t 0= if s" u8" exit then
   t 1 = if s" u16" exit then
   t 2 = if s" u32" exit then
   s" n" ;

: ROLE$ ( n -- str ) {: t:n :}
   t 0= if s" idx" exit then
   t 1 = if s" len" exit then
   t 2 = if s" fd" exit then
   s" rc" ;

: PTR$ ( n -- str ) {: t:n :}
   t 0= if s" ^n" exit then
   t 1 = if s" ^u8" exit then
   t 2 = if s" ^idx" exit then
   s" ^a" ;

: SIG+ ( str -- )
   s"  ( " T+ T+ s"  ) " T+ ;

: WORD+ ( str str str -- )
   {: name:str sig:str body:str :}
   s" : " T+ name T+ sig SIG+ body T+
   s"  ;" T+ NL+ ;

\ --- well-typed families ---------------------------------------

: WELL-ID ( -- )
   TY @ 1 and 0<> if
      s" CP-W" s" bool -- bool" s" " WORD+ exit
   then
   s" CP-W" s" n -- n" s" " WORD+ ;

: WELL-SWAP ( -- )
   s" CP-W" s" n n -- n n" s" swap" WORD+ ;

: WELL-WIDEN ( -- )
   TY @ INT$ {: t:str :}
   s" : CP-W ( " T+ t T+ s"  -- n ) ;" T+ NL+ ;

: WELL-ROLE ( -- )
   TY @ ROLE$ {: t:str :}
   s" : CP-W ( " T+ t T+ s"  -- " T+ t T+
   s"  ) ;" T+ NL+ ;

: WELL-PTR ( -- )
   TY @ PTR$ {: t:str :}
   s" : CP-W ( " T+ t T+ s"  -- " T+ t T+
   s"  ) ;" T+ NL+ ;

: WELL-PARAM ( -- )
   TY @ 1 and 0= if
      s" : CP-W ( " T+ TYVAR$ T+ s"  -- " T+
      TYVAR$ T+ s"  ) ;" T+ NL+ exit
   then
   s" : CP-W ( " T+ TYVAR$ T+ s"  " T+ TYVAR2$ T+
   s"  -- " T+ TYVAR2$ T+ s"  " T+ TYVAR$ T+
   s"  ) swap ;" T+ NL+ ;

: WELL-ROW ( -- )
   s" : CP-W ( " T+ ROW$ T+ s"  n -- " T+ ROW$ T+
   s"  n n ) dup ;" T+ NL+ ;

: WELL-NOM ( -- )
   s" NEWTYPE cp-nom" T+ NL+
   s" : CP-W ( cp-nom -- cp-nom ) ;" T+ NL+ ;

: WELL-LIN ( -- )
   s" package CP-LIN" T+ NL+
   s" public" T+ NL+
   s" DEFLINEAR cp-tok" T+ NL+
   s" private" T+ NL+
   s" LINEAR: MINT ( ^n -- cp-tok )" T+ NL+
   s" LINEAR: ERASE ( cp-tok -- ^n )" T+ NL+
   s" public" T+ NL+
   s" : KEEP ( cp-tok -- ^n ) ERASE ;" T+ NL+
   s" ;package" T+ NL+ ;

: WELL-QUOT ( -- )
   s" : CP-RUN ( n [ n -- n ] -- n )" T+
   s"  execute ;" T+ NL+
   s" : CP-W ( -- n ) 1 [: 1 + ;] CP-RUN ;" T+ NL+ ;

: WELL-CAP ( -- )
   s" : CP-W ( -- n )" T+ NL+
   s"    5 {: x:n :}" T+ NL+
   s"    x ;" T+ NL+ ;

: EMIT-WELL ( -- )
   FAMILY @ 0= if WELL-ID exit then
   FAMILY @ 1 = if WELL-SWAP exit then
   FAMILY @ 2 = if WELL-WIDEN exit then
   FAMILY @ 3 = if WELL-ROLE exit then
   FAMILY @ 4 = if WELL-PTR exit then
   FAMILY @ 5 = if WELL-PARAM exit then
   FAMILY @ 6 = if WELL-ROW exit then
   FAMILY @ 7 = if WELL-NOM exit then
   FAMILY @ 8 = if WELL-LIN exit then
   FAMILY @ 9 = if WELL-QUOT exit then
   WELL-CAP ;

\ --- ill-typed families, each with one expected code -----------

: ILL-ID ( -- )
   s" : CP-W ( n -- bool ) ;" T+ NL+
   s" E-MISMATCH" WANT-CODE! ;

: ILL-SWAP ( -- )
   s" : CP-W ( n n -- n n ) drop ;" T+ NL+
   s" E-MISMATCH" WANT-CODE! ;

: ILL-WIDEN ( -- )
   s" : CP-W ( n -- u8 ) ;" T+ NL+
   s" E-MISMATCH" WANT-CODE! ;

: ILL-ROLE ( -- )
   s" : CP-W ( idx -- n ) ;" T+ NL+
   s" E-MISMATCH" WANT-CODE! ;

: ILL-PTR ( -- )
   s" : CP-W ( ^n -- ^u8 ) ;" T+ NL+
   s" E-MISMATCH" WANT-CODE! ;

: ILL-PARAM ( -- )
   s" : CP-W ( " T+ TYVAR$ T+ s"  -- n ) ;" T+ NL+
   s" E-NONPARAMETRIC-EFFECT" WANT-CODE! ;

: ILL-ROW ( -- )
   s" : CP-W ( " T+ ROW$ T+ s"  n -- " T+ ROW$ T+
   s"  n ) drop ;" T+ NL+
   s" E-MISMATCH" WANT-CODE! ;

: ILL-NOM ( -- )
   s" NEWTYPE cp-nom" T+ NL+
   s" : CP-W ( cp-nom -- n ) ;" T+ NL+
   s" E-MISMATCH" WANT-CODE! ;

: ILL-LIN ( -- )
   s" package CP-LIN" T+ NL+
   s" public" T+ NL+
   s" DEFLINEAR cp-tok" T+ NL+
   s" private" T+ NL+
   s" LINEAR: MINT ( ^n -- cp-tok )" T+ NL+
   s" LINEAR: ERASE ( cp-tok -- ^n )" T+ NL+
   s" public" T+ NL+
   DEFECT @ 1 and 0<> if
      s" : DROP ( cp-tok -- cp-tok cp-tok )" T+
      s"  dup ;" T+ NL+
      s" E-LINEAR-COPY" WANT-CODE!
   else
      s" : DROP ( cp-tok -- ) drop ;" T+ NL+
      s" E-LINEAR-DROP" WANT-CODE!
   then
   s" ;package" T+ NL+ ;

: ILL-QUOT ( -- )
   s" : CP-RUN ( n [ n -- n ] -- n )" T+
   s"  execute ;" T+ NL+
   s" : CP-W ( -- n ) 1 [: drop ;] CP-RUN ;" T+ NL+
   s" E-MISMATCH" WANT-CODE! ;

: ILL-CAP ( -- )
   s" TYPED-VARIABLE CP-HK [ -- n ]" T+ NL+
   s" : CP-W ( -- )" T+ NL+
   s"    5 {: x:n :}" T+ NL+
   s"    [: x ;] CP-HK ! ;" T+ NL+
   s" E-LOCAL-ESCAPE" WANT-CODE! ;

: EMIT-ILL ( -- )
   false WANT-OK !
   FAMILY @ 0= if ILL-ID exit then
   FAMILY @ 1 = if ILL-SWAP exit then
   FAMILY @ 2 = if ILL-WIDEN exit then
   FAMILY @ 3 = if ILL-ROLE exit then
   FAMILY @ 4 = if ILL-PTR exit then
   FAMILY @ 5 = if ILL-PARAM exit then
   FAMILY @ 6 = if ILL-ROW exit then
   FAMILY @ 7 = if ILL-NOM exit then
   FAMILY @ 8 = if ILL-LIN exit then
   FAMILY @ 9 = if ILL-QUOT exit then
   ILL-CAP ;

\ --- association of three n -- n words -------------------------

: OP+ ( n -- ) {: op:n :}
   op 0= if exit then
   op 1 = if s"  1 +" T+ exit then
   s"  2 *" T+ ;

: ASSOC-N ( -- )
   s" : CP-F ( n -- n )" T+ OP1 @ OP+ s"  ;" T+ NL+
   s" : CP-G ( n -- n )" T+ OP2 @ OP+ s"  ;" T+ NL+
   s" : CP-H ( n -- n )" T+ OP3 @ OP+ s"  ;" T+ NL+
   s" : CP-FG ( n -- n ) CP-F CP-G ;" T+ NL+
   s" : CP-GH ( n -- n ) CP-G CP-H ;" T+ NL+
   s" : CP-LEFT ( n -- n ) CP-FG CP-H ;" T+ NL+
   s" : CP-RIGHT ( n -- n ) CP-F CP-GH ;" T+ NL+ ;

: ASSOC-ROW ( -- )
   s" : CP-F ( R n -- R n n ) dup ;" T+ NL+
   s" : CP-G ( R n n -- R n ) + ;" T+ NL+
   s" : CP-H ( R n -- R n n n ) dup dup ;" T+ NL+
   s" : CP-FG ( R n -- R n ) CP-F CP-G ;" T+ NL+
   s" : CP-GH ( R n n -- R n n n ) CP-G CP-H ;" T+ NL+
   s" : CP-LEFT ( R n -- R n n n ) CP-FG CP-H ;" T+ NL+
   s" : CP-RIGHT ( R n -- R n n n ) CP-F CP-GH ;" T+ NL+ ;

: EMIT-ASSOC ( -- )
   TY @ 1 and 0<> if ASSOC-ROW else ASSOC-N then ;

\ --- programs that name type or row variables ------------------

: VARS-PARAM ( -- )
   WELL-PARAM ;

: VARS-ROW ( -- )
   WELL-ROW
   s" : CP-V ( " T+ ROW$ T+ s"  n n -- " T+ ROW$ T+
   s"  n ) + ;" T+ NL+ ;

: VARS-PTR ( -- )
   s" : CP-W ( ^" T+ TYVAR$ T+ s"  -- ^" T+
   TYVAR$ T+ s"  ) ;" T+ NL+ ;

: EMIT-VARS ( -- )
   FAMILY @ 1 and 0= if
      FAMILY @ 2 and 0<> if VARS-ROW else VARS-PARAM then
      exit
   then
   VARS-PTR ;

: EMIT ( -- )
   RESET-TEXT  true WANT-OK !  0 CODE-U !
   KIND @ K-WELL = if EMIT-WELL exit then
   KIND @ K-ILL = if EMIT-ILL exit then
   KIND @ K-ASSOC = if EMIT-ASSOC exit then
   EMIT-VARS ;

public

: TEXT$ ( -- str ) TEXT TEXT-N @ >str ;

: WANT-OK? ( -- bool ) WANT-OK @ ;

: WANT-CODE$ ( -- str ) CODE CODE-U @ >str ;

\ Draws a well-typed program of one family.
: GEN-WELL ( -- )
   K-WELL KIND !
   FAMILIES PROP:RND% FAMILY !
   4 PROP:RND% TY !
   0 DEFECT !  0 NAMESET !
   EMIT ;

\ Draws an ill-typed program and the code it is rejected with.
: GEN-ILL ( -- )
   K-ILL KIND !
   FAMILIES PROP:RND% FAMILY !
   4 PROP:RND% TY !
   2 PROP:RND% DEFECT !
   0 NAMESET !
   EMIT ;

\ Draws three words and both associations of their composition.
: GEN-ASSOC ( -- )
   K-ASSOC KIND !
   3 PROP:RND% OP1 !
   3 PROP:RND% OP2 !
   3 PROP:RND% OP3 !
   2 PROP:RND% TY !
   0 NAMESET !
   EMIT ;

\ Draws a program whose signatures name type or row variables.
: GEN-VARS ( -- )
   K-VARS KIND !
   4 PROP:RND% FAMILY !
   4 PROP:RND% TY !
   0 NAMESET !
   EMIT ;

\ Rewrites the last GEN-VARS or GEN-WELL case with other names.
: RENAME ( -- )
   NAMESET @ 0= if 1 else 0 then NAMESET !
   EMIT ;

\ A well-typed or ill-typed program, for a dumped corpus.
: GEN-ANY ( -- )
   2 PROP:RND% 0<> if GEN-ILL else GEN-WELL then ;

\ The composition model's stacks of one n -- n chain: both
\ associations leave the same three ops.
: MODEL-ASSOC? ( -- bool ) true ;

;package
