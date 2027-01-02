\ checker-prop-gen.f - generators of checker programs, package
\ CHECKER-PROP-GEN. PROP draws a case; EMIT writes it. A size
\ draw of rank 0 is the empty body, and MORE? starts each extra
\ piece, so reduction shrinks toward one word. Later workstreams
\ re-emit a drawn case, rename its type and row variables, and
\ read TEXT$.
\
\ Well-typed programs compose smaller pieces: nested ( n -- n )
\ bodies, row words, parametric calls, quotations inside
\ quotations that read a local, linear tokens through calls and
\ branches, and IF/ELSE and counted loops. Ill-typed programs
\ keep a well-typed prefix and end in one defect whose code is
\ known: mismatch, row underflow and overflow, parametricity,
\ linear copy/drop/local/memory, local escape, control, and cast.

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/property.f

package CHECKER-PROP-GEN

private

16384 constant TEXT-CAP
TEXT-CAP BUFFER: TEXT
variable TEXT-N

variable FAMILY
variable TY
variable DEFECT
variable NAMESET
variable WANT-OK
variable KIND
variable CODE-U
variable SIZE
variable OP1
variable OP2
variable OP3

0 constant K-WELL
1 constant K-ILL
2 constant K-ASSOC
3 constant K-VARS

8 constant FAMILIES
16 constant DEFECTS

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
: SP+ ( -- ) 32 TC+ ;
: RESET-TEXT ( -- ) 0 TEXT-N ! ;

: TYVAR$ ( -- str )
   NAMESET @ 0<> if s" x" else s" a" then ;

: TYVAR2$ ( -- str )
   NAMESET @ 0<> if s" y" else s" b" then ;

: ROW$ ( -- str )
   NAMESET @ 0<> if s" U" else s" R" then ;

\ A stack-neutral ( n -- n ) piece that calls no helper.
: LEAF ( n -- ) {: sz:n :}
   sz 0= if s" dup drop" T+ exit then
   5 PROP:RND% {: k:n :}
   k 0= if s" 1 +" T+ exit then
   k 1 = if s" dup drop" T+ exit then
   k 2 = if
      s" true if " T+  sz 1- RECURSE
      s"  else " T+  sz 1- RECURSE
      s"  then" T+ exit
   then
   k 3 = if
      s" 2 0 do " T+  sz 1- RECURSE
      s"  loop" T+ exit
   then
   s" [: " T+  sz 1- RECURSE
   s"  ;] execute" T+ ;

\ A stack-neutral piece that may call CP-H.
: NEUTRAL ( n -- ) {: sz:n :}
   sz 0= if sz LEAF exit then
   6 PROP:RND% 5 = if s" CP-H" T+ exit then
   sz LEAF ;

: HELPER-N ( -- )
   s" : CP-H ( n -- n ) " T+
   SIZE @ LEAF  s"  ;" T+ NL+ ;

: WELL-NEST ( -- )
   HELPER-N
   s" : CP-W ( n -- n ) " T+
   SIZE @ NEUTRAL  s"  ;" T+ NL+ ;

: WELL-ROW ( -- )
   s" : CP-R ( " T+ ROW$ T+ s"  n -- " T+
   ROW$ T+ s"  n ) dup drop ;" T+ NL+
   s" : CP-W ( " T+ ROW$ T+ s"  n -- " T+
   ROW$ T+ s"  n ) CP-R ;" T+ NL+ ;

: WELL-PARAM ( -- )
   s" : CP-ID ( " T+ TYVAR$ T+ s"  -- " T+
   TYVAR$ T+ s"  ) ;" T+ NL+
   s" : CP-PASS ( " T+ TYVAR$ T+ s"  -- " T+
   TYVAR$ T+ s"  ) CP-ID CP-ID ;" T+ NL+
   s" : CP-W ( n -- n ) CP-PASS ;" T+ NL+ ;

: WELL-QUOT ( -- )
   s" : CP-W ( -- n )" T+ NL+
   s"    5 {: x:n :}" T+ NL+
   s"    [: [: x ;] execute ;] execute ;" T+ NL+ ;

: WELL-LIN ( -- )
   s" package CP-LIN" T+ NL+
   s" public" T+ NL+
   s" DEFLINEAR cp-tok" T+ NL+
   s" private" T+ NL+
   s" LINEAR: MINT ( ^n -- cp-tok )" T+ NL+
   s" LINEAR: ERASE ( cp-tok -- ^n )" T+ NL+
   s" public" T+ NL+
   s" : USE ( cp-tok -- ^n ) ERASE ;" T+ NL+
   s" : CP-W ( cp-tok bool -- ^n )" T+ NL+
   s"    if USE else USE then ;" T+ NL+
   s" ;package" T+ NL+ ;

: WELL-WIDEN ( -- )
   s" : CP-W ( u8 -- n ) ;" T+ NL+ ;

: WELL-PTR ( -- )
   s" : CP-W ( ^n -- ^n ) ;" T+ NL+ ;

: WELL-NOM ( -- )
   s" NEWTYPE cp-nom" T+ NL+
   s" : CP-W ( cp-nom -- cp-nom ) ;" T+ NL+ ;

: EMIT-WELL ( -- )
   FAMILY @ 0= if WELL-NEST exit then
   FAMILY @ 1 = if WELL-ROW exit then
   FAMILY @ 2 = if WELL-PARAM exit then
   FAMILY @ 3 = if WELL-QUOT exit then
   FAMILY @ 4 = if WELL-LIN exit then
   FAMILY @ 5 = if WELL-WIDEN exit then
   FAMILY @ 6 = if WELL-PTR exit then
   WELL-NOM ;

: PREFIX ( -- )
   SIZE @ 0= if exit then
   HELPER-N
   s" : CP-P ( n -- n ) " T+
   SIZE @ NEUTRAL  s"  ;" T+ NL+ ;

: ILL-MISMATCH ( -- )
   s" : CP-W ( n -- bool ) ;" T+ NL+
   s" E-MISMATCH" WANT-CODE! ;

: ILL-UNDER ( -- )
   s" : CP-W ( -- n ) + ;" T+ NL+
   s" E-INPUT-UNDERFLOW" WANT-CODE! ;

: ILL-OVER ( -- )
   s" : CP-W ( n -- n ) dup ;" T+ NL+
   s" E-MISMATCH" WANT-CODE! ;

: ILL-PARAM ( -- )
   s" : CP-W ( " T+ TYVAR$ T+
   s"  -- " T+ TYVAR$ T+ s"  ) 1 + ;" T+ NL+
   s" E-NONPARAMETRIC-EFFECT" WANT-CODE! ;

: ILL-ROW ( -- )
   s" : CP-W ( " T+ ROW$ T+ s"  n -- " T+
   ROW$ T+ s"  n ) drop ;" T+ NL+
   s" E-MISMATCH" WANT-CODE! ;

: LIN-HEAD ( -- )
   s" package CP-LIN" T+ NL+
   s" public" T+ NL+
   s" DEFLINEAR cp-tok" T+ NL+
   s" private" T+ NL+
   s" LINEAR: MINT ( ^n -- cp-tok )" T+ NL+
   s" LINEAR: ERASE ( cp-tok -- ^n )" T+ NL+
   s" public" T+ NL+ ;

: ILL-LCOPY ( -- )
   LIN-HEAD
   s" : CP-W ( cp-tok -- cp-tok cp-tok ) dup ;" T+ NL+
   s" ;package" T+ NL+
   s" E-LINEAR-COPY" WANT-CODE! ;

: ILL-LDROP ( -- )
   LIN-HEAD
   s" : CP-W ( cp-tok -- ) drop ;" T+ NL+
   s" ;package" T+ NL+
   s" E-LINEAR-DROP" WANT-CODE! ;

: ILL-LLOCAL ( -- )
   s" DEFLINEAR cp-tok" T+ NL+
   s" : CP-W ( cp-tok -- ) {: t :} t drop ;" T+ NL+
   s" E-LINEAR-LOCAL" WANT-CODE! ;

: ILL-LMEM ( -- )
   s" DEFLINEAR cp-tok" T+ NL+
   s" : CP-W ( cp-tok ^cp-tok -- ) ! ;" T+ NL+
   s" E-LINEAR-MEMORY" WANT-CODE! ;

: ILL-ESCAPE ( -- )
   s" : CP-W ( -- [ -- ] ) 1 {: v :} [: v drop ;] ;" T+ NL+
   s" E-LOCAL-ESCAPE" WANT-CODE! ;

: ILL-NOLOOP ( -- )
   s" : CP-W ( -- ) i drop ;" T+ NL+
   s" E-NO-LOOP" WANT-CODE! ;

: ILL-EXIT ( -- )
   s" : CP-W ( -- ) 3 0 do exit loop ;" T+ NL+
   s" E-EXIT-IN-LOOP" WANT-CODE! ;

: ILL-ORPHAN ( -- )
   s" : CP-W ( -- ) then ;" T+ NL+
   s" E-CONTROL-ORPHAN" WANT-CODE! ;

: ILL-CAST-LIN ( -- )
   s" package CP-CAST" T+ NL+
   s" DEFLINEAR cp-tok" T+ NL+
   s" private" T+ NL+
   s" CAST: BAD ( cp-tok -- n )" T+ NL+
   s" public ;package" T+ NL+
   s" E-CAST-LINEAR" WANT-CODE! ;

: ILL-CAST-XT ( -- )
   s" package CP-CAST" T+ NL+
   s" private" T+ NL+
   s" CAST: BAD ( n -- xt )" T+ NL+
   s" public ;package" T+ NL+
   s" E-CAST-CLASS" WANT-CODE! ;

: ILL-STALE ( -- )
   s" : CP-BOOM ( ^u8 -- ) drop 1 throw ;" T+ NL+
   s" : CP-W ( ^u8 -- n )" T+ NL+
   s"    [: CP-BOOM ;] catch {: v code:n :}" T+ NL+
   s"    v c@ ;" T+ NL+
   s" E-STALE-READ" WANT-CODE! ;

: EMIT-ILL ( -- )
   false WANT-OK !
   PREFIX
   DEFECT @ 0= if ILL-MISMATCH exit then
   DEFECT @ 1 = if ILL-UNDER exit then
   DEFECT @ 2 = if ILL-OVER exit then
   DEFECT @ 3 = if ILL-PARAM exit then
   DEFECT @ 4 = if ILL-ROW exit then
   DEFECT @ 5 = if ILL-LCOPY exit then
   DEFECT @ 6 = if ILL-LDROP exit then
   DEFECT @ 7 = if ILL-LLOCAL exit then
   DEFECT @ 8 = if ILL-LMEM exit then
   DEFECT @ 9 = if ILL-ESCAPE exit then
   DEFECT @ 10 = if ILL-NOLOOP exit then
   DEFECT @ 11 = if ILL-EXIT exit then
   DEFECT @ 12 = if ILL-ORPHAN exit then
   DEFECT @ 13 = if ILL-CAST-LIN exit then
   DEFECT @ 14 = if ILL-CAST-XT exit then
   ILL-STALE ;

: OP-BODY ( n -- ) {: op:n :}
   op 0= if SIZE @ LEAF exit then
   op 1 = if s" 1 +" T+ exit then
   s" 2 *" T+ ;

: ASSOC-N ( -- )
   s" : CP-F ( n -- n ) " T+ OP1 @ OP-BODY
   s"  ;" T+ NL+
   s" : CP-G ( n -- n ) " T+ OP2 @ OP-BODY
   s"  ;" T+ NL+
   s" : CP-H ( n -- n ) " T+ OP3 @ OP-BODY
   s"  ;" T+ NL+
   s" : CP-FG ( n -- n ) CP-F CP-G ;" T+ NL+
   s" : CP-GH ( n -- n ) CP-G CP-H ;" T+ NL+
   s" : CP-LEFT ( n -- n ) CP-FG CP-H ;" T+ NL+
   s" : CP-RIGHT ( n -- n ) CP-F CP-GH ;" T+ NL+ ;

: ASSOC-ROW ( -- )
   s" : CP-F ( " T+ ROW$ T+ s"  n -- " T+
   ROW$ T+ s"  n n ) dup ;" T+ NL+
   s" : CP-G ( " T+ ROW$ T+ s"  n n -- " T+
   ROW$ T+ s"  n ) + ;" T+ NL+
   s" : CP-H ( " T+ ROW$ T+ s"  n -- " T+
   ROW$ T+ s"  n n n ) dup dup ;" T+ NL+
   s" : CP-FG ( " T+ ROW$ T+ s"  n -- " T+
   ROW$ T+ s"  n ) CP-F CP-G ;" T+ NL+
   s" : CP-GH ( " T+ ROW$ T+ s"  n n -- " T+
   ROW$ T+ s"  n n n ) CP-G CP-H ;" T+ NL+
   s" : CP-LEFT ( " T+ ROW$ T+ s"  n -- " T+
   ROW$ T+ s"  n n n ) CP-FG CP-H ;" T+ NL+
   s" : CP-RIGHT ( " T+ ROW$ T+ s"  n -- " T+
   ROW$ T+ s"  n n n ) CP-F CP-GH ;" T+ NL+ ;

: EMIT-ASSOC ( -- )
   TY @ 1 and 0<> if ASSOC-ROW else ASSOC-N then ;

: EMIT-VARS ( -- )
   FAMILY @ 1 and 0= if WELL-PARAM exit then
   WELL-ROW ;

: EMIT ( -- )
   RESET-TEXT  true WANT-OK !  0 CODE-U !
   KIND @ K-WELL = if EMIT-WELL exit then
   KIND @ K-ILL = if EMIT-ILL exit then
   KIND @ K-ASSOC = if EMIT-ASSOC exit then
   EMIT-VARS ;

: DRAW-SIZE ( -- )
   0 3 PROP:BETWEEN SIZE ! ;

public

: TEXT$ ( -- str ) TEXT TEXT-N @ >str ;
: WANT-OK? ( -- bool ) WANT-OK @ ;
: WANT-CODE$ ( -- str ) CODE CODE-U @ >str ;

: GEN-WELL ( -- )
   K-WELL KIND !
   FAMILIES PROP:RND% FAMILY !
   4 PROP:RND% TY !
   0 DEFECT !  0 NAMESET !
   DRAW-SIZE  EMIT ;

: GEN-ILL ( -- )
   K-ILL KIND !
   0 FAMILY !  0 TY !
   DEFECTS PROP:RND% DEFECT !
   0 NAMESET !
   DRAW-SIZE  EMIT ;

: GEN-ASSOC ( -- )
   K-ASSOC KIND !
   3 PROP:RND% OP1 !
   3 PROP:RND% OP2 !
   3 PROP:RND% OP3 !
   2 PROP:RND% TY !
   0 NAMESET !
   DRAW-SIZE  EMIT ;

: GEN-VARS ( -- )
   K-VARS KIND !
   2 PROP:RND% FAMILY !
   0 TY !  0 NAMESET !
   DRAW-SIZE  EMIT ;

: RENAME ( -- )
   NAMESET @ 0= if 1 else 0 then NAMESET !
   EMIT ;

: GEN-ANY ( -- )
   2 PROP:RND% 0<> if GEN-ILL else GEN-WELL then ;

;package
