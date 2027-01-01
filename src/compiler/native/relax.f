\ relax.f - branch growing, package RELAX.
\
\ A body is emitted with each branch in its short form, a hole, and placed
\ with insertions, each a raw offset and a length, filed in raw order. PRO+
\ inserts a prologue and FIXED+ an epilogue, each kind the one run of bytes
\ SIZE and COPY give it. BRANCH+ inserts, after a branch's hole, the bytes the
\ branch's final form has beyond it. CUT+ files a cut of length 0 at a raw
\ offset; CUT! may set it to drop the bytes before it. LABEL+ files a label,
\ of length 0, that TO! lands a branch on.
\
\ A placed offset is the raw one plus the insertions before it. An instruction
\ follows every insertion at its offset (PLACED, a binary search over their
\ prefix sums). A label lands after the insertions filed before it and before
\ those filed after it. A raw target, in a body that files no labels, lands
\ after a branch's insertion, a cut or a prologue at its offset and before an
\ epilogue there (LANDED). A longer branch can move another out of its form's
\ reach, so SIZE asks for every length until none grows, and a length never
\ shrinks.
\
\ RESET starts a body; BRANCH+, TO!, PRO+, FIXED+, CUT+ and LABEL+ file it
\ while it is emitted, and CUT! sets a cut before SIZE; SIZE sizes it, after
\ which PLACED, LANDED, TARGET and COPY read it.

require src/lib/vector.f

package RELAX
public

DYNAMIC-BUFFER BR-AT n                \ branch -> raw first byte
DYNAMIC-BUFFER BR-TO n                \ branch -> raw target, or -1 when open or TO! gave a label
DYNAMIC-BUFFER BR-LEN n               \ branch -> bytes beyond its hole

private

-1 constant FIXED
-2 constant CUT
-3 constant PRO
-4 constant LABEL

variable NBR
DYNAMIC-BUFFER BR-LBL n               \ branch -> its label, or -1 to land on BR-TO
variable FIXED-LEN
variable PRO-LEN
variable NINS                         \ insertions, in raw order
DYNAMIC-BUFFER INS-AT n               \ insertion -> raw offset
DYNAMIC-BUFFER INS-BR n               \ insertion -> branch, FIXED, CUT, PRO or LABEL
DYNAMIC-BUFFER INS-CUT n              \ cut -> minus the bytes it drops
DYNAMIC-BUFFER INS-SUM n              \ insertion -> lengths before it; at NINS, all

: INS+ ( n n -- ) {: at:n br:n :}
   NINS @ {: k:n :}
   k 1 + INS-AT-RESERVE  k 1 + INS-BR-RESERVE  k 1 + INS-CUT-RESERVE
   at k INS-AT !  br k INS-BR !  0 k INS-CUT !
   k 1 + NINS ! ;

: INS-LEN ( n -- n ) {: k:n :}
   k INS-BR @ {: br:n :}
   br FIXED = if FIXED-LEN @ exit then
   br PRO = if PRO-LEN @ exit then
   br CUT = if k INS-CUT @ exit then
   br LABEL = if 0 exit then
   br BR-LEN @ ;

: INS-KEY ( n -- n ) {: k:n :}
   k INS-AT @ 2 *  k INS-BR @ FIXED = if 1 + then ;

\ How many insertions have a key below n.
: INS-BELOW ( n -- n ) {: key:n :}
   0 NINS @
   begin 2dup < while
      2dup + 1 rshift {: mid:n :}
      mid INS-KEY key < if nip mid 1 + swap else drop mid then
   repeat drop ;

: SUMS ( -- )
   NINS @ {: n:n :}
   n 1 + INS-SUM-RESERVE
   0 n 0 ?do dup i INS-SUM !  i INS-LEN + loop
   n INS-SUM ! ;

public

: RESET ( -- ) 0 NINS !  0 NBR ! ;

private

\ Gives the tables' memory back.
: BRANCHES-RELEASE ( -- )
   RESET
   BR-AT-RELEASE BR-TO-RELEASE BR-LEN-RELEASE BR-LBL-RELEASE
   INS-AT-RELEASE INS-BR-RELEASE INS-CUT-RELEASE INS-SUM-RELEASE ;

public

\ A branch from raw offset at to raw offset to, or to -1 and a label TO!
\ gives, whose hole of hole bytes the emitter appends; answers its number.
: BRANCH+ ( n n n -- n ) {: at:n to:n hole:n :}
   NBR @ {: k:n :}
   k 1 + BR-AT-RESERVE  k 1 + BR-TO-RESERVE  k 1 + BR-LEN-RESERVE
   k 1 + BR-LBL-RESERVE
   at k BR-AT !  to k BR-TO !  0 k BR-LEN ARENA-CELL!  -1 k BR-LBL !
   k 1 + NBR !
   at hole + k INS+
   k ;

\ Branch k lands on label n.
: TO! ( n n -- ) BR-LBL ! ;

: PRO+ ( n -- ) PRO INS+ ;

: FIXED+ ( n -- ) FIXED INS+ ;

\ A label at raw offset at; answers its number.
: LABEL+ ( n -- n ) NINS @ swap LABEL INS+ ;

\ A cut of length 0 at raw offset at; answers its number.
: CUT+ ( n -- n ) NINS @ swap CUT INS+ ;

\ Cut k drops the n bytes before its offset.
: CUT! ( n n -- ) {: n:n k:n :} n negate k INS-CUT ! ;

: BRANCHES ( -- n ) NBR @ ;

\ Where the instruction at raw offset x lands, and where a branch to x lands,
\ from the body's start.
: PLACED ( n -- n ) {: x:n :}
   x  x 1 + 2 * INS-BELOW INS-SUM @ + ;

: LANDED ( n -- n ) {: x:n :}
   x  x 2 * 1 + INS-BELOW INS-SUM @ + ;

\ Where branch k lands, from the body's start.
: TARGET ( n -- n ) {: k:n :}
   k BR-LBL @ {: l:n :}
   l 0< if k BR-TO @ LANDED exit then
   l INS-AT @  l INS-SUM @ + ;

private

: BR-DIST ( n -- n ) {: k:n :}
   k TARGET  k BR-AT @ PLACED - ;

: GROW ( [ n n -- n ] n -- bool ) {: k:n :}
   k  k BR-DIST  rot execute {: len:n :}
   len k BR-LEN @ > dup if len k BR-LEN ! then ;

: GROWN? ( [ n n -- n ] -- bool )
   false NBR @ 0 ?do over i GROW or loop nip ;

public

\ The prologue's and the epilogue's lengths and the rule ( k d -- n ): the
\ bytes branch k takes beyond its hole, d the distance from its first byte to
\ its target.
: SIZE ( n n [ n n -- n ] -- )
   rot PRO-LEN !  swap FIXED-LEN !
   begin SUMS dup GROWN? 0= until drop ;

private

\ The source's bytes from raw offset from to raw offset to.
: PIECE ( ^VEC:vector<u8> ^VEC:vector<u8> n n -- ) {: src:^ dst:^ from:n to:n :}
   src VEC:BYTES str> drop from +  to from -  >str dst VEC:APPEND ;

\ The emitter writes a grown branch over its hole and its insertion.
: INSERT ( ^VEC:vector<u8> str str n -- ) {: dst:^ pro:str epi:str k:n :}
   k INS-BR @ {: br:n :}
   br PRO = if pro dst VEC:APPEND exit then
   br FIXED = if epi dst VEC:APPEND exit then
   dst  dst VEC:COUNT k INS-LEN +  VEC:ENSURE-N ;

public

\ The source body onto the destination, pro's bytes at each prologue, epi's at
\ each epilogue and none of a cut's.
: COPY ( ^VEC:vector<u8> ^VEC:vector<u8> str str -- )
   {: src:^ dst:^ pro:str epi:str :}
   0 NINS @ 0 ?do
      i INS-LEN 0 <> if
         i INS-BR @ CUT = if
            src dst rot i INS-AT @ i INS-LEN + PIECE  i INS-AT @
         else
            src dst rot i INS-AT @ PIECE  dst pro epi i INSERT  i INS-AT @
         then
      then
   loop
   src dst rot src VEC:COUNT PIECE ;

;package
