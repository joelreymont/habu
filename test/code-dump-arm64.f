\ code-dump-arm64.f - every live kernel record decodes through the arm64 code
\ dump. Needs a native arm64 engine.

require src/lib/test/assert.f
require test/gate-common.f
require src/habu/boot-cells.f
require src/habu/code-bytes.f
require src/compiler/native/dict.f
require src/lib/fmt.f
HB-TARGET-ARM64? [if] require tools/code-dump-arm.f [then]
require tools/code-dump-core.f
require src/lib/test/runner.f

package CODE-DUMP-ARM64-TEST
public
4 TYPED-BUFFER DUMP-TB n
DYNAMIC-BUFFER DUMP-DB n
: DUMP-TB@ ( n -- n ) DUMP-TB @ ;
: DUMP-DB@ ( n -- n ) DUMP-DB @ ;
: F3 ( r r r -- r ) {: a:r b:r c:r :} a b f* c f+ ;
: F3-CALL ( r r r -- r ) F3 ;
: F9 ( r r r r r r r r r -- r )
   {: a:r b:r c:r d:r e:r f:r g:r h:r i:r :}
   a b f* c f+ d f+ e f+ f f+ g f+ h f+ i f+ ;
: FETCH-ADD ( r ^r -- r ) @ f+ ;
: FETCH-ADD-CALL ( r ^r -- r ) FETCH-ADD ;
: GET ( ^t -- t ) @ ;
: GET-USE ( r ^r -- r ) GET f+ ;
: GET2 ( ^u -- u ) GET ;
: GET2-USE ( r ^r -- r ) GET2 f+ ;
: G3 ( t t t -- t t t )
   {: a b c :} c b a ;
: G3-USE ( r r r -- r ) G3 f+ f+ ;
: G3B ( u u u -- u u u ) G3 ;
: G3B-USE ( r r r -- r ) G3B f+ f+ ;
: W ( r t -- t r )
   {: a b :} b a ;
: W-N ( r n -- n r ) W ;
: W-R ( r r -- r r ) W ;
: ADVANCE ( ^n n -- n )
   {: a:^ bytes:n :}
   a @ {: at:n :} at bytes + a ! at ;
: ADVANCE-CALL ( ^n n -- n ) ADVANCE ;
: LZ ( n -- n ) leading-zeros ;
: TZ ( n -- n ) trailing-zeros ;
: LESS ( n n -- bool ) < ;
: LESS-AT ( ^bool n n -- ) LESS swap ! ;
: LESS-ONLY ( n n -- bool ) LESS ;
: LESS-ONLY-AT ( ^bool n n -- ) LESS-ONLY swap ! ;
: MAG ( n -- n ) dup 0< if negate then ; keep-call
: CLIP ( n -- n ) dup 0< if drop 0 exit then 1+ ;
: CLIP-USE ( n -- n ) CLIP 2 * ;
: SKEW ( n -- n ) dup 0< if negate exit else 2 * then 1+ ;
: SKEW-USE ( n -- n ) SKEW 3 + ;
: SUM-MAG ( n n -- n ) xor MAG 1+ ;
: SUM-MAG-USE ( n n -- n ) SUM-MAG 2 * ;
: MAG-ARMS ( n n -- n ) 0< if MAG else 1+ MAG then ;
: MAG-EXIT ( n n -- n ) 0< if MAG exit then 1+ ;
: MAG-MATCH ( option<n> -- n ) MATCH option none OF 42 MAG ENDOF some OF MAG ENDOF ;MATCH ;
: OPT-EXIT ( option<n> -- n ) MATCH option none OF 42 exit ENDOF some OF 1+ exit ENDOF ;MATCH ;
: NUL-EXIT ( nullable<n> -- n ) MATCH nullable none OF 5 exit ENDOF some OF @ exit ENDOF ;MATCH ;
: CASE-EXIT ( n -- n ) case 0 of 7 exit endof 1 of 8 exit endof drop 9 exit endcase ;
TYPED-VARIABLE NUL-CELL n
TYPED-VARIABLE NUL-OTHER n
: NUL-OR ( nullable<n> -- ^n ) MATCH nullable none OF NUL-CELL ENDOF some OF ENDOF ;MATCH ;
: NUL-OR-USE ( nullable<n> -- n ) NUL-OR @ 1+ ;
: NUL-AT ( nullable<n> -- ^n ) MATCH nullable some OF ENDOF none OF NUL-CELL ENDOF ;MATCH ;
: NUL-AT-USE ( nullable<n> -- n ) NUL-AT @ 2 * ;
: NUL-TEXT ( nullable<u8> -- ^u8 )
   MATCH nullable none OF s" " STR:DATA ENDOF some OF ENDOF ;MATCH ;
: NUL-TEXT-USE ( nullable<u8> -- ^u8 u8 ) NUL-TEXT dup c@ ;
: AB$ ( -- str ) s" ab" ;
: AB-USE ( -- u8 u8 ) AB$ STR:DATA dup c@ swap 1+ c@ ;
: AB-C ( -- ^u8 ) c" ab" ;
: AB-C-USE ( -- u8 u8 ) AB-C dup c@ swap 1+ c@ ;
: SUM-SQ-BEGIN ( r n -- r ) {: a:r n:n :}
   a a f* {: b:r :}
   0.0 n begin dup 0 > while  swap b f+ swap 1-  repeat drop ;
: SUM-SQ-DO ( r n -- r ) {: a:r n:n :}
   a a f* {: b:r :}
   0.0 n 0 ?do b f+ loop ;
: KEPT ( n -- n ) 1+ ; keep-call
: HELD-ARM ( n n -- n ) {: x:n :} 5 < if x MAG drop then x 1+ ; keep-call
: HELD-DEAD ( n n -- n ) {: x:n k:n :} k 0< if k MAG drop x MAG drop then k 1+ ; keep-call
: SPIN ( n -- n ) 1 0 do loop ;
: RES ( n n -- n ) {: q:n k:n :} k 0< if k SPIN drop q q q {: z1:n z2:n z3:n :} q z3 + z1 + z2 + SPIN drop then k 1+ ; keep-call
\ ADOPT-LIKE stores three cells through ROOM, whose only call is in its arm;
\ SRC-ADOPT writes its `if`s in place.
5 TYPED-BUFFER ROOM-TB n
TYPED-VARIABLE ROOM-CELL n
: NO-ROOM ( -- n ) 1 ; keep-call
: ROOM ( -- n ) ROOM-CELL @ dup 0= if drop NO-ROOM then ;
: ROOM-AT ( n -- ^n ) ROOM + ROOM-TB ;
: ADOPT-LIKE ( n -- ) 0 ROOM-AT !  1 1 ROOM-AT !  0 2 ROOM-AT ! ;
: SRC-ADOPT ( n -- )
   ROOM-CELL @ dup 0= if drop NO-ROOM then  0 + ROOM-TB !
   1  ROOM-CELL @ dup 0= if drop NO-ROOM then  1 + ROOM-TB !
   0  ROOM-CELL @ dup 0= if drop NO-ROOM then  2 + ROOM-TB ! ;
: ROOM2 ( -- n ) ROOM ROOM + ;
: ROOM2-USE ( -- n ) ROOM2 1+ ;
: ROOM-SUM ( n -- n ) 0 swap 0 ?do i ROOM-AT @ + loop ;
: CALLS-BOTH ( n -- n ) dup 0< if KEPT else NO-ROOM + then ;
: BOTH-SUM ( n -- n ) 0 swap 0 ?do i CALLS-BOTH + loop ;
: BOTH-THEN ( n -- n ) dup 0< if KEPT else KEPT then  dup 5 > if KEPT then  1+ ;
: KEPT-USE ( n -- n ) KEPT 2 * ;
: KEPT-LESS ( n n -- bool ) < ; keep-call
: KEPT-LESS-AT ( ^bool n n -- ) KEPT-LESS swap ! ;
: KEPT-MAG ( n n -- n ) xor MAG 1+ ; keep-call
: KEPT-MAG-USE ( n n -- n ) KEPT-MAG 2 * ;
: HALVES ( n -- n ) begin dup 1 > while 2 / repeat KEPT 1+ ;
: PASS-HOME ( n -- n ) KEPT 3 * {: x:n :} x KEPT x + ;
: JOIN-HOME ( n n -- n )
   0< if
      KEPT dup 3 * {: x:n :} x 0< if KEPT drop x exit then
   else
      dup 3 * {: z:n :} z 0< if KEPT drop z exit then
   then dup 7 xor * ;
: HOME-COPY ( n -- n ) KEPT {: y:n :} y {: x:n :} y 3 * KEPT x + ;
: CALL-IN-ARM ( n -- n )
   begin  dup 0< if KEPT then  dup 10 >  while  3 -  repeat ;
: CALL-EACH-TURN ( n -- n )
   0 swap begin dup 0 > while  swap KEPT swap 1-  repeat drop ;
: CALLS-IN-ARMS ( n -- n )
   begin dup 0 > while  dup 50 > if KEPT then  dup 60 > if KEPT then  3 -  repeat ;
: CALLS-IN-ARM-CASE ( n -- n )
   begin dup 0 > while  dup 50 > if KEPT then  dup case 70 of KEPT endof endcase  3 -  repeat ;
: CALLS-IN-IFS ( n -- n ) dup 0< if KEPT then  dup 5 > if KEPT then  1+ ;
\ A float's bits cast, so a float local bound from them starts in an x register.
CAST: N>R ( n -- r )
CAST: R>BITS ( r -- n )
: SUM-ARG-BEGIN ( n n -- r ) swap N>R swap {: b:r n:n :}
   0.0 n begin dup 0 > while  swap b f+ swap 1-  repeat drop ;
: SUM-ARG-DO ( n n -- r ) swap N>R swap {: b:r n:n :}
   0.0 n 0 ?do b f+ loop ;
: SUM-LOW ( n n -- r ) swap N>R swap {: b:r n:n :}
   0.0 n 0 ?do b 0.0 f+ f+ loop ;
: SUM-THREE ( n n n n -- r ) {: ab:n bb:n cb:n n:n :}
   ab N>R bb N>R cb N>R {: a:r b:r c:r :}
   0.0 n 0 ?do a b c f+ f+ f+ loop ;
: SUM-BITS ( n n -- n ) swap N>R swap {: b:r n:n :}
   0 n 0 ?do b R>BITS + loop ;
: SUM-BITS-DO ( n n -- n ) swap N>R swap {: b:r n:n :}
   0 n 0 do b R>BITS + loop ;
: SUM-MIXED ( n n n -- n ) {: bb:n xb:n n:n :} bb N>R xb N>R {: b:r x:r :}
   0 n 0 ?do b R>BITS x f>s + + loop ;
: SUM-SWAPPED ( n n n -- n ) {: bb:n xb:n n:n :} bb N>R xb N>R {: b:r x:r :}
   0 n 0 ?do x b swap f>s swap R>BITS + + loop ;
: SUM-PAST-STR ( n str n -- n ) {: bb:n s:str n:n :} bb N>R {: b:r :}
   0 n 0 ?do b s swap dup f>s swap f>s + nip + loop ;
: SUM-BITS-IN-D ( r n -- n ) {: a:r n:n :} a fabs {: b:r :}
   0 n 0 ?do b R>BITS + loop ;
: SUM-MIXED-IN-D ( r r n -- n ) {: a:r x:r n:n :} a fabs {: b:r :}
   0 n 0 ?do b R>BITS x f>s + + loop ;
: SUM-INNER ( r n -- r ) {: b:r n:n :}
   0.0 n 0 ?do  n 0 ?do b f+ loop  i MAG drop  loop ;
: SUM-CAPTURED ( r n -- r ) {: b:r n:n :}
   [: 0.0 n 0 ?do b f+ loop ;] execute ;
: DIFFS ( r r r r r r -- r r r r )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   ax cx f-  bx cx f-  ay cy f-  by cy f- ;
: FKEPT ( r -- r ) 1.0 f+ ; keep-call
: ADAPT ( r r r r r r -- r )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   ax ay bx by cx cy DIFFS {: acx:r bcx:r acy:r bcy:r :}
   acx FKEPT bcx f+ acy f+ bcy f+
   ax f+ ay f+ bx f+ by f+ cx f+ cy f+ ;
: TOWARD ( r r r r -- r ) {: x:r y:r al:r be:r :}
   al 0.5 f<= if x al y x f- f* f+ else y be x y f- f* f+ then ;
: LERP ( ^r ^r r r -- ) {: a:^ b:^ al:r be:r :}
   4 0 ?do a i cells + @ b i cells + @ al be TOWARD a i cells + ! loop ;
8 TYPED-BUFFER LERP-CELLS r
: ATOMICS ( ^n ^u8 -- n )
   dup atomic-u32@ over atomic-u32!  fence
   drop dup atomic@ over atomic!
   1 over atomic-add drop
   0 1 rot atomic-cas ;
private

\ Unit j of the word named s decoded, j from 1: its body, which its entry unit
\ enters with the top cells in x9 to x15, a float in d16 to d22, and which
\ gives its results back there, then its quotations' units.
: DUMP-UNIT ( str n -- ) {: s:str j:n :}
   s XREF-FIND MATCH nullable
      none OF s" code-dump-arm64: a word the test defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   rec NDICT:UNITS-AT {: u:n :}
   u NDICT:UNIT-SHAPE or 0= if
      s" code-dump-arm64: a word the test defines has no entry unit" EXIT-STATUS:FAILURE die
   then
   u j 1- NDICT:UNIT-START {: at:n :}
   u NDICT:UNITS-MORE j > if u j NDICT:UNIT-START else rec XREF-START rec XREF-CODE-BYTES + then
   {: stop:n :}
   at  stop at -  CODE-BYTES:AT {: code:str :}
   0 begin dup code STR:LEN < while
      {: off:n :}
      at off + FMT:.INT s" : " type
      code STR:DATA off +  code STR:LEN off -  >str  at off +  DUMP-DECODE:STEP cr
      off +
   repeat drop ;

: DUMP-BODY ( str -- ) 1 DUMP-UNIT ;

\ The dump holds want exactly n times.
: OUT-COUNT ( str n str -- ) {: want:str n:n label:str :}
   GT-OUT$ want STR:COUNT-SUB n <> if label GE-FAIL then ;

\ Where the dump first holds s, -1 when it does not.
: OUT-AT ( str -- n )
   GT-OUT$ swap STR:FIND-SUB MATCH option none OF -1 ENDOF some OF IDX>N ENDOF ;MATCH ;

\ The dump holds early, and holds late after it.
: OUT-BEFORE ( str str str -- ) {: early:str late:str label:str :}
   early OUT-AT {: a:n :}  late OUT-AT {: b:n :}
   a 0<  a b > or if label GE-FAIL then ;

\ A buffer element access lowers in its caller: the stride's shift, no call.
: CHECK-ELEMENTS ( -- )
   [: s" CODE-DUMP-ARM64-TEST:DUMP-TB@" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" typed element access" GE-EXPECT-OK
   s" lsl" s" typed element stride" GE-EXPECT-OUT-HAS
   s" bl" s" typed element without a call" GE-EXPECT-OUT-LACKS
   [: s" CODE-DUMP-ARM64-TEST:DUMP-DB@" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" movable element access" GE-EXPECT-OK
   s" lsl" s" movable element stride" GE-EXPECT-OUT-HAS
   s" bl" s" movable element without a call" GE-EXPECT-OUT-LACKS ;

\ The zero counts lower in their caller: clz, and rbit then clz, no call.
: CHECK-ZERO-COUNTS ( -- )
   [: s" CODE-DUMP-ARM64-TEST:LZ" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" leading zeros" GE-EXPECT-OK
   s" clz" s" leading zeros in clz" GE-EXPECT-OUT-HAS
   s" bl" s" leading zeros without a call" GE-EXPECT-OUT-LACKS
   [: s" CODE-DUMP-ARM64-TEST:TZ" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" trailing zeros" GE-EXPECT-OK
   s" rbit" s" trailing zeros reverse the bits" GE-EXPECT-OUT-HAS
   s" clz" s" trailing zeros in clz" GE-EXPECT-OUT-HAS
   s" bl" s" trailing zeros without a call" GE-EXPECT-OUT-LACKS ;

\ A copy word ending in a compare no branch takes lowers in its caller, the
\ flag made in place, and so does a word that only mentions it.
: CHECK-FLAG-LEFT ( -- )
   [: s" CODE-DUMP-ARM64-TEST:LESS-AT" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" flag left" GE-EXPECT-OK
   s" bl" s" flag left without a call" GE-EXPECT-OUT-LACKS
   [: s" CODE-DUMP-ARM64-TEST:LESS-ONLY-AT" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" flag left through a mention" GE-EXPECT-OK
   s" bl" s" flag left through a mention without a call" GE-EXPECT-OUT-LACKS ;

\ A copy word whose steps call a word lowers in its caller: its `xor` in place
\ and one call, the inner word's (MAG is marked `keep-call`), none of the copy
\ word.
: CHECK-CALL-STEP ( -- )
   [: s" CODE-DUMP-ARM64-TEST:SUM-MAG-USE" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" call step" GE-EXPECT-OK
   s" eor" s" call step's xor in the caller" GE-EXPECT-OUT-HAS
   s" bl " 1 s" call step makes one call" OUT-COUNT ;

\ A call nothing follows on its path is a tail branch, inside an arm too: an
\ arm ending at `else`, `then` or `exit` makes no call, and a word whose only
\ calls are tail branches makes no frame.
: CHECK-TAIL-BY-PATH ( -- )
   -5 -1 MAG-ARMS 5 T=  -5 1 MAG-ARMS 4 T=
   -5 -1 MAG-EXIT 5 T=  -5 1 MAG-EXIT -4 T=
   [: s" CODE-DUMP-ARM64-TEST:MAG-ARMS" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" tail calls in both arms" GE-EXPECT-OK
   s" bl" s" tail calls in both arms make no call" GE-EXPECT-OUT-LACKS
   s" sp," s" tail calls in both arms make no frame" GE-EXPECT-OUT-LACKS
   [: s" CODE-DUMP-ARM64-TEST:MAG-EXIT" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" tail call before exit" GE-EXPECT-OK
   s" bl" s" tail call before exit makes no call" GE-EXPECT-OUT-LACKS
   s" ret" 1 s" tail call before exit leaves one return" OUT-COUNT ;

\ A case or MATCH none of whose arms ends live is followed by no return: one
\ whose arms all tail-call returns nowhere, and one whose arms all `exit` once
\ per arm.
: CHECK-DEAD-CLOSE ( -- )
   OPTION:NONE MAG-MATCH 42 T=  -5 OPTION:SOME MAG-MATCH 5 T=
   OPTION:NONE OPT-EXIT 42 T=  6 OPTION:SOME OPT-EXIT 7 T=
   11 NUL-CELL !
   NULLABLE:NONE NUL-EXIT 5 T=  NUL-CELL NULLABLE:SOME NUL-EXIT 11 T=
   0 CASE-EXIT 7 T=  1 CASE-EXIT 8 T=  2 CASE-EXIT 9 T=
   [: s" CODE-DUMP-ARM64-TEST:MAG-MATCH" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" MATCH arms tail-call" GE-EXPECT-OK
   s" bl" s" MATCH arms tail-call and make no call" GE-EXPECT-OUT-LACKS
   s" ret" 0 s" MATCH arms tail-call and leave no return" OUT-COUNT
   [: s" CODE-DUMP-ARM64-TEST:OPT-EXIT" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" MATCH arms exit" GE-EXPECT-OK
   s" ret" 2 s" MATCH arms exit, one return each" OUT-COUNT
   [: s" CODE-DUMP-ARM64-TEST:NUL-EXIT" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" niche MATCH arms exit" GE-EXPECT-OK
   s" ret" 2 s" niche MATCH arms exit, one return each" OUT-COUNT
   [: s" CODE-DUMP-ARM64-TEST:CASE-EXIT" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" case arms exit" GE-EXPECT-OK
   s" ret" 3 s" case arms exit, one return each" OUT-COUNT ;

\ A loop whose only call sits in an `if` arm makes its frame in the arm, past
\ the branch around the call, so a turn that skips the call makes none; one
\ that calls on every turn makes its frame once, before the loop.
: CHECK-LOOP-FRAME ( -- )
   -5 CALL-IN-ARM -4 T=  20 CALL-IN-ARM 8 T=  4 CALL-EACH-TURN 4 T=
   [: s" CODE-DUMP-ARM64-TEST:CALL-IN-ARM" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" loop calling in an arm" GE-EXPECT-OK
   s" b." s" stp x29"
   s" loop calling in an arm makes its frame past the branch around the call" OUT-BEFORE
   [: s" CODE-DUMP-ARM64-TEST:CALL-EACH-TURN" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" loop calling each turn" GE-EXPECT-OK
   s" stp x29" s" b."
   s" loop calling each turn makes its frame before the loop" OUT-BEFORE ;

\ Frames: a calling arm makes its own; one comes first where every path calls
\ and a use follows, or each turn calls; a path skipping every call makes none.
: CHECK-ARMS-FRAME ( -- )
   9 CALLS-IN-ARMS 0 T=  52 CALLS-IN-ARMS -1 T=  62 CALLS-IN-ARMS -2 T=
   9 CALLS-IN-ARM-CASE 0 T=  69 CALLS-IN-ARM-CASE -1 T=
   -3 CALLS-IN-IFS -1 T=  7 CALLS-IN-IFS 9 T=
   [: s" CODE-DUMP-ARM64-TEST:CALLS-IN-ARMS" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" loop calling in two arms" GE-EXPECT-OK
   s" stp x29" 2 s" loop calling in two arms makes a frame in each" OUT-COUNT
   [: s" CODE-DUMP-ARM64-TEST:CALLS-IN-ARM-CASE" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" loop calling in an arm and a case" GE-EXPECT-OK
   s" stp x29" 2 s" loop calling in an arm and a case makes a frame in each" OUT-COUNT
   [: s" CODE-DUMP-ARM64-TEST:CALLS-IN-IFS" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" calls in two ifs" GE-EXPECT-OK
   s" b." s" stp x29"
   s" calls in two ifs make no frame before the first branch" OUT-BEFORE
   s" stp x29" 2 s" calls in two ifs make a frame in each" OUT-COUNT
   3 7 HELD-ARM 8 T=  9 7 HELD-ARM 8 T=
   [: s" CODE-DUMP-ARM64-TEST:HELD-ARM" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" held local past an arm's call" GE-EXPECT-OK
   s" b." s" stp x29"
   s" held local past an arm's call makes the frame past the branch around it" OUT-BEFORE
   7 -3 HELD-DEAD -2 T=  7 3 HELD-DEAD 4 T=
   [: s" CODE-DUMP-ARM64-TEST:HELD-DEAD" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" held local read last in an arm" GE-EXPECT-OK
   s" mov x9, x21" 1 s" held local read last in an arm is not put back at the `then`" OUT-COUNT
   7 -3 RES -2 T=  7 3 RES 4 T=
   [: s" CODE-DUMP-ARM64-TEST:RES" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" held local read last past slots stored from it" GE-EXPECT-OK
   s" mov x9, x21" 0 s" held local read last past slots stored from it is not put back at the `then`" OUT-COUNT
   0 ROOM-CELL !  7 ADOPT-LIKE  1 ROOM-TB @ 7 T=  2 ROOM-TB @ 1 T=  3 ROOM-TB @ 0 T=
   2 ROOM-CELL !  9 ADOPT-LIKE  2 ROOM-TB @ 9 T=  3 ROOM-TB @ 1 T=  4 ROOM-TB @ 0 T=
   [: s" CODE-DUMP-ARM64-TEST:ADOPT-LIKE" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" stores through replays calling only in their arms" GE-EXPECT-OK
   s" b." s" stp x29"
   s" stores through replays calling only in their arms make no frame before the first branch" OUT-BEFORE
   s" stp x29" 3 s" stores through replays calling only in their arms make a frame in each arm" OUT-COUNT
   0 ROOM-CELL !  5 SRC-ADOPT  1 ROOM-TB @ 5 T=  2 ROOM-TB @ 1 T=  3 ROOM-TB @ 0 T=
   2 ROOM-CELL !  6 SRC-ADOPT  2 ROOM-TB @ 6 T=  3 ROOM-TB @ 1 T=  4 ROOM-TB @ 0 T=
   [: s" CODE-DUMP-ARM64-TEST:SRC-ADOPT" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" stores through ifs calling only in their arms" GE-EXPECT-OK
   s" b." s" stp x29"
   s" stores through ifs calling only in their arms make no frame before the first branch" OUT-BEFORE
   s" stp x29" 3 s" stores through ifs calling only in their arms make a frame in each arm" OUT-COUNT
   0 ROOM-CELL !  ROOM2-USE 3 T=  2 ROOM-CELL !  ROOM2-USE 5 T=
   [: s" CODE-DUMP-ARM64-TEST:ROOM2-USE" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" two replayed ifs in one mention" GE-EXPECT-OK
   s" b." s" stp x29"
   s" two replayed ifs in one mention make no frame before the first branch" OUT-BEFORE
   s" stp x29" 2 s" two replayed ifs in one mention make a frame in each arm" OUT-COUNT
   0 ROOM-CELL !  3 ROOM-SUM 12 T=  2 ROOM-CELL !  2 ROOM-SUM 7 T=
   [: s" CODE-DUMP-ARM64-TEST:ROOM-SUM" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" loop over a replay calling only in its arm" GE-EXPECT-OK
   s" b." s" stp x29"
   s" loop over a replay calling only in its arm makes no frame before the first branch" OUT-BEFORE
   s" stp x29" 1 s" loop over a replay calling only in its arm makes a frame in its arm" OUT-COUNT
   -3 CALLS-BOTH -2 T=  3 BOTH-SUM 6 T=  0 BOTH-SUM 0 T=
   [: s" CODE-DUMP-ARM64-TEST:BOTH-SUM" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" loop over a replay calling in both arms" GE-EXPECT-OK
   s" stp x29" s" b."
   s" loop over a replay calling in both arms makes its frame before the loop" OUT-BEFORE
   s" stp x29" 1 s" loop over a replay calling in both arms makes one frame" OUT-COUNT
   s" bl " 2
   s" loop over a replay calling in both arms replays both calls" OUT-COUNT
   -3 BOTH-THEN -1 T=  7 BOTH-THEN 10 T=  2 BOTH-THEN 4 T=
   [: s" CODE-DUMP-ARM64-TEST:BOTH-THEN" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" calls in both arms, then in an if" GE-EXPECT-OK
   s" stp x29" s" b."
   s" calls in both arms, then in an if, make the frame before the first branch" OUT-BEFORE
   s" stp x29" 1 s" calls in both arms, then in an if, make one frame" OUT-COUNT ;

\ A copy word that branches and exits early lowers in its caller: its compare
\ and branch in place, no call, each arm answering as its call does.
: CHECK-BRANCH-STEPS ( -- )
   [: s" CODE-DUMP-ARM64-TEST:CLIP-USE" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" branch steps" GE-EXPECT-OK
   s" b.ge" s" branch steps' branch in the caller" GE-EXPECT-OUT-HAS
   s" bl" s" branch steps without a call" GE-EXPECT-OUT-LACKS
   [: s" CODE-DUMP-ARM64-TEST:SKEW-USE" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" branch steps with else" GE-EXPECT-OK
   s" bl" s" branch steps with else without a call" GE-EXPECT-OUT-LACKS
   -3 CLIP-USE 0 <>  4 CLIP-USE 10 <> or
   -3 SKEW-USE 6 <> or  4 SKEW-USE 12 <> or
   if s" branch steps answer as the call" GE-FAIL then ;

\ A copy word whose body is a niche MATCH, either variant's arm first, lowers
\ in its caller with no call, each arm answering as its call does.
: CHECK-NICHE-STEPS ( -- )
   [: s" CODE-DUMP-ARM64-TEST:NUL-OR-USE" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" niche MATCH steps, empty arm first" GE-EXPECT-OK
   s" bl" s" niche MATCH steps, empty arm first, without a call" GE-EXPECT-OUT-LACKS
   [: s" CODE-DUMP-ARM64-TEST:NUL-AT-USE" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" niche MATCH steps, value arm first" GE-EXPECT-OK
   s" bl" s" niche MATCH steps, value arm first, without a call" GE-EXPECT-OUT-LACKS
   11 NUL-CELL !  20 NUL-OTHER !
   NULLABLE:NONE NUL-OR-USE 12 <>  NUL-OTHER NULLABLE:SOME NUL-OR-USE 21 <> or
   NULLABLE:NONE NUL-AT-USE 22 <> or  NUL-OTHER NULLABLE:SOME NUL-AT-USE 40 <> or
   if s" niche MATCH steps answer as the call" GE-FAIL then ;

\ A copy word pushing a string literal, alone or in a niche MATCH's arm, lowers
\ in its caller with no call, and each address reads the literal's bytes.
: CHECK-STRING-STEPS ( -- )
   [: s" CODE-DUMP-ARM64-TEST:NUL-TEXT-USE" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" string steps in a niche MATCH" GE-EXPECT-OK
   s" bl" s" string steps in a niche MATCH without a call" GE-EXPECT-OUT-LACKS
   [: s" CODE-DUMP-ARM64-TEST:AB-USE" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" string steps" GE-EXPECT-OK
   s" bl" s" string steps without a call" GE-EXPECT-OUT-LACKS
   [: s" CODE-DUMP-ARM64-TEST:AB-C-USE" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" counted string steps" GE-EXPECT-OK
   s" bl" s" counted string steps without a call" GE-EXPECT-OUT-LACKS
   NULLABLE:NONE NUL-TEXT-USE {: e:^ c:u8 :}
   s" ab" STR:DATA {: ab:^ :}
   ab NULLABLE:SOME NUL-TEXT-USE {: a:^ d:u8 :}
   AB-USE {: b0:u8 b1:u8 :}
   AB-C-USE {: cn:u8 ca:u8 :}
   e PTR>N 0=  c s" " STR:DATA c@ <> or
   a ab <> or  d [char] a <> or
   b0 [char] a <> or  b1 [char] b <> or
   cn 2 <> or  ca [char] a <> or
   if s" string steps answer as the call" GE-FAIL then ;

\ A word marked `keep-call` that would be a copy word, straight-line, ending in
\ a compare or holding a call, is called at its mention: one call, none of its
\ steps in the caller.
: CHECK-KEEP-CALL ( -- )
   [: s" CODE-DUMP-ARM64-TEST:KEPT-USE" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" kept straight-line word" GE-EXPECT-OK
   s" bl " 1 s" kept straight-line word is called" OUT-COUNT
   [: s" CODE-DUMP-ARM64-TEST:KEPT-LESS-AT" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" kept compare" GE-EXPECT-OK
   s" bl " 1 s" kept compare is called" OUT-COUNT
   [: s" CODE-DUMP-ARM64-TEST:KEPT-MAG-USE" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" kept word holding a call" GE-EXPECT-OK
   s" bl " 1 s" kept word holding a call is called" OUT-COUNT
   s" eor" s" kept word's xor not in the caller" GE-EXPECT-OUT-LACKS ;

\ A local bound into a home after a call is read from the register it was moved
\ from: KEPT's argument takes it there, with no move back out of x21.
: CHECK-PASS-HOME ( -- )
   4 PASS-HOME 31 <> if s" homed local passed to a call answers as before" GE-FAIL then
   [: s" CODE-DUMP-ARM64-TEST:PASS-HOME" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" homed local passed to a call" GE-EXPECT-OK
   s" mov x21, x9" s" homed local is moved into its home" GE-EXPECT-OUT-HAS
   s" mov x9, x21" s" homed local is passed from its vreg" GE-EXPECT-OUT-LACKS ;

\ x binds into x21 from x10 with the frame made, z stays HELD in x10 with none;
\ the `else` ends x's frame and drops its copy, so the xor after `then` takes x10.
: CHECK-JOIN-HOME ( -- )
   2 -1 JOIN-HOME 12 <> if s" homed local's first arm answers as before" GE-FAIL then
   -2 -1 JOIN-HOME -3 <> if s" homed local's first arm exits as before" GE-FAIL then
   4 0 JOIN-HOME 12 <> if s" homed local's second arm answers as before" GE-FAIL then
   -5 1 JOIN-HOME -15 <> if s" homed local's second arm exits as before" GE-FAIL then
   [: s" CODE-DUMP-ARM64-TEST:JOIN-HOME" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" homed local in both arms" GE-EXPECT-OK
   s" eor x10, x9, #0x7" s" no copy's fact passes the join that ends the frame" GE-EXPECT-OUT-HAS ;

\ x's bind into x21 leaves x9 holding y's cell, so y's read takes x9 and y's
\ slot is never stored or reloaded.
: CHECK-HOME-COPY ( -- )
   5 HOME-COPY 25 <> if s" homed local bound from another local answers as before" GE-FAIL then
   [: s" CODE-DUMP-ARM64-TEST:HOME-COPY" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" homed local bound from another local" GE-EXPECT-OK
   s" str x9, [sp" s" the other local is not stored to a slot" GE-EXPECT-OUT-LACKS ;

\ The atomics lower in their caller, as the kernel's bodies: no call.
: CHECK-ATOMICS ( -- )
   [: s" CODE-DUMP-ARM64-TEST:ATOMICS" DUMP-BODY ;]
      GE-CAPTURE-ACTION
   s" atomics" GE-EXPECT-OK
   s" ldar x" s" atomic@ in ldar" GE-EXPECT-OUT-HAS
   s" stlr x" s" atomic! in stlr" GE-EXPECT-OUT-HAS
   s" ldar w" s" atomic-u32@ in ldar w" GE-EXPECT-OUT-HAS
   s" stlr w" s" atomic-u32! in stlr w" GE-EXPECT-OUT-HAS
   s" ldaddal" s" atomic-add in ldaddal" GE-EXPECT-OUT-HAS
   s" casal" s" atomic-cas in casal" GE-EXPECT-OUT-HAS
   s" dmb ish" s" fence in dmb ish" GE-EXPECT-OUT-HAS
   s" bl" s" atomics without a call" GE-EXPECT-OUT-LACKS ;

\ Whether line is an `fmov` between the register files, an x register on one
\ side; a move between d registers, of an immediate or of xzr (how 0.0 is
\ built) crosses nothing.
: CROSSING? ( str -- bool ) {: line:str :}
   line s" fmov" STR:COUNT-SUB 0<>
   line s" fmov x" STR:COUNT-SUB 0<>  line s" , x" STR:COUNT-SUB 0<>  or  and
   line s" xzr" STR:COUNT-SUB 0=  and ;

\ The dump's crossing `fmov`s (CROSSING?) on its lines after line first, from 0.
: CROSSINGS-AFTER ( n -- n ) {: first:n :}
   GT-OUT$ {: out:str :}
   0 0 0 begin out 10 rot STR:SPLIT-NEXT while
      {: c:n n:n line:str at:n :}
      n first >  line CROSSING? and if c 1+ else c then  n 1+  at
   repeat 2drop drop ;

\ The dump's crossing `fmov`s.
: CROSSINGS ( -- n ) -1 CROSSINGS-AFTER ;

\ The body of the word named s moves cells between the register files n times:
\ n crossing `fmov`s.
: PASS-MOVES ( str n str -- ) {: s:str n:n what:str :}
   [: s DUMP-BODY ;] GE-CAPTURE-ACTION
   what GE-EXPECT-OK
   CROSSINGS n <> if what GE-FAIL then ;

\ Float cells pass and come back in d registers, where float locals bind,
\ replayed and generic ones at `r` too, and those filled from memory are loaded
\ there; generic locals at `n` and at `r` that only move stay where they came:
\ nothing crosses the register files.
: CHECK-FLOAT-BIND ( -- )
   s" CODE-DUMP-ARM64-TEST:F3" 0 s" float locals" PASS-MOVES
   s" CODE-DUMP-ARM64-TEST:F3-CALL" 0 s" replayed float locals" PASS-MOVES
   s" CODE-DUMP-ARM64-TEST:F9" 0 s" float locals filled from memory" PASS-MOVES
   s" ldr d" s" float locals filled from memory in d" GE-EXPECT-OUT-HAS
   s" ldur x" s" float locals filled from memory not in x" GE-EXPECT-OUT-LACKS
   s" CODE-DUMP-ARM64-TEST:G3-USE" 0 s" generic float locals" PASS-MOVES
   s" CODE-DUMP-ARM64-TEST:G3B-USE" 0 s" twice generic float locals" PASS-MOVES
   s" CODE-DUMP-ARM64-TEST:W-N" 0 s" generic local at n" PASS-MOVES
   s" CODE-DUMP-ARM64-TEST:W-R" 0 s" generic local at r" PASS-MOVES ;

\ The body of the word named s keeps no frame and copies one register, its
\ result into x9.
: IN-PLACE ( str str -- ) {: s:str what:str :}
   [: s DUMP-BODY ;] GE-CAPTURE-ACTION
   what GE-EXPECT-OK
   s" sp," what GE-EXPECT-OUT-LACKS
   s"  mov x" 1 what OUT-COUNT
   s" mov x9, " what GE-EXPECT-OUT-HAS ;

\ A local read again after `local other +` keeps its register: the sum goes
\ over the other operand, replayed too.
: CHECK-READ-AGAIN ( -- )
   s" CODE-DUMP-ARM64-TEST:ADVANCE" s" local read again" IN-PLACE
   s" CODE-DUMP-ARM64-TEST:ADVANCE-CALL" s" replayed local read again"
   IN-PLACE
   s" add x" s" replayed local read again, copied in" GE-EXPECT-OUT-HAS ;

\ The body of the word named s loads a d register and moves nothing: the float
\ it takes and the one it gives back are in d registers.
: FLOAT-LOAD ( str str -- ) {: s:str what:str :}
   [: s DUMP-BODY ;] GE-CAPTURE-ACTION
   what GE-EXPECT-OK
   s" ldr d" what GE-EXPECT-OUT-HAS
   s" fmov" 0 what OUT-COUNT ;

\ A replayed `@` through `^r` loads into a float register, and so does a
\ generic word's `@` at `r`, through a second generic word too.
: CHECK-FLOAT-FETCH ( -- )
   s" CODE-DUMP-ARM64-TEST:FETCH-ADD-CALL" s" replayed float fetch" FLOAT-LOAD
   s" CODE-DUMP-ARM64-TEST:GET-USE" s" generic float fetch" FLOAT-LOAD
   s" CODE-DUMP-ARM64-TEST:GET2-USE" s" twice generic float fetch" FLOAT-LOAD ;

\ A float local a loop that calls nothing reads stays in its d register: no
\ `ldr d` reloads it each turn, in a `begin` loop and in a `do` loop.
: CHECK-FLOAT-HEAD ( -- )
   1.5 4 SUM-SQ-BEGIN 9.0 f=  1.5 4 SUM-SQ-DO 9.0 f=  and 0= if
      s" float local read in a loop answers as before" GE-FAIL
   then
   [: s" CODE-DUMP-ARM64-TEST:SUM-SQ-BEGIN" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" float local in a begin loop" GE-EXPECT-OK
   s" ldr d" 0 s" float local in a begin loop stays in d" OUT-COUNT
   [: s" CODE-DUMP-ARM64-TEST:SUM-SQ-DO" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" float local in a do loop" GE-EXPECT-OK
   s" ldr d" 0 s" float local in a do loop stays in d" OUT-COUNT ;

\ A float local bound from an x register that a call-free loop reads moves to
\ d once, before the loop: a crossing for each such move.
: CHECK-FLOAT-ARG ( -- )
   1.5 R>BITS {: b:n :}
   b 4 SUM-ARG-BEGIN 6.0 f=  b 4 SUM-ARG-DO 6.0 f=  and 0= if
      s" passed float local read in a loop answers as before" GE-FAIL
   then
   s" CODE-DUMP-ARM64-TEST:SUM-ARG-BEGIN" 1
   s" passed float local in a begin loop moves once" PASS-MOVES
   s" CODE-DUMP-ARM64-TEST:SUM-ARG-DO" 1
   s" passed float local in a do loop moves once" PASS-MOVES
   b 4 SUM-LOW 6.0 f=  b 2.5 R>BITS 3.0 R>BITS 3 SUM-THREE 21.0 f=  and 0= if
      s" passed float locals read below the top answer as before" GE-FAIL
   then
   s" CODE-DUMP-ARM64-TEST:SUM-LOW" 1
   s" passed float local read as the lower operand moves once" PASS-MOVES
   s" CODE-DUMP-ARM64-TEST:SUM-THREE" 3
   s" three passed float locals in a loop move once each" PASS-MOVES ;

\ A float local bound from an x register that a call-free loop reads only through
\ a cast to an integer stays there, while one a float operation above that read
\ takes moves to d once.
: CHECK-FLOAT-BITS ( -- )
   1.5 R>BITS {: b:n :}  2.0 R>BITS {: x:n :}
   b 3 * {: want:n :}
   b 3 SUM-BITS want =  b 3 SUM-BITS-DO want =  and 0= if
      s" float local read as bits in a loop answers as before" GE-FAIL
   then
   s" CODE-DUMP-ARM64-TEST:SUM-BITS" 0
   s" float local read as bits in a ?do loop stays in x" PASS-MOVES
   s" CODE-DUMP-ARM64-TEST:SUM-BITS-DO" 0
   s" float local read as bits in a do loop stays in x" PASS-MOVES
   b x 3 SUM-MIXED  b 2 + 3 *  <> if
      s" float local read as bits below f>s answers as before" GE-FAIL
   then
   s" CODE-DUMP-ARM64-TEST:SUM-MIXED" 1
   s" only the float local f>s takes moves to d" PASS-MOVES
   b x 3 SUM-SWAPPED  b 2 + 3 *  <> if
      s" float local swapped below f>s answers as before" GE-FAIL
   then
   s" CODE-DUMP-ARM64-TEST:SUM-SWAPPED" 1
   s" a float local swapped past f>s stays in x" PASS-MOVES
   b s" ab" 3 SUM-PAST-STR  1.5 f>s 2 * 3 *  <> if
      s" float local swapped past a str answers as before" GE-FAIL
   then
   s" CODE-DUMP-ARM64-TEST:SUM-PAST-STR" 1
   s" a float local swapped past a str into f>s moves to d once" PASS-MOVES ;

\ The dump's crossing `fmov`s (CROSSINGS) after its first `b.ge`, a `?do`
\ loop's entry test.
: LOOP-CROSSINGS ( -- n )
   GT-OUT$ {: out:str :}
   0 false 0 begin out 10 rot STR:SPLIT-NEXT while
      {: n:n in:bool line:str at:n :}
      line s" fmov" STR:COUNT-SUB 0<>
      line s" fmov x" STR:COUNT-SUB 0<>  line s" , x" STR:COUNT-SUB 0<>  or  and
      line s" xzr" STR:COUNT-SUB 0=  and  in and
      if n 1+ else n then
      in  line s" b.ge" STR:COUNT-SUB 0<>  or
      at
   repeat 2drop drop ;

\ A float local in a d register that a call-free loop reads only as integer
\ bits moves to an x register once, before the loop: no turn moves it.
: IN-X-BEFORE ( str str -- ) {: s:str what:str :}
   [: s DUMP-BODY ;] GE-CAPTURE-ACTION
   what GE-EXPECT-OK
   s" fmov x" what GE-EXPECT-OUT-HAS
   LOOP-CROSSINGS 0<> if what GE-FAIL then ;

: CHECK-FLOAT-BITS-IN-D ( -- )
   1.5 R>BITS {: b:n :}
   1.5 3 SUM-BITS-IN-D  b 3 *  <>
   1.5 2.0 3 SUM-MIXED-IN-D  b 2 + 3 *  <>  or if
      s" float local in d read as bits answers as before" GE-FAIL
   then
   s" CODE-DUMP-ARM64-TEST:SUM-BITS-IN-D"
   s" float local in d read as bits moves to x before the loop" IN-X-BEFORE
   s" CODE-DUMP-ARM64-TEST:SUM-MIXED-IN-D"
   s" float local in d read as bits beside f>s moves to x before the loop"
   IN-X-BEFORE ;

\ The number of the dump's first line that holds s, from 0, else -1.
: LINE-OF ( str -- n ) {: s:str :}
   GT-OUT$ {: out:str :}
   0 0 begin out 10 rot STR:SPLIT-NEXT while
      {: n:n line:str at:n :}
      line s STR:COUNT-SUB 0<> if n exit then
      n 1+ at
   repeat 2drop drop -1 ;

\ A division by a literal lowers inline, so a loop holding only it calls
\ nothing: the frame is made once, after the loop, for the call there.
: CHECK-LIT-DIVISOR ( -- )
   7 HALVES 3 T=  -4 HALVES -2 T=
   [: s" CODE-DUMP-ARM64-TEST:HALVES" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" literal divisor in a loop" GE-EXPECT-OK
   s" stp x29" 1 s" literal divisor in a loop makes the frame once" OUT-COUNT
   s" asr" LINE-OF  s" stp x29" LINE-OF  >= if
      s" literal divisor in a loop makes the frame after the loop" GE-FAIL
   then ;

\ The dump's lines that hold op and load from the frame.
: FRAME-LOADS ( str -- n ) {: op:str :}
   GT-OUT$ {: out:str :}
   0 0 begin out 10 rot STR:SPLIT-NEXT while
      {: n:n line:str at:n :}
      line op STR:COUNT-SUB 0<>  line s" [sp" STR:COUNT-SUB 0<>  and
      if n 1+ else n then  at
   repeat 2drop ;

\ A float local passed in a d register that an inner call-free loop reads, in
\ an outer loop that calls, is loaded into d once, at the inner loop's entry:
\ no load of it into x and no crossing.
: CHECK-FLOAT-INNER ( -- )
   1.5 3 SUM-INNER 13.5 f= 0= if
      s" float local read in an inner loop answers as before" GE-FAIL
   then
   s" CODE-DUMP-ARM64-TEST:SUM-INNER" 0
   s" float local in an inner loop does not cross" PASS-MOVES
   s" ldr d" FRAME-LOADS 1 <> if
      s" float local in an inner loop loads into d once" GE-FAIL
   then
   s" ldr x" FRAME-LOADS 0<> if
      s" float local in an inner loop is not loaded into x" GE-FAIL
   then ;

\ A reading quotation's captured float local that its call-free loop adds is
\ loaded into d once, at the loop's entry, through the record: no load of it
\ in the loop and no crossing.
: CHECK-FLOAT-CAPTURED ( -- )
   1.5 4 SUM-CAPTURED 6.0 f= 0= if
      s" captured float local read in a loop answers as before" GE-FAIL
   then
   [: s" CODE-DUMP-ARM64-TEST:SUM-CAPTURED" 2 DUMP-UNIT ;] GE-CAPTURE-ACTION
   s" captured float local in a loop" GE-EXPECT-OK
   s" ldr d" 1 s" captured float local in a loop loads into d once" OUT-COUNT
   CROSSINGS 0<> if s" captured float local in a loop does not cross" GE-FAIL then ;

\ ADAPT's six arguments and the three locals read after its call are each
\ stored once: DIFFS's replay reads its locals from the arguments' slots
\ instead of storing them again, as in ORIENT-ADAPT (src/lib/predicates.f).
: CHECK-REPLAY-BORROWS ( -- )
   1.0 2.0 3.0 4.0 5.0 6.0 ADAPT 10.0 f= 0= if
      s" replay of locals read again answers as before" GE-FAIL
   then
   [: s" CODE-DUMP-ARM64-TEST:ADAPT" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" replay of locals read again" GE-EXPECT-OK
   s" str " 9 s" each argument and local stored once" OUT-COUNT ;

\ LERP-CELLS holds 1.0 to 8.0.
: LERP-FILL ( -- ) 8 0 ?do  i 1+ s>f  i LERP-CELLS !  loop ;

\ LERP's float locals, which the call-free loop's replayed TOWARD binds to its
\ own float locals, move to d once, before the loop: its body loads no slot
\ and crosses only to build the literal 0.5.
: CHECK-FLOAT-REPLAYED ( -- )
   LERP-FILL  0 LERP-CELLS  4 LERP-CELLS  0.25 0.75 LERP
   0 LERP-CELLS @ 2.0 f=  3 LERP-CELLS @ 5.0 f=  and 0= if
      s" float locals a replay binds in a loop answer as before" GE-FAIL
   then
   LERP-FILL  0 LERP-CELLS  4 LERP-CELLS  0.75 0.25 LERP
   0 LERP-CELLS @ 4.0 f=  3 LERP-CELLS @ 7.0 f=  and 0= if
      s" float locals a replay binds in a loop answer as before past 1/2" GE-FAIL
   then
   [: s" CODE-DUMP-ARM64-TEST:LERP" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" float locals a replay binds in a loop" GE-EXPECT-OK
   s" ldr" FRAME-LOADS 0<> if
      s" float locals a replay binds in a loop load no slot" GE-FAIL
   then
   s" b.ge" LINE-OF CROSSINGS-AFTER 1 > if
      s" float locals a replay binds in a loop do not cross in the loop" GE-FAIL
   then ;

\ A kernel record lies in the engine's text, below the code area.
: KERNEL-REC? ( ^n -- bool ) {: rec:^ :}
   rec XREF-RETIRED? if false exit then
   rec XREF-WORDLIST BOOT:NAMESPACE-WL = if false exit then
   rec XREF-CODE-BYTES 0 > rec XREF-START CODE:START < and ;

: REC-BYTES ( ^n -- str ) {: rec:^ :}
   rec XREF-START rec XREF-CODE-BYTES CODE-BYTES:AT ;

\ One line per word: the dump's text for each word of rec, in order.
: WALK-REC ( ^n -- ) {: rec:^ :}
   rec REC-BYTES {: s:str :}
   0 begin dup s STR:LEN < while
      {: off:n :}
      s STR:DATA off + s STR:LEN off - >str rec XREF-START off + DUMP-DECODE:STEP cr
      off +
   repeat drop ;

: WALK-ALL ( -- )
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec KERNEL-REC? if rec WALK-REC then
   loop ;

\ The offset in the captured walk of the next word's line.
variable LINE-AT

: NEXT-LINE ( -- str )
   GT-OUT$ {: out:str :}
   out LINE-AT @ T-LINE-END {: end:n :}
   out STR:DATA LINE-AT @ + end LINE-AT @ - >str
   end 1+ LINE-AT ! ;

\ The offset of rec's first word whose text has '?', else -1. Every arm64
\ word is 4 bytes, the walk's step for each.
: UNKNOWN-AT ( ^n -- n ) {: rec:^ :}
   rec REC-BYTES STR:LEN {: len:n :}
   0 begin dup len < while
      NEXT-LINE s" ?" STR:CONTAINS? if exit then
      4 +
   repeat drop -1 ;

\ The record's name, the word's offset and its 4 bytes.
: UNKNOWN$ ( ^n n -- str ) {: rec:^ off:n :}
   rec REC-BYTES {: s:str :}
   SB-RESET rec XREF-NAME$ SB-APPEND s"  +" SB-APPEND
   off FMT:INT$ SB-APPEND s" : " SB-APPEND
   4 0 ?do s STR:DATA off + i + c@ 2 FMT:HEX-WIDTH$ SB-APPEND loop
   SB$ ;

\ The first kernel record word the dump prints as '?', empty when none does.
: FIRST-UNKNOWN ( -- str )
   0 LINE-AT !
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec KERNEL-REC? if
         rec UNKNOWN-AT {: off:n :}
         off 0< 0= if rec off UNKNOWN$ unloop exit then
      then
   loop
   s" " ;

: CHECK-RECORDS ( -- )
   [: WALK-ALL ;] GE-CAPTURE-ACTION
   s" kernel record walk" GE-EXPECT-OK
   FIRST-UNKNOWN s" " T$= ;

public
: RUN ( -- )
   T-RESET
   s" code-dump-arm64" GT-START
   CHECK-ELEMENTS
   CHECK-ZERO-COUNTS
   CHECK-ATOMICS
   CHECK-FLAG-LEFT
   CHECK-CALL-STEP
   CHECK-TAIL-BY-PATH
   CHECK-DEAD-CLOSE
   CHECK-LOOP-FRAME
   CHECK-ARMS-FRAME
   CHECK-BRANCH-STEPS
   CHECK-NICHE-STEPS
   CHECK-STRING-STEPS
   CHECK-KEEP-CALL
   CHECK-LIT-DIVISOR
   CHECK-PASS-HOME
   CHECK-JOIN-HOME
   CHECK-HOME-COPY
   CHECK-FLOAT-BIND
   CHECK-READ-AGAIN
   CHECK-FLOAT-FETCH
   CHECK-FLOAT-HEAD
   CHECK-FLOAT-ARG
   CHECK-FLOAT-BITS
   CHECK-FLOAT-BITS-IN-D
   CHECK-FLOAT-INNER
   CHECK-FLOAT-CAPTURED
   CHECK-REPLAY-BORROWS
   CHECK-FLOAT-REPLAYED
   CHECK-RECORDS
   GT-CLEANUP
   T-REPORT ;
;package

CODE-DUMP-ARM64-TEST:RUN
