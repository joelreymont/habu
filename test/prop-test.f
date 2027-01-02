\ prop-test.f - property-based checker soundness in Habu. PROP:CHECK draws typed
\ definitions, if/else arms, loops, `leave` and `exit` among their words, with a
\ model of each one's stack depth, and the checker must certify a definition
\ exactly when the model has every merge, loop back edge, `leave` and `exit` at
\ one depth and the declared outputs at the end's. A certified definition runs
\ in process (`evaluate`) to its declared depth, its body certifies under the
\ generic ( n -- n ) signature too (n subsumes i64), and two certified bodies
\ compose: `: Z X Y ;` certifies ( x -- z ) and runs to it.
\
\ The model: an if's arm that reaches `then` leaves the depth the if started
\ with; an if's two arms that reach `then` leave one depth; a loop's body and
\ every `leave` in it leave the depth the loop started with; every `exit`
\ leaves the declared outputs. An arm ending in `leave` or `exit` is dead and
\ joins nothing. At most one arm of an if is dead, so the path after `then` is
\ live.
\
\ Primitive semantic cases compile typed candidates through the production
\ checker, execute the real operations on valid operands, and compare runtime
\ output depth while preserving a guard below the declared inputs.
\
\ PROP:CHECK's report, read from a subject that runs a property afresh, names
\ the failure the first failing case met, and how the reduced case's replay
\ ended when the property's own state made it end otherwise.
\ Run: bin/hb --load test/prop-test.f

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/adt/option.f
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/test/eval.f
require src/lib/test/subject.f
require src/lib/property.f
require src/lib/time.f

package PROP-TEST
private

variable VERD                     \ CHK's last verdict: -1 certified, 0 rejected

variable BASE  variable MC
\ Drains an arbitrary residual row while preserving its measured depth.
TRUSTED: CLEAR-MEAS  ( R n -- n )
   dup MC !  begin MC @ 0 > while  swap drop  MC @ 1- MC !  repeat ;

$4D3C2B1A constant CANARY

: VERIFY ( n n -- n ) {: guard:n measured:n :}
   guard CANARY = if measured else -1 then ;

2000 constant CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config

512 constant BBUF-CAP
1024 constant PBUF-CAP
create BBUF BBUF-CAP allot   variable BLEN     \ the body
create PBUF PBUF-CAP allot  variable PBUF-U   \ the full def / the runner
create CBUF PBUF-CAP allot  variable CBUF-U   \ the composition's three defs
\ A body stops drawing words at this length; the constructs open then close
\ within BBUF-CAP.
200 constant BODY-BUDGET
2 constant MOST-NEST
: PROP-B+  ( str -- ) {: s:str :}
   BLEN @ s STR:LEN + BBUF-CAP > if E-STR-CAPACITY throw then
   s STR:DATA BBUF BLEN @ + s STR:LEN BYTE-COPY
   BLEN @ s STR:LEN + BLEN ! ;
: P+  ( str -- ) {: s:str :}
   PBUF-U @ s STR:LEN + PBUF-CAP > if E-STR-CAPACITY throw then
   s STR:DATA PBUF PBUF-U @ + s STR:LEN BYTE-COPY
   PBUF-U @ s STR:LEN + PBUF-U ! ;
: C+  ( str -- ) {: s:str :}
   CBUF-U @ s STR:LEN + PBUF-CAP > if E-STR-CAPACITY throw then
   s STR:DATA CBUF CBUF-U @ + s STR:LEN BYTE-COPY
   CBUF-U @ s STR:LEN + CBUF-U ! ;
: BD  ( n -- ) {: digit:n :}
   digit 48 + >U8 BBUF BLEN @ + c!
   BLEN @ 1+ BLEN ! ;
variable TFLAG                             \ sig element type: 0 = i64 (concrete), 1 = n (generic)
: PTY  ( n -- ) {: count:n :}
   0 begin dup count < while
      TFLAG @ if s" n " else s" i64 " then P+
      1+
   repeat drop ;
: PC   ( n -- ) {: c:n :}
   c >U8 PBUF PBUF-U @ + c!
   PBUF-U @ 1+ PBUF-U ! ;
: PBUF$ ( -- str )  PBUF PBUF-U @ >str ;

variable DEP  variable NIN  variable DOUT  variable K
variable LOCN                              \ fresh mid-body local name counter (z0, z1, ...)
TYPED-VARIABLE LOC? bool                   \ inputs bound as locals a/b/c at the body top?
TYPED-VARIABLE VALID bool                  \ the model's merges, leaves and exits so far agree
variable EXD                               \ the depth every exit leaves, or -1 before one
: BLET  ( n -- ) {: idx:n :}
   idx 97 + >U8 BBUF BLEN @ + c!
   BLEN @ 1+ BLEN !
   s"  " PROP-B+ ;
\ Emit a mid-body local round-trip `{: zN :} zN` (net-0, needs DEP>=1).
: STEP-LOCAL  ( -- )
   s" {: z" PROP-B+  LOCN @ BD  s"  :} z" PROP-B+  LOCN @ BD  s"  " PROP-B+
   LOCN @ 1+ LOCN ! ;
\ Numeric primitives return n. Keep the generated i64 body explicit at each
\ such boundary, including paths that leave or feed a loop back edge.
\ One stack op the depth allows; DEP follows it.
: STEP-OP  ( -- )
   DEP @ 2 >= IF 15 PROP:RND% ELSE  DEP @ 1 >= IF 6 PROP:RND% ELSE 0 THEN  THEN  K !
   K @ 0 = IF
      LOC? @ IF NIN @ PROP:RND% BLET ELSE 10 PROP:RND% BD s"  >I64 " PROP-B+ THEN
      DEP @ 1+ DEP !  exit THEN
   K @ 1 = IF s" 1+ >I64 " PROP-B+      exit THEN
   K @ 2 = IF s" 1- >I64 " PROP-B+      exit THEN
   K @ 3 = IF s" negate >I64 " PROP-B+  exit THEN
   K @ 4 = IF s" dup " PROP-B+   DEP @ 1+ DEP !  exit THEN
   K @ 5 = IF s" drop " PROP-B+  DEP @ 1- DEP !  exit THEN
   K @ 6 = IF s" + >I64 " PROP-B+     DEP @ 1- DEP !  exit THEN
   K @ 7 = IF s" over " PROP-B+  DEP @ 1+ DEP !  exit THEN
   K @ 8 = IF s" nip " PROP-B+   DEP @ 1- DEP !  exit THEN
   K @ 9 = IF s" swap " PROP-B+  exit THEN
   K @ 10 = IF s" - >I64 " PROP-B+    DEP @ 1- DEP !  exit THEN
   K @ 11 = IF s" * >I64 " PROP-B+    DEP @ 1- DEP !  exit THEN
   K @ 12 = IF s" and >I64 " PROP-B+  DEP @ 1- DEP !  exit THEN
   K @ 13 = IF s" or >I64 " PROP-B+   DEP @ 1- DEP !  exit THEN
             s" xor >I64 " PROP-B+    DEP @ 1- DEP ! ;
\ One net-0 word group the depth allows.
: STEP-NET0  ( -- )
   DEP @ 1 >= IF 6 ELSE 2 THEN PROP:RND% K !
   K @ 0 = IF S\" s\" x\" drop " PROP-B+ exit THEN
   K @ 1 = IF s" [: ;] execute " PROP-B+ exit THEN
   K @ 2 = IF s" >r r> " PROP-B+ exit THEN
   K @ 3 = IF s" >r r@ drop r> " PROP-B+ exit THEN
   K @ 4 = IF s" [: 1+ >I64 ;] execute " PROP-B+ exit THEN
   STEP-LOCAL ;

: SAME-DEPTH ( n -- ) {: d:n :}
   DEP @ d <> if false VALID ! then ;
\ Ends an arm dead at random: `leave` inside a loop starting at depth loop-d,
\ `exit` outside any loop (loop-d -1). True when it did.
: DEAD-END ( n -- bool ) {: loop-d:n :}
   4 PROP:RND% 3 <> if false exit then
   loop-d 0< if
      EXD @ 0< if DEP @ EXD ! else EXD @ SAME-DEPTH then
      s" exit " PROP-B+
   else
      loop-d SAME-DEPTH
      s" leave " PROP-B+
   then true ;

: LOOP-OPEN ( -- n )
   s" 3 0 ?do " PROP-B+  DEP @ ;
: LOOP-CLOSE ( n -- ) {: d0:n :}
   d0 DEAD-END 0= if d0 SAME-DEPTH then
   d0 DEP !  s" loop " PROP-B+ ;
: IF-OPEN ( -- n )
   s" dup 0< if " PROP-B+  DEP @ ;
: IF-CLOSE ( n n -- ) {: loop-d:n d0:n :}
   loop-d DEAD-END if d0 DEP ! else d0 SAME-DEPTH then
   s" then " PROP-B+ ;
\ Ends an if-else's first arm and opens its second; leaves whether the first
\ arm ended dead and the depth it ended at.
: ELSE-OPEN ( n n -- bool n ) {: loop-d:n d0:n :}
   loop-d DEAD-END  DEP @  d0 DEP !
   s" else " PROP-B+ ;
: ELSE-CLOSE ( n bool n -- ) {: loop-d:n if-dead:bool d1:n :}
   if-dead 0= if loop-d DEAD-END if d1 DEP ! else d1 SAME-DEPTH then then
   s" then " PROP-B+ ;
\ An if dups the top, so at depth 0 an if or if-else draws a stack op.
: ITEM-KIND ( n -- n ) {: level:n :}
   level MOST-NEST < IF 8 ELSE 5 THEN PROP:RND% {: k:n :}
   k 5 = k 6 = or  DEP @ 0= and IF 0 ELSE k THEN ;
\ Appends words at nesting level n, inside a loop starting at depth n (-1
\ outside any loop).
: GEN-SEQ ( n n -- ) {: level:n loop-d:n :}
   begin
      BLEN @ BODY-BUDGET < if 4 PROP:MORE? else false then
   while
      level ITEM-KIND case
         4 of STEP-NET0 endof
         5 of IF-OPEN {: d0:n :}
            level 1+ loop-d RECURSE  loop-d d0 IF-CLOSE endof
         6 of IF-OPEN {: d0:n :}
            level 1+ loop-d RECURSE  loop-d d0 ELSE-OPEN {: if-dead:bool d1:n :}
            level 1+ loop-d RECURSE  loop-d if-dead d1 ELSE-CLOSE endof
         7 of LOOP-OPEN {: d0:n :}
            level 1+ d0 RECURSE  d0 LOOP-CLOSE endof
         STEP-OP
      endcase
   repeat ;

: GEN-BODY  ( n bool -- ) {: in-count:n locals:bool :}  \ fill BBUF with a body, set NIN and the model's DEP
   in-count 0 > locals and LOC? !
   in-count NIN !  0 BLEN !  0 LOCN !  true VALID !  -1 EXD !
   LOC? @ IF
      s" {: " PROP-B+  NIN @ 0 ?do i BLET loop  s" :} " PROP-B+  0 DEP !
   ELSE NIN @ DEP ! THEN
   0 -1 GEN-SEQ ;
\ Whether the model has the body certify with n outputs declared.
: CERTIFIES? ( n -- bool ) {: out:n :}
   VALID @  DEP @ out = and  EXD @ 0< EXD @ out = or and ;
: HEAD  ( n n n -- ) {: name-ch:n in-arity:n out-arity:n :}
   0 PBUF-U !  s" : " P+  name-ch PC  s"  ( " P+  in-arity PTY  s" -- " P+  out-arity PTY  s" ) " P+ ;
\ The n check replays the same generated instructions without the i64
\ boundary conversions. In particular its entry and back edges stay n.
: NATIVE-BODY+ ( str -- )
   begin
      dup s" >I64 " STR:FIND-SUB MATCH option
         none OF P+ exit ENDOF
         some OF IDX>N ENDOF
      ;MATCH
      {: s:str at:n :}
      s 0 at STR:SLICE P+
      at s" >I64 " STR:LEN + {: next:n :}
      s next s STR:LEN next - STR:SLICE
   again ;

: BODY+  ( -- )
   BBUF BLEN @ >str
   TFLAG @ if NATIVE-BODY+ else P+ then
   s" ; " P+ ;
\ PBUF := ": G ( i64*NIN -- i64*DOUT ) <body> ;"; in three cases of ten DOUT is
\ one above or below the body's depth, never below zero.
: GEN  ( -- )
   0 TFLAG !
   4 PROP:RND%  3 PROP:RND% 2 = GEN-BODY
   DEP @ DOUT !
   10 PROP:RND% 7 >= IF
      2 PROP:RND% 0<> IF DOUT @ 1+ ELSE DOUT @ 1- 0 max THEN  DOUT !  THEN
   71 NIN @ DOUT @ HEAD  BODY+ ;           \ 71 = 'G'

variable LAST-MEAS  variable LAST-TRAP
TYPED-VARIABLE HELD [ -- renders ]
1001 constant UNDO-RC

public

\ Public only so TRIAL's closed text can reach it.
: RUN-HELD ( -- )
   HELD @ execute  UNDO-RC throw ;

private

\ The body runs in a closed text that always throws, so the engine forgets
\ every word the body defined.
: TRIAL ( [ -- renders ] -- )
   HELD !
   [: s" PROP-TEST:RUN-HELD" evaluate-closed ;] catch
   dup UNDO-RC = IF  drop  ELSE  throw  THEN ;

PTR-VARIABLE SRC-A
variable SRC-U

: SRC$ ( -- str )
   SRC-A @ SRC-U @ >str ;

: COMPILE ( -- )
   SRC$ evaluate-closed ;

\ MEAS-PBUF's wrapper adds 55 bytes to a PBUF text.
PBUF-CAP 55 + constant TBUF-CAP
TBUF-CAP BUFFER: TBUF
variable TBUF-U

: TBUF+ ( str -- )
   {: s:str :}
   TBUF-U @ s STR:LEN + TBUF-CAP > IF  E-STR-CAPACITY throw  THEN
   s STR:DATA TBUF TBUF-U @ + s STR:LEN BYTE-COPY
   TBUF-U @ s STR:LEN + TBUF-U ! ;

\ One measurement line, checked at top level from depth 0:
\ "<nin×7> <nch> depth CLEAR-MEAS MEAS-OUT !".
: RUN1  ( n n -- ) {: name-ch:n in-arity:n :}
   0 PBUF-U !
   in-arity 0 ?do  s" 7 " P+  loop
   name-ch PC  s"  depth CLEAR-MEAS MEAS-OUT !" P+ ;
\ A rejection is rc 70 with the checker's diagnostic captured; any other
\ nonzero rc, an engine rejection after certification among them, is rethrown.
: CHK  ( str -- )
   dup STR:LEN SRC-U !
   STR:DATA SRC-A !
   REJECTION:CAPTURE
   ['] COMPILE catch  REJECTION:BUFFER$ STR:LEN {: rc:n diag-u:n :}
   REJECTION:BUFFER-OFF
   rc 0= IF  -1 VERD !  EXIT  THEN
   rc 70 <>  diag-u 0=  or IF  rc throw  THEN
   0 VERD ! ;
variable MEAS-OUT
\ A measurement text's throw code, a read below its floor among them, or a
\ negative MEAS-OUT is a trap; else MEAS-OUT is the measured depth.
: MEAS-RC ( n -- )
   0 LAST-TRAP !
   0= 0= IF  -1 LAST-TRAP !  EXIT  THEN
   MEAS-OUT @ dup 0< IF  drop -1 LAST-TRAP !  ELSE  LAST-MEAS !  THEN ;
\ A CANARY text reads the guard under CLEAR-MEAS's row, which no checked row
\ types, so it runs as the body of a TRUSTED: definition it defines and calls.
: MEAS-PBUF ( -- )
   0 TBUF-U !
   s" TRUSTED: PROP-MEASURE ( -- ) " TBUF+  PBUF$ TBUF+
   s"  MEAS-OUT ! ; PROP-MEASURE" TBUF+
   [: TBUF TBUF-U @ >str TEST-EVAL:RC  MEAS-RC ;] TRIAL ;
\ Whether a certified word, run on in-arity 7s, leaves the expected depth.
: RUNS-TO? ( n n n -- bool ) {: name-ch:n in-arity:n expected:n :}
   name-ch in-arity RUN1  PBUF$ TEST-EVAL:RC  MEAS-RC
   LAST-TRAP @ 0=  LAST-MEAS @ expected =  and ;

TYPED-VARIABLE WANT bool
: VERDICT$ ( bool -- str )  IF s" certified" ELSE s" rejected" THEN ;

\ G's body in BBUF, checked again under the generic ( n -- n ) signature.
: SUBSUME  ( -- )
   1 TFLAG !  83 NIN @ DOUT @ HEAD  BODY+  0 TFLAG !
   [: PBUF$ CHK
      VERD @ -1 <> IF  s" under n: rejected" PROP:FAIL  THEN
      83 NIN @ DOUT @ RUNS-TO? 0= IF  s" under n: other depth" PROP:FAIL  THEN
   ;] TRIAL ;

: CHECK-G  ( -- )
   DOUT @ CERTIFIES? WANT !
   PBUF$ PROP:NOTE
   [: PBUF$ CHK
      VERD @ -1 = VERDICT$  WANT @ VERDICT$  s" checker" PROP:AGREE$
      VERD @ -1 = IF
         71 NIN @ DOUT @ RUNS-TO? 0= IF  s" ran to another depth" PROP:FAIL  THEN
      THEN
   ;] TRIAL
   VERD @ -1 = IF SUBSUME THEN ;

\ Two bodies the model certifies, X:(x--y) and Y:(y--z), compose:
\ ": Z X Y ;" certifies ( x -- z ) and runs to z.
variable CAI  variable CBO
: COMPOSE  ( -- )
   0 TFLAG !  0 CBUF-U !
   3 PROP:RND% false GEN-BODY  NIN @ CAI !  DEP @ CERTIFIES? 0= IF EXIT THEN
   88 CAI @ DEP @ HEAD  BODY+  PBUF$ C+  DEP @ {: cao:n :}      \ X=88
   cao false GEN-BODY  DEP @ CBO !  DEP @ CERTIFIES? 0= IF EXIT THEN
   89 cao CBO @ HEAD  BODY+  PBUF$ C+                           \ Y=89
   0 PBUF-U !  s" : Z ( " P+  CAI @ PTY  s" -- " P+  CBO @ PTY  s" ) X Y ; " P+  PBUF$ C+
   s"  ; composition: " PROP:NOTE  CBUF CBUF-U @ >str PROP:NOTE
   [: CBUF CBUF-U @ >str CHK
      VERD @ -1 <> IF  s" composition rejected" PROP:FAIL  THEN
      90 CAI @ CBO @ RUNS-TO? 0= IF  s" composition ran to another depth" PROP:FAIL  THEN
   ;] TRIAL ;

: CASE-OK? ( -- bool )
   GEN  CHECK-G  COMPOSE  true ;

: GEN-PROPERTY ( -- )
   CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" generated definitions" T-LABEL
   PROPERTY-RUN [: CASE-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

\ What the generator cannot draw: code after `leave`, a bool where i64 is
\ declared, malformed signatures.
: BAIT  ( str -- )
   CHK
   VERD @ -1 = IF
      s" prop-test: BAIT certified - checker soundness regressed!" EXIT-STATUS:FAILURE die
   THEN ;
: BAITS ( -- )
   s" : G ( -- i64 ) 5 0 ?do leave 9 loop ;"         BAIT   \ leave-point != loop-exit
   s" : G ( i64 -- i64 ) 0= ;"                       BAIT   \ bool must not refine to concrete i64
   s" : G ( i64 ) drop ;"                            BAIT   \ malformed sig: missing --
   s" : G ( [ -- ) ;"                                BAIT   \ malformed quotation sig
   s" prop-test: baits OK (control/type/signature regressions rejected)" type cr ;

create BUF 64 allot

: OUT-OK? ( -- bool )
   LAST-TRAP @ 0= LAST-MEAS @ DOUT @ = and ;


: BUILD-CHECK-CASE-RUNNER ( str -- ) {: ops:str :}
   0 PBUF-U !
   s" CANARY depth BASE ! " P+
   ops P+
   s" PROP-PC depth BASE @ - CLEAR-MEAS VERIFY" P+ ;

PTR-VARIABLE CASE-DEF  variable CASE-DEFU
PTR-VARIABLE CASE-OPS  variable CASE-OPSU
variable CASE-EXP
: CHECK-CASE ( str str n -- )
   CASE-EXP !  dup STR:LEN CASE-OPSU !  STR:DATA CASE-OPS !  dup STR:LEN CASE-DEFU !  STR:DATA CASE-DEF !
   [: CASE-DEF @ CASE-DEFU @ >str CHK
   VERD @ -1 <> if
      s" prop-test: primitive candidate rejected: " type CASE-DEF @ CASE-DEFU @ >str type cr
      s" prop-test: primitive semantic case failed" EXIT-STATUS:FAILURE die
   then
   CASE-EXP @ DOUT !
   CASE-OPS @ CASE-OPSU @ >str BUILD-CHECK-CASE-RUNNER
   MEAS-PBUF
   OUT-OK? 0= if
      s" prop-test: primitive runtime mismatch: " type CASE-DEF @ CASE-DEFU @ >str type cr
      LAST-TRAP @ if
         s" prop-test: primitive reached below its declared inputs" EXIT-STATUS:FAILURE die
      then
      s" prop-test: primitive runtime output depth differs from its typed candidate"
      EXIT-STATUS:FAILURE die
   then
   ;] TRIAL ;

: GENERIC-CASES ( -- )
   s" : PROP-PC ( a -- a a ) dup ; " s" 7 " 2 CHECK-CASE
   s" : PROP-PC ( a -- ) drop ; " s" 7 " 0 CHECK-CASE
   s" : PROP-PC ( a b -- b a ) swap ; " s" 7 7 " 2 CHECK-CASE
   s" : PROP-PC ( a b -- a b a ) over ; " s" 7 7 " 3 CHECK-CASE
   s" : PROP-PC ( a b -- b ) nip ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( a b -- b a b ) tuck ; " s" 7 7 " 3 CHECK-CASE
   s" : PROP-PC ( a b c -- b c a ) rot ; " s" 7 7 7 " 3 CHECK-CASE
   s" : PROP-PC ( a b c -- c a b ) -rot ; " s" 7 7 7 " 3 CHECK-CASE
   s" : PROP-PC ( a b -- a b a b ) 2dup ; " s" 7 7 " 4 CHECK-CASE
   s" : PROP-PC ( a b -- ) 2drop ; " s" 7 7 " 0 CHECK-CASE
   s" : PROP-PC ( a b c d -- c d a b ) 2swap ; " s" 7 7 7 7 " 4 CHECK-CASE
   s" : PROP-PC ( a b c d -- a b c d a b ) 2over ; " s" 7 7 7 7 " 6 CHECK-CASE
   s" : PROP-PC ( n n -- n ) + ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a n -- ^a ) + ; " s" BUF 7 " 1 CHECK-CASE
   s" : PROP-PC ( n ^a -- ^a ) + ; " s" 7 BUF " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n ) - ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a n -- ^a ) - ; " s" BUF 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a ^a -- n ) - ; " s" BUF BUF " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n ) * ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n ) and ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( bool bool -- bool ) and ; " s" 0 0 " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n ) or ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( bool bool -- bool ) or ; " s" 0 0 " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n ) xor ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( bool bool -- bool ) xor ; " s" 0 0 " 1 CHECK-CASE
   s" : PROP-PC ( n -- n ) 1+ ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a -- ^a ) 1+ ; " s" BUF " 1 CHECK-CASE
   s" : PROP-PC ( n -- n ) 1- ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a -- ^a ) 1- ; " s" BUF " 1 CHECK-CASE
   s" : PROP-PC ( n -- n ) negate ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( n -- n ) invert ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( a -- bool ) 0= ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( n -- bool ) 0< ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( n n -- bool ) = ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a ^a -- bool ) = ; " s" BUF BUF " 1 CHECK-CASE
   s" : PROP-PC ( n n -- bool ) < ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a ^a -- bool ) < ; " s" BUF BUF " 1 CHECK-CASE
   s" : PROP-PC ( n n -- bool ) > ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a ^a -- bool ) > ; " s" BUF BUF " 1 CHECK-CASE
   s" : PROP-PC ( n n -- bool ) <> ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a ^a -- bool ) <> ; " s" BUF BUF " 1 CHECK-CASE
   s" : PROP-PC ( n n -- bool ) <= ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a ^a -- bool ) <= ; " s" BUF BUF " 1 CHECK-CASE
   s" : PROP-PC ( n n -- bool ) >= ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a ^a -- bool ) >= ; " s" BUF BUF " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n ) / ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n ) mod ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n n ) /mod ; " s" 7 7 " 2 CHECK-CASE
   s" : PROP-PC ( n -- n ) abs ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n ) min ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n ) max ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n ) lshift ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( n n -- n ) rshift ; " s" 7 7 " 1 CHECK-CASE
   s" : PROP-PC ( n -- n ) cells ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a -- ^a ) cell+ ; " s" BUF " 1 CHECK-CASE
   s" : PROP-PC ( n -- n ) cell+ ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( n -- n ) chars ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( ^a -- ^a ) char+ ; " s" BUF " 1 CHECK-CASE
   s" : PROP-PC ( n -- n ) char+ ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( n -- ) . ; " s" 7 " 0 CHECK-CASE
   s" : PROP-PC ( -- n ) depth ; " s" " 1 CHECK-CASE
   s" : PROP-PC ( -- ^n ) here ; " s" " 1 CHECK-CASE
   s" : PROP-PC ( -- n ) script-argc ; " s" " 1 CHECK-CASE
   s" : PROP-PC ( -- n ) epoch-seconds ; " s" " 1 CHECK-CASE
   s" : PROP-PC ( -- n ) mono-ns ; " s" " 1 CHECK-CASE
   s" : PROP-PC ( -- n ) rbase ; " s" " 1 CHECK-CASE
   s" : PROP-PC ( -- n ) cp@ ; " s" " 1 CHECK-CASE
   s" : PROP-PC ( -- n ) dbase@ ; " s" " 1 CHECK-CASE
   s" : PROP-PC ( -- n ) ndict@ ; " s" " 1 CHECK-CASE
   s" : PROP-PC ( -- n ) get-current ; " s" " 1 CHECK-CASE
   s" : PROP-PC ( n -- r ) s>f ; " s" 7 " 1 CHECK-CASE
   s" : PROP-PC ( n -- ) emit ; " s" 7 " 0 CHECK-CASE
   s" : PROP-PC ( -- ) cr ; " s" " 0 CHECK-CASE
   s" : PROP-PC ( -- ) space ; " s" " 0 CHECK-CASE
   s" : PROP-PC ( n -- ) u. ; " s" 7 " 0 CHECK-CASE ;

: MEMORY-CASES ( -- )
   s" : PROP-PC ( ^a -- a ) @ ; " s" BUF " 1 CHECK-CASE
   s" : PROP-PC ( a ^a -- ) ! ; " s" 7 BUF " 0 CHECK-CASE
   s" : PROP-PC ( ^a n -- ^^b ) ptr-field ; " s" BUF 0 " 1 CHECK-CASE
   s" : PROP-PC ( n ^n -- ) +! ; " s" 7 BUF " 0 CHECK-CASE
   s" : PROP-PC ( ^u8 -- u8 ) c@ ; " s" BUF " 1 CHECK-CASE
   s" : PROP-PC ( u8 ^u8 -- ) c! ; " s" 7 BUF " 0 CHECK-CASE
   s" : PROP-PC ( ^u8 -- str ) count ; " s" BUF " 2 CHECK-CASE
   s" : PROP-PC ( str -- ) type ; " s" BUF 0 " 0 CHECK-CASE
   s" : PROP-PC ( str str -- bool ) str:= ; " s" BUF 3 BUF 3 " 1 CHECK-CASE
   s" : PROP-PC ( str str -- bool ) str:=ci ; " s" BUF 3 BUF 3 " 1 CHECK-CASE
   s" : PROP-PC ( ^u8 -- n ) rd32 ; " s" BUF " 1 CHECK-CASE ;

: FLOAT-CASES ( -- )
   s" : PROP-PC ( r r -- r ) f+ ; " s" 1 s>f 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r r -- r ) f- ; " s" 1 s>f 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r r -- r ) f* ; " s" 1 s>f 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r r -- r ) f/ ; " s" 1 s>f 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r -- r ) fnegate ; " s" 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r -- r ) fabs ; " s" 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r -- r ) fsqrt ; " s" 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r r -- bool ) f< ; " s" 1 s>f 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r r -- bool ) f> ; " s" 1 s>f 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r r -- bool ) f= ; " s" 1 s>f 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r -- bool ) f0< ; " s" 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r -- bool ) f0= ; " s" 1 s>f " 1 CHECK-CASE
   s" : PROP-PC ( r -- n ) f>s ; " s" 1 s>f " 1 CHECK-CASE ;

: PRIM-RUN ( -- )
   GENERIC-CASES
   MEMORY-CASES
   FLOAT-CASES
   s" prop-test: primitive semantics OK (typed candidates, runtime depth, below-input guard)" type cr ;

\ A subject's text in PBUF starts with the property's library and a run of
\ five cases from the default seed; P+ adds the definition of SUBJECT-CASE.
: SUBJECT-START ( -- )
   0 PBUF-U !
   s" require src/lib/error.f require src/lib/property.f " P+
   s" TYPED-VARIABLE RUN PROP:config 5 RUN PROP-CONFIG:COUNT ! " P+
   s" PROP:DEFAULT-SEED RUN PROP-CONFIG:SEED ! " P+ ;

\ The stdout of the subject in PBUF once it checks SUBJECT-CASE.
: CHECKED$ ( -- str )
   s"  : RUN-IT ( -- ) RUN [: SUBJECT-CASE ;] PROP:CHECK drop ; RUN-IT " P+
   PBUF$ TIME:FOREVER SUBJECT:RUN {: out:str err:str oc :}
   PBUF$ out err oc 0 T-ENDING-EXITED=  out ;

\ The first case throws one code, stating no text, and leaves state that makes
\ every later run throw another with a text, as a write that fails on a full
\ disk leaves its transaction.
: FIRST-FAULT ( -- )
   s" a report names the fault the first failing case met" T-LABEL
   SUBJECT-START
   s" require src/lib/reason.f " P+
   S\" -9985 s\" the first fault\" ERROR:CODE E-FIRST-FAULT " P+
   S\" -9986 s\" the broken state's fault\" ERROR:CODE E-BROKEN-STATE " P+
   s" variable BROKEN : SUBJECT-CASE ( -- bool ) 100 PROP:RND% drop " P+
   S\" BROKEN @ 0<> if s\" page 7 is torn\" E-BROKEN-STATE REASON:THROW then " P+
   s" 1 BROKEN ! E-FIRST-FAULT throw ; " P+
   CHECKED$ {: out:str :}
   out S\" prop:   threw -9985 E-FIRST-FAULT\n" STR:CONTAINS? TTRUE
   out S\" the reduced case threw -9986 E-BROKEN-STATE: page 7 is torn\n"
   STR:CONTAINS? TTRUE ;

\ Every draw above 9 throws one code, and the text names the draw.
: STATED-TEXT ( -- )
   s" a report prints the text the reduced case's throw stated" T-LABEL
   SUBJECT-START
   s" require src/lib/fmt.f require src/lib/reason.f " P+
   S\" -9985 s\" a bad draw\" ERROR:CODE E-BAD-DRAW " P+
   s" : SUBJECT-CASE ( -- bool ) 100 PROP:RND% {: v:n :} v 9 > if " P+
   S\" REASON:OPEN S\\\" draw\\n\" REASON:APPEND v FMT:INT$ REASON:APPEND " P+
   s" E-BAD-DRAW REASON:STOP then true ; " P+
   CHECKED$
   S\" prop:   threw -9985 E-BAD-DRAW: drawU+000A10\n" STR:CONTAINS? TTRUE ;

\ The first case answers false and every later run passes.
: PASSED-ON-REPLAY ( -- )
   s" a report says the reduced case passed on replay" T-LABEL
   SUBJECT-START
   s" variable DONE : SUBJECT-CASE ( -- bool ) 100 PROP:RND% drop " P+
   s" DONE @ 0<> 1 DONE ! ; " P+
   CHECKED$ {: out:str :}
   out s" on replay the reduced case passed" STR:CONTAINS? TTRUE
   out s" threw" STR:CONTAINS? TFALSE ;

: REPORTS ( -- )
   FIRST-FAULT
   STATED-TEXT
   PASSED-ON-REPLAY
   T-LABEL-CLEAR ;

: MAIN ( -- )
   T-RESET
   PRIM-RUN
   BAITS
   GEN-PROPERTY
   REPORTS
   T-REPORT ;

MAIN

;package
