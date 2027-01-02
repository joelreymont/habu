\ check-run-test.f - `hb --check FILE`, the load in which a word that acts
\ outside the process does not run. Each program is a file under the test's
\ root, checked in a fresh hb because a check's verdict is its process's status
\ and records; where the check gives the load's verdict, `hb --load` runs it too.
\ A `%` in a program's text is the root's path. The programs that act write x,
\ y or z under the root, or start a process that does; none of them may exist
\ after a check.

require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/json/value.f
require src/lib/test/assert.f
require src/lib/test/runner.f
require test/gate-common.f

package CHECK-RUN-TEST

private

create PROG-BUF PATH-CAP allot
variable PROG-U
create SPOT-BUF PATH-CAP allot

: PROG$ ( -- str ) PROG-BUF PROG-U @ >str ;

: SPOT$ ( str -- str ) SPOT-BUF GT-PATH SPOT-BUF swap >str ;

\ Writes lead and text to the file name under the root, each `%` in text the
\ root's path.
: WRITE-LED ( str str str -- ) {: name:str lead:str text:str :}
   GE-SRC-RESET  lead GE-SRC+
   text STR:LEN 0 ?do
      text STR:DATA i + c@ {: ch:n :}
      ch 37 = if GT-ROOT GE-SRC+ else ch GE-SRC-C then
   loop
   name SPOT$ GE-SRC-BUF GE-SRC-U @ >str FS:WRITE-ALL ;

: WRITE ( str str -- ) {: name:str text:str :} name s" " text WRITE-LED ;

: PROGRAM ( str str -- ) {: name:str text:str :}
   name PROG-BUF GT-PATH PROG-U !
   name text WRITE ;

\ A program whose first line, R0, the load rejects, so a stop or an end after it
\ has status 70.
: LOOSE-WRITE ( str str -- ) {: name:str text:str :}
   name s" : R0 ( -- n ) 1 2 ; " text WRITE-LED ;

: LOOSE-PROGRAM ( str str -- ) {: name:str text:str :}
   name PROG-BUF GT-PATH PROG-U !
   name text LOOSE-WRITE ;

: RUN ( str -- ) {: route:str :}
   GE-HB-RESET  route GE-ARG+  PROG$ GE-ARG+  GE-HB$ GE-RUN-ENV ;

\ Checks the `--load` stream of the program and, unless empty, the file name.
: RUN-STREAM ( str -- ) {: name:str :}
   GE-HB-RESET  s" --check" GE-ARG+  s" --load" GE-ARG+  PROG$ GE-ARG+
   name STR:LEN 0<> if name SPOT$ GE-ARG+ then
   GE-HB$ GE-RUN-ENV ;

: UNTOUCHED ( -- )
   s" x" SPOT$ FS:EXISTS?  s" y" SPOT$ FS:EXISTS? or  s" z" SPOT$ FS:EXISTS? or
   if s" a check acted outside the process" GE-FAIL then ;

\ The run's rejection records; the record counting them at the end is not one.
: RECORDS ( -- n )
   GT-ERR$ s" error[" STR:COUNT-SUB  GT-ERR$ s" error[E-CHECK-REJECTED]" STR:COUNT-SUB - ;

\ A check that ends on rejections, with status 70, counts them in its last record.
: COUNTED-END ( n -- ) {: rc:n :}
   RECORDS {: n:n :}
   rc 70 <>  GT-ERR$ s" error[E-CHECK-STOPPED]" STR:CONTAINS? or if exit then
   SB-RESET  s" error[E-CHECK-REJECTED]: the check ends after " SB-APPEND
   n FMT:SB-U  n 1 = if s"  rejection" else s"  rejections" then SB-APPEND  GE-SB-LF
   SB$ PROG$ GE-EXPECT-ERR-HAS ;

\ The run's status and its first record's code and place, which follows lead;
\ an empty code is no record at all.
: GIVES-AT ( str str str n -- ) {: code:str lead:str place:str rc:n :}
   rc PROG$ GE-EXPECT-RC
   code STR:LEN 0= if  RECORDS 0<> if PROG$ GE-FAIL then  exit then
   SB-RESET  s" error[" SB-APPEND  code SB-APPEND  s" ]:" SB-APPEND
   GT-ERR$ SB$ STR:STARTS-WITH? 0= if PROG$ GE-FAIL then
   SB-RESET  lead SB-APPEND  place SB-APPEND  GE-SB-LF
   SB$ PROG$ GE-EXPECT-ERR-HAS ;

: GIVES ( str str n -- ) {: code:str place:str rc:n :}
   code s" /" place rc GIVES-AT ;

: CHECKS ( str str n -- ) {: code:str place:str rc:n :}
   s" --check" RUN  UNTOUCHED  code place rc GIVES  rc COUNTED-END ;

\ Checks a LOOSE-PROGRAM, which stops at place after R0's rejection.
: STOPS ( str -- ) {: place:str :}
   s" E-MISMATCH" place 70 CHECKS
   s" error[E-CHECK-STOPPED]" PROG$ GE-EXPECT-ERR-HAS ;

\ Checks the program fed on stdin, whose place has no file.
: CHECKS-STDIN ( str str n -- ) {: code:str place:str rc:n :}
   GE-SRC-RESET  PROG$ GE-SRC-FILE+
   GE-HB-RESET  s" --check" GE-ARG+  GE-HB$ GE-SRC-BUF GE-SRC-U @ >str GE-RUN-STDIN
   UNTOUCHED  code s" --> " place rc GIVES-AT ;

: AGREES ( str str n -- ) {: code:str place:str rc:n :}
   code place rc CHECKS
   s" --load" RUN  code place rc GIVES ;

: RECORDS= ( n -- ) RECORDS <> if PROG$ GE-FAIL then ;

\ The programs the check once read with a front end of its own, which
\ disagreed with the load.
: STACKS ( -- )
   s" dot01.f" S\" : U3 ( bool -- ) drop ;\n5 U3\n" PROGRAM
   s" E-MISMATCH" s" dot01.f:2:3" 70 AGREES
   s" dot02.f" S\" 1 c@ drop\n" PROGRAM
   s" E-MISMATCH" s" dot02.f:1:3" 70 AGREES
   s" dot03.f" S\" 7 0 / drop\n" PROGRAM
   s" E-DIV-ZERO" s" dot03.f:1:5" 70 AGREES
   s" dot04.f" S\" s\" ab\" 2drop\n" PROGRAM
   s" E-LAYOUT-VALUE" s" dot04.f:1:8" 70 AGREES
   s" dot05.f" S\" s\" ab\" drop drop\n" PROGRAM
   s" E-INPUT-UNDERFLOW" s" dot05.f:1:13" 70 AGREES
   s" dot06.f" S\" 1 ' dup execute\n" PROGRAM
   s" E-EXEC-OPAQUE-XT" s" dot06.f:1:9" 70 AGREES
   s" dot07.f" S\" 1\n" PROGRAM
   s" E-EVAL-RESIDUE" s" dot07.f:1:1" 70 AGREES
   s" dot08.f" S\" drop\n" PROGRAM
   s" E-INPUT-UNDERFLOW" s" dot08.f:1:1" 70 AGREES
   s" dot09.f" S\" +\n" PROGRAM
   s" E-INPUT-UNDERFLOW" s" dot09.f:1:1" 70 AGREES
   s" dot10.f" S\" 1 2 drop drop drop\n" PROGRAM
   s" E-INPUT-UNDERFLOW" s" dot10.f:1:15" 70 AGREES
   s" dot11.f" S\" : UFB ( n n -- n ) + ;\n1 UFB\n" PROGRAM
   s" E-INPUT-UNDERFLOW" s" dot11.f:2:3" 70 AGREES
   s" dot12.f" S\" variable v constant y\n" PROGRAM
   s" E-INPUT-UNDERFLOW" s" dot12.f:1:12" 70 AGREES
   s" dot13.f" S\" create c ,\n" PROGRAM
   s" E-INPUT-UNDERFLOW" s" dot13.f:1:10" 70 AGREES
   s" dot14.f" S\" variable V here V !\n" PROGRAM
   s" E-RAW-CELL-PTR" s" dot14.f:1:19" 70 AGREES
   s" dot15.f" S\" require src/lib/arena.f\nTYPED-VARIABLE HK [ -- parses creates renders ] ' ARENA HK !\n" PROGRAM
   s" E-MISMATCH" s" dot15.f:2:60" 70 AGREES
   s" dot16.f" S\" variable V  create C 0 ,  V C 0 ptr-field !\n" PROGRAM
   s" E-RAW-CELL-PTR" s" dot16.f:1:33" 70 AGREES ;

: EVALUATES ( -- )
   s" dot17.f" S\" package P  s\" : dup ( n -- ) drop ;\" evaluate  : X ( n -- ) dup ;  ;package\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot18.f" S\" package P public  s\" : 0= ( bool -- bool ) drop true ;\" evaluate\nHB-TARGET-LINUX? 0= [if] : A ( -- n ) s\" x\" ; [then]  ;package\n" PROGRAM
   s" E-MISMATCH" s" dot18.f:2:39" 70 AGREES
   s" dot19.f" S\" require src/lib/ffi-abi.f\nFUNCTION: GP getpid ( -- i32 ) ;FUNCTION\n" PROGRAM
   \ A throw of a code of its own ends the check as it ends the load, uncounted.
   s" --check" RUN  s" E-FFI-LIBRARY" s" dot19.f:2:1" 70 GIVES
   s" --load" RUN  s" E-FFI-LIBRARY" s" dot19.f:2:1" 70 GIVES
   s" dot20.f" S\" : MK ( -- ) create ;\nMK FOO\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot21.f" S\" package PF  : FUNCTION: ( -- ) ;  FUNCTION:  ;package\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot22.f" S\" : P ( -- ) parse-name drop ;\nparses: P 1\ndefer D ( -- parses )\n: SETD ( [ -- parses ] -- ) is D ;\n' P SETD\nD zork\n" PROGRAM
   s" " s" " 0 AGREES
   \ A root statement with known inputs runs, and a defect in the moved root's
   \ file is placed there.
   s" sub/m.f" S\" : BAD ( -- n ) 1 2 ;\n" WRITE
   s" dot23.f" S\" s\" %/sub\" SOURCE-ROOT:ROOT!\nrequire m.f\n" PROGRAM
   s" E-MISMATCH" s" sub/m.f:1:18" 70 AGREES
   s" dot30.f" S\" s\" : EV ( -- n ) 4 ;\" evaluate  EV . cr\n3 cells constant HS\nHS BUFFER: HB1\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot31.f" S\" .( hello )\n" PROGRAM
   s" E-UNDEFINED" s" dot31.f:1:1" 70 AGREES
   1 RECORDS=
   s" dot32.f" S\" 5 >MS constant M  : T ( n -- ) drop ;  : X ( -- ) M T ;\n" PROGRAM
   s" E-MISMATCH" s" dot32.f:1:53" 70 AGREES
   \ A package's own word of a loader's name is that word.
   s" dot46.f" S\" package KEVP : REQUIRED ( n str str -- n ) 2drop ; : USE ( -- n ) 5 s\" a\" s\" b\" REQUIRED ; ;package\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot33.f" S\" STRUCTURE sx DERIVE addr FIELD a n ;STRUCTURE\nSTRUCTURE sy BUFFER raw SX:BYTES ;STRUCTURE\n" PROGRAM
   s" " s" " 0 AGREES ;

: EXPORTS ( -- )
   s" dot25.f" S\" package PI  : MK ( n -- ) create , does> ( -- n ) @ ;  public  EXPORT MK  ;package\n7 PI:MK Z  Z .\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot26.f" S\" package PI  : MK ( n -- ) create , does> ( -- n ) @ ;  public  EXPORT MK  ;package\n: M2 ( n -- ) PI:MK does> ( -- n ) @ 1 + ;\n7 M2 Z  Z .\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot27.f" S\" package PI  : MK ( n -- ) create , does> ( -- n ) @ ;  public  EXPORT MK  ;package\ngenerates: PI:MK ( -- n )\n" PROGRAM
   s" E-GENERATES-DECL" s" dot27.f:2:12" 70 AGREES
   s" dot28.f" S\" package PI  : RD ( -- ) parse-name drop ;  parses: RD 1  ;package\npackage PQ  public  EXPORT PI:RD  ;package\nPQ:RD zork\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot29.f" S\" require src/lib/ffi-abi.f\npackage PQ  public  EXPORT LIBRARY  ;package\nPQ:LIBRARY libc.so.6\n" PROGRAM
   s" " s" " 0 AGREES
   \ An export of an immediate parsing word keeps its `parses:` in a body.
   s" dot45-lib.f" S\" package PI public : SKIPW ( -- ) parse-name drop ; immediate  parses: SKIPW 1 ;package\npackage QI public EXPORT PI:SKIPW ;package\n" WRITE
   s" dot45.f" S\" require %/dot45-lib.f\n: T ( -- n ) QI:SKIPW foo 5 ;\nT .\n" PROGRAM
   s" " s" " 0 AGREES
   S\" 5\n" PROG$ GE-EXPECT-OUT
   \ An export ends the file at the taken clause name, as an error outside a
   \ definition does.
   s" dot44.f" S\" package PQ public : MK ( n -- ) create , does> ( -- n ) @ ; ;package\npackage PX : MK;does ( -- n ) 1 ; EXPORT PQ:MK : Z ( -- n ) BOGUS ; ;package\n" PROGRAM
   s" E-DUPLICATE-DEFINITION" s" dot44.f:2:45" 70 AGREES ;

: DEFINERS ( -- )
   s" dot34.f" S\" TRUSTED: RD: ( n -- ) 0 ?do create 0 c, loop does> ( -- ^u8 ) ;\n2 RD: RDM RDN\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot35.f" S\" TRUSTED: RC: ( n -- ) dup 0 > if create 0 , 1 - recurse exit then drop does> ( -- ^n ) ;\n2 RC: A B\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot36.f" S\" : MK ( -- ) create 0 , ;\nTRUSTED: TK: ( -- ) ['] MK dup execute execute does> ( -- ^n ) ;\nTK: A B\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot37.f" S\" TRUSTED: TP: ( -- ) create 0 , ['] parse-name execute 2drop does> ( -- ^n ) ;\nTP: A {abc}\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot38.f" S\" : TWICE ( [ -- ] -- ) dup execute execute ;\nTRUSTED: TW: ( -- ) [: create 0 , ;] TWICE does> ( -- ^n ) ;\nTW: A B\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot39.f" S\" : MK ( -- ) create 0 , ;\n: TWICE ( [ -- ] -- ) dup execute execute ;\n' MK TWICE A B\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot40.f" S\" TYPED-VARIABLE KV [ -- ]\nTRUSTED: DF ( -- ) create does> ( -- ) drop parse-name drop ;\nDF W1\n: USE ( -- ) [: W1 ;] KV ! ;\n" PROGRAM
   s" E-MISMATCH" s" dot40.f:4:26" 70 AGREES
   s" dot41.f" S\" TRUSTED: DT ( -- ) create 0 , does> ( [ -- ] -- ) drop execute ;\nDT T\n: U ( n -- ) {: x:n :} [: parse-name drop x drop ;] T ;\n" PROGRAM
   s" " s" " 0 AGREES
   s" dot42.f" S\" TRUSTED: G ( n -- [ -- n ] ) {: v:n :} [: v ;] ;\n" PROGRAM
   s" E-BAD-LOCAL-SHAPE" s" dot42.f:1:43" 70 AGREES
   s" a TRUSTED: body's quotation cannot read its definition's local" PROG$ GE-EXPECT-ERR-HAS
   s" dot43.f" S\" : V ( -- ) 0 EFFECT:LOCAL@ ; immediate\nTRUSTED: P ( -- ) V ;\n" PROGRAM
   s" E-UNMODELED-IMMEDIATE" s" dot43.f:2:19" 70 AGREES ;

\ A definer's rejection ends the file and counts.
: THROWN ( -- )
   s" thrown-parses.f" S\" parses: NOPE 1\n" PROGRAM
   s" E-PARSES-DECL" s" thrown-parses.f:1:9" 70 AGREES
   s" thrown-after.f" S\" : B ( -- ) NOPE ;\ngenerates: NOWHERE ( -- n )\n" PROGRAM
   s" E-UNDEFINED" s" thrown-after.f:1:12" 70 CHECKS
   2 RECORDS=
   s" thrown-definer.f" S\" require src/lib/arena.f\nSTRUCTURE ta FIELD a n ;STRUCTURE\n: TA-NEW ( -- ) ;\nARENA TA ta\n" PROGRAM
   s" E-DUPLICATE-DEFINITION" s" thrown-definer.f:4:7" 70 AGREES ;

\ A word whose body calls a rejected word is withheld with no record; a
\ definer's call of it, an export of it and a call of that export are withheld
\ in turn, so the check lists only the rejected word's record.
: WITHHELD ( -- )
   s" withheld-fsm.f" S\" require src/lib/fsm.f\npackage WF\n: TAKE ( u32 -- ) drop ;\n: ROOT ( n -- ) 1+ TAKE ;\n: MID ( n -- ) ROOT ;\nENUM st go done ;ENUM\nENUM in more stop ;ENUM\n: SENSE ( n -- in ) drop construct in stop ;\nFSM:DEFINE RUN ( n ) st in\n   IN go  SENSE\n      more  MID  >go\n      stop  -    >done\n   FINAL done  -\n;DEFINE\n;package\n" PROGRAM
   s" E-MISMATCH" s" withheld-fsm.f:4:20" 70 CHECKS
   1 RECORDS=
   s" withheld-export.f" S\" package WA\n: TAKE ( u32 -- ) drop ;\n: ROOT ( n -- ) 1+ TAKE ;\n: MID ( n -- ) ROOT ;\n;package\npackage WB public EXPORT WA:MID private : TOP ( n -- ) MID ; ;package\n: OUTER ( n -- ) WB:MID ;\n" PROGRAM
   s" E-MISMATCH" s" withheld-export.f:3:20" 70 CHECKS
   1 RECORDS=
   \ EXPORT does not search used packages, whether or not the word was rejected.
   s" withheld-used.f" S\" package WU public\n: TAKE ( u32 -- ) drop ;\n: ROOT ( n -- ) 1+ TAKE ;\n;package\nusing WU\npackage WV public EXPORT ROOT ;package\n;using\n" PROGRAM
   s" E-MISMATCH" s" withheld-used.f:3:20" 70 CHECKS
   s" error[E-EXPORT-UNDEFINED]" PROG$ GE-EXPECT-ERR-HAS
   2 RECORDS= ;

variable TOLD-N

: TOLD-AT ( str -- ) {: at:str :}
   SB-RESET  PROG$ SB-APPEND  s" :" SB-APPEND  at SB-APPEND  GE-SB-LF
   SB$ PROG$ GE-EXPECT-ERR-HAS  TOLD-N @ 1 + TOLD-N ! ;

\ Checks the program, whose rejections are one at each place, line:column, in places.
: TOLD ( str -- ) {: places:str :}
   s" --check" RUN  70 PROG$ GE-EXPECT-RC  70 COUNTED-END
   0 TOLD-N !  places 32 [: TOLD-AT ;] STR:EACH-SPLIT
   TOLD-N @ RECORDS= ;

\ A rejected declaration of a type is one rejection, whatever uses its type, a word it
\ would have made, `construct` or MATCH after it.
: TYPES-ONCE ( -- )
   s" once-types.f" S\" package TO\nSTRUCTURE s1 FIELD x nosuch FIELD y n ;STRUCTURE\n: S1A ( ^s1 -- n ) S1-Y @ ;\n: S1B ( n n -- s1 ) S1:MAKE ;\n: S1C ( -- ) {: p:^s1 :} ;\n: S1D ( -- ) [: ( ^s1 -- ) drop ;] drop ;\nMUTUAL m1 m2\nSTRUCTURE m1 FIELD x ^m2 FIELD y nosuch ;STRUCTURE\nSTRUCTURE m2 FIELD x ^m1 ;STRUCTURE\n;MUTUAL\n: M1A ( ^m1 -- ) drop ;\n: M2A ( ^m2 -- n ) M2-X @ drop 0 ;\nTYPED-VARIABLE MV ^m2\n: M2B ( -- ) MV @ drop ;\nNEWTYPE w1 nosuch\n: W1A ( w1 -- w1 ) ;\nCAST: >W1 ( n -- w1 )\n: W1B ( -- ) 1 >W1 drop ;\ndefer W1D ( w1 -- )\n: W1E ( -- ) 1 >W1 W1D ;\nENUM e1 red green 7 ;ENUM\n: E1A ( -- e1 ) construct e1 red ;\n: E1B ( e1 -- n ) MATCH e1 red OF 1 ENDOF green OF 2 ENDOF ;MATCH ;\nSTRUCTURE s2 FIELD c e1 ;STRUCTURE\n: S2A ( ^s2 -- ) S2-C drop ;\nSUMTYPE u1 VARIANT one nosuch ;VARIANT VARIANT two ;VARIANT ;SUMTYPE\n: U1A ( u1 -- ) drop ;\n: U1B ( -- ) construct u1 two drop ;\n: U1C ( -- ) [type] u1 drop ;\nDEFTYPE d1 no:such\n: D1A ( d1 -- ) drop ;\n: D1B ( n -- ) >D1 drop ;\nDEFLINEAR n\nVALUE-RECORD vr x nosuch END-VALUE-RECORD\n: VRA ( vr -- ) drop ;\n: VRB ( -- vr ) 1 2 ;\n: LAST ( -- n ) 1 2 ;\n;package\n" PROGRAM
   s" 2:22 8:34 15:12 21:19 26:24 30:12 33:11 34:19 37:19" TOLD
   \ Its package holds the words a public one would have made, for every package.
   s" once-public.f" S\" package TP public\nSTRUCTURE pt FIELD x nosuch ;STRUCTURE\nTYPED-VARIABLE PV nosuch\n;package\n: A ( ^TP:pt -- n ) TP-PT:X @ ;\n: B ( -- ) TP:PV @ drop ;\npackage TQ public using TP\n: C ( ^pt -- n ) TP-PT:X @ ;\nEXPORT TP:PV\n: D ( -- ) PV @ drop ;\n;package\n: E ( -- ) TQ:PV @ drop ;\n: F ( -- ) TP:NONE ;\n: G ( TP:none -- ) drop ;\n" PROGRAM
   s" 2:22 3:19 13:12 14:7" TOLD
   \ A `TRUSTED:` definition that names it is rejected too.
   s" once-trusted.f" S\" STRUCTURE bad FIELD x nosuch ;STRUCTURE\nNEWTYPE wt nosuch\nTRUSTED: TA ( ^bad -- ) drop ;\nTRUSTED: TB ( wt -- ) drop ;\nTRUSTED: TC ( n -- ) create , does> ( -- wt ) @ ;\nTRUSTED: TD ( wt -- ) create drop does> ( -- n ) @ ;\n: A ( ^bad -- ) TA ;\n: B ( -- ) 1 TB 1 TC ;\n: LAST ( -- ) 1 ;\n" PROGRAM
   s" 1:23 2:12 9:15" TOLD
   \ A comment may stand in MUTUAL's list; a DEFTYPE with no base is over n.
   s" once-lists.f" S\" MUTUAL m1 \\ a structure\n   m2 ( a structure ) m3\nSTRUCTURE m1 FIELD x nosuch ;STRUCTURE\nSTRUCTURE m2 FIELD x ^m1 ;STRUCTURE\nSTRUCTURE m3 FIELD x ^m1 ;STRUCTURE\n;MUTUAL\n: A ( ^m2 -- ^m3 ) ;\n: B ( structure -- ) drop ;\nSTRUCTURE df FIELD x n ;STRUCTURE\nDEFTYPE df\n: C ( n -- n ) >DF DF>N ;\n: D ( -- ) DF>: ;\n" PROGRAM
   s" 3:22 8:7 10:9 12:12" TOLD ;

\ So is one of storage, a `defer`, a cast or a mark.
: WORDS-ONCE ( -- )
   s" once-words.f" S\" package WO\nTYPED-VARIABLE V nosuch\n: VA ( -- ) V @ drop ;\n3 TYPED-BUFFER B nosuch\n: BA ( -- ) 0 B @ drop ;\n-3 TYPED-BUFFER B2 n\n: BB ( -- ) 0 B2 @ drop ;\n3 LAYOUT-BUFFER L nosuch\n: LA ( -- ) 0 L drop ;\nDEFER-LAYOUT-BUFFER DL nosuch\n: DLA ( -- ) 3 DL-BIND 4 DL-GROW 0 DL drop ;\n: DLB ( -- ) 4 DL-GROW ;\nDYNAMIC-BUFFER Y nosuch\n: YA ( -- ) 3 Y-RESERVE 0 Y @ drop ;\n: YB ( -- ) Y-RELEASE ;\nHEAP H nosuch\n: HA ( -- ) H-NEW drop ;\n: HB ( n -- ) H-RELEASE ;\nARENA N nosuch\n: NA ( -- ) N-NEW drop ;\n: NB ( -- ) N-NEW-DISPOSE drop ;\ndefer D ( nosuch -- )\n: DA ( -- ) 1 D ;\n: DB ( -- ) [: drop ;] is D ;\n: DC ( -- ) ['] D drop ;\nCAST: >K ( nosuch -- n )\n: KA ( -- ) 1 >K drop ;\nLINEAR: TAKE ( nosuch -- nosuch )\n: TA ( -- ) 1 TAKE drop ;\n: LAST ( -- n ) 1 2 ;\n;package\n" PROGRAM
   s" 2:18 4:18 6:17 8:19 10:24 13:18 16:8 19:9 22:11 26:12 28:16 30:19" TOLD
   \ A name alone may be what is rejected.
   s" once-names.f" S\" DEFLINEAR n\nPTR-VARIABLE 7\nVALUE-RECORD if x n END-VALUE-RECORD\n: LAST ( -- ) 1 ;\n" PROGRAM
   s" 1:11 2:14 3:14 4:15" TOLD
   s" once-marks.f" S\" : Z ( -- ) parse-name drop 1 ;\nparses: Z 1\nparses-through: Z 1 ( x )\ngenerates: Z ( -- n )\nnames: Z\nundefine Z\n: Z ( -- n ) 1 ;\n: Q ( -- ) Z ;\nTYPED-VARIABLE V nosuch\ngenerates: V ( -- n )\nundefine V\nundefine V\n" PROGRAM
   s" 1:28 8:12 9:18 12:10" TOLD
   \ A storage definer rejected for a taken name leaves the others it would have made.
   s" once-derived.f" S\" STRUCTURE bx FIELD x n ;STRUCTURE\n: Y-RESERVE ( -- ) ;\nDYNAMIC-BUFFER Y n\n: A ( -- ) 0 Y drop Y-RELEASE ;\n: B ( -- ) 1 Y-RESERVE ;\n: DL-GROW ( -- ) ;\nDEFER-LAYOUT-BUFFER DL bx\n: C ( -- ) 0 DL drop 1 DL-BIND ;\n: H-RELEASE ( -- ) ;\nHEAP H bx\n: D ( -- ) H-NEW drop ;\n: E ( -- ) H ;\n: N-NEW-DISPOSE ( -- ) ;\nARENA N bx\n: F ( -- ) N-NEW drop ;\nDYNAMIC-BUFFER 7 n\n: G ( -- ) 7 ;\nTYPED-VARIABLE swap n\n: K ( n -- ) swap ;\n" PROGRAM
   s" 3:16 5:14 7:21 10:6 12:12 14:7 16:16 17:12 18:16 19:14" TOLD ;

\ Checks text with a bad definition on the line after it: the check ends at place, before that.
: ENDS ( str str -- ) {: text:str place:str :}
   s" once-end.f" PROG-BUF GT-PATH PROG-U !
   s" once-end.f" text S\" \n: LAST ( -- ) 1 ;\n" WRITE-LED
   place TOLD ;

\ The check ends at a rejected declaration that may have text left: one with no name on its
\ line, a comment in the name's place, or more than blanks and comments after the last token
\ it read.
: TEXT-LEFT ( -- )
   s" TYPED-VARIABLE ( x ) V n  PTR-VARIABLE PW" s" 1:16" ENDS
   s" TYPED-VARIABLE ( who ) HOST str" s" 1:16" ENDS
   s" TYPED-VARIABLE V ( x ) n" s" 1:18" ENDS
   s" STRUCTURE ( x ) s2 FIELD y n ;STRUCTURE" s" 1:11" ENDS
   s" VALUE-RECORD ( x ) r1 y n END-VALUE-RECORD" s" 1:14" ENDS
   s" parses: ( x ) v 1" s" 1:9" ENDS
   s" NEWTYPE w1 nosuch 5 constant K" s" 1:12" ENDS
   s" NEWTYPE w1 nosuch : A ( -- ) ;" s" 1:12" ENDS
   s" STRUCTURE s1 FIELD x nosuch ;STRUCTURE 5" s" 1:22" ENDS
   s" generates: NOPE ( -- n ) 5 constant K" s" 1:12" ENDS
   s" names: NOPE 5" s" 1:8" ENDS
   S\" NEWTYPE\n: AA ( -- ) ;" s" 2:1" ENDS
   S\" TYPED-VARIABLE\nV n" s" 1:1" ENDS
   S\" STRUCTURE\ns1 FIELD x nosuch ;STRUCTURE" s" 2:12" ENDS
   \ A mark with no count takes the next line's token for it.
   S\" : R ( -- ) parse-name drop ;\nparses: R\nnosuch" s" 2:9" ENDS
   \ So does one whose only fault is a rejected type.
   S\" NEWTYPE w1 nosuch\nTYPED-VARIABLE V w1 5 constant K" s" 1:12" ENDS ;

\ It reads on past one that only comments follow, and past a comment in the name's place for a
\ keyword such as `variable`.
: COMMENTS-PASSED ( -- )
   s" once-comment.f" S\" TYPED-VARIABLE V nosuch \\ V n\nNEWTYPE w1 nosuch ( a base ) ( of\n w1 ) \\ its own\ngenerates: NOPE ( -- n ) \\ it\nparses: NOPE 1 ( it )\nMUTUAL \\ two\n ( of them ) m1 m2\nSTRUCTURE m1 FIELD x nosuch ;STRUCTURE\nSTRUCTURE m2 FIELD x ^m1 ;STRUCTURE\n;MUTUAL \\ end\nvariable ( x ) V3\ncreate ( x ) V4\n5 constant ( x ) V5\ndefer ( x ) V6 ( -- )\nCAST: ( x ) V7 ( n -- n )\nLINEAR: ( x ) V8 ( n -- n )\n: ( x ) V9 ( -- ) ;\n: LAST ( -- ) 1 ;\n" PROGRAM
   s" 1:18 2:12 4:12 5:9 8:22 11:10 12:8 13:12 14:7 15:7 16:9 17:3 18:15" TOLD ;

\ What no rejected declaration would have made is still told, in the order the scope finds it.
: STILL-TOLD ( -- )
   s" told.f" S\" package ST\nSTRUCTURE good FIELD x n ;STRUCTURE\nSTRUCTURE bad FIELD x nosuch ;STRUCTURE\n: A ( ^good -- n ) GOOD-Z @ ;\n: B ( -- ) BADX ;\n: C ( badx -- ) drop ;\nTYPED-VARIABLE V nosuch\n: D ( -- ) V-X ;\n: E ( -- n ) 1 2 {: p:^bad :} ;\n: F ( -- ) nope {: p:^bad :} ;\n: G ( -- ) nope [: ( ^bad -- ) drop ;] drop ;\nSTRUCTURE bad FIELD x n ;STRUCTURE\n: H ( ^bad -- ) BAD-X @ ;\nTYPED-VARIABLE V n\n: K ( -- ) V @ ;\n;package\nTYPED-VARIABLE V n\n: L ( -- ) V @ ;\n" PROGRAM
   s" 3:23 4:20 5:12 6:7 7:18 8:12 10:12 11:12 13:17 15:14 18:14" TOLD
   s" told-again.f" S\" STRUCTURE gg FIELD x nosuch ;STRUCTURE\nSTRUCTURE gg DERIVE addr FIELD x n ;STRUCTURE\n: A ( ^gg -- n ) GG:X @ ;\n: B ( ^gg -- n ) GG:Q @ ;\n" PROGRAM
   s" 1:22 4:18" TOLD
   \ A rejected type's words land where a good one's would: NAME-tail in its package when the
   \ type is private or OPAQUE, else HOLDER:tail.
   s" once-homes.f" S\" STRUCTURE pt FIELD x nosuch ;STRUCTURE\n: A ( -- ) PT:X ;\n: B ( -- ) PT-X ;\npackage P public\nSTRUCTURE sd FIELD x nosuch ;STRUCTURE\n: C ( -- ) P-SD:X ;\n: D ( -- ) SD:X ;\n: E ( -- ) SD-X ;\nSTRUCTURE op OPAQUE FIELD x nosuch ;STRUCTURE\n: F ( -- ) OP-X ;\n: G ( -- ) P-OP:X ;\nMUTUAL m1 m2\nSTRUCTURE m1 FIELD x nosuch ;STRUCTURE\nSTRUCTURE m2 DERIVE addr OPAQUE FIELD x ^m1 ;STRUCTURE\n;MUTUAL\n: H ( -- ) P-M1:X M2-X ;\n: U ( -- ) M1-X ;\n: V ( -- ) P-M2:X ;\nprivate\nSTRUCTURE pv FIELD x nosuch ;STRUCTURE\n: K ( -- ) PV-X ;\n: L ( -- ) P-PV:X ;\npackage S public\nSTRUCTURE pp FIELD x nosuch ;STRUCTURE\n: M ( -- ) S-PP:X ;\n: N ( -- ) PV-X OP-X ;\n;package\n: O ( -- ) S-PP:X ;\n: Q ( -- ) PP-X ;\n;package\n: R ( -- ) P-SD:X ;\n: S ( -- ) P-PV:X ;\n: T ( -- ) OP-X ;\nSTRUCTURE gob OPAQUE FIELD x n ;STRUCTURE\n: W ( -- ) GOB:X ;\n: X ( -- ) GOB-X ;\n" PROGRAM
   s" 1:22 3:12 5:22 7:12 8:12 9:29 11:12 13:22 17:12 18:12 20:22 22:12 24:22 29:12 32:12 33:12 34:15 36:12" TOLD
   \ A good package or word of the spelling is no rejected type's.
   s" once-holders.f" S\" package GG public\n: FINE ( -- ) ;\n;package\n: STR-LEN2 ( -- n ) 1 ;\npackage Q\nSTRUCTURE gg FIELD x nosuch ;STRUCTURE\nSTRUCTURE arena FIELD x nosuch ;STRUCTURE\nSTRUCTURE str FIELD x nosuch ;STRUCTURE\n: A ( -- ) GG:FINE ;\n: B ( -- ) GG:FINEX ;\n: C ( -- ) ARENA:NOPE ;\n: D ( -- ) STR-LEN2 ;\n: E ( -- ) STR-LEN3 ;\n;package\n" PROGRAM
   s" 6:22 7:25 8:23 10:12 11:12 12:12" TOLD ;

\ A top-level step that would run a word of a rejected type or storage runs nothing, and the
\ check reads on with what the stack holds below it not known.
: STEPS-ONCE ( -- )
   s" once-steps.f" S\" STRUCTURE pt FIELD x nosuch FIELD y n ;STRUCTURE\nTYPED-VARIABLE V nosuch\n5 V !\n: A ( -- ) 1 ;\n' V drop\nV @ constant K\nK drop\n7 V @ PT:Y +!\n: B ( -- n ) K ;\n1 2 + constant TH\n: C ( -- ) TH ;\nV dup swap over rot drop\nSTRUCTURE qq FIELD x n ;STRUCTURE\n: D ( ^qq -- ) QQ-X @ ;\nTYPED-VARIABLE W n\nV @ W !\n: E ( -- ) W @ ;\n5 s\" x\" +\n" PROGRAM
   s" 1:22 2:18 4:12 11:12 14:16 17:14 18:9" TOLD
   \ A `defer` may hold a word that reads the text after it.
   s" once-defer.f" S\" defer D ( nosuch -- )\n1 D\n: A ( -- ) 1 ;\n" PROGRAM
   s" E-BAD-STORED-SIGNATURE" s" once-defer.f:1:11" 70 CHECKS
   s" the check ends at `D`" PROG$ GE-EXPECT-ERR-HAS
   2 RECORDS=
   \ After a skip a declaration that names a rejected type is read past as before it.
   s" once-loose.f" S\" STRUCTURE bad FIELD x nosuch ;STRUCTURE\nTYPED-VARIABLE V bad\nV @ drop\nSTRUCTURE s2 FIELD x bad ;STRUCTURE\nENUM e2 VARIANT one FIELD x bad ;VARIANT ;ENUM\nSUMTYPE u2 VARIANT one bad ;VARIANT ;SUMTYPE\nTYPED-VARIABLE W bad\n3 TYPED-BUFFER WB bad\n3 LAYOUT-BUFFER WL bad\nDEFER-LAYOUT-BUFFER WF bad\nDYNAMIC-BUFFER WD bad\nHEAP WH bad\nARENA WA bad\nNEWTYPE wt bad\nDEFTYPE dt bad\nVALUE-RECORD vr x bad END-VALUE-RECORD\nCAST: >K ( bad -- n )\ndefer DD ( bad -- )\nLINEAR: TK ( bad -- bad )\nMUTUAL m1 m2\nSTRUCTURE m1 FIELD x ^m2 FIELD y bad ;STRUCTURE\nSTRUCTURE m2 FIELD x ^m1 ;STRUCTURE\n;MUTUAL\n: A ( -- ) W @ drop 0 WB @ drop WH-NEW drop ;\n: B ( s2 e2 u2 wt dt vr ^m1 ^m2 -- ) ;\n: LAST ( -- ) 1 ;\n" PROGRAM
   s" 1:23 26:15" TOLD
   \ A required file's stack is its own, so what its step left unknown ends with it.
   s" once-below-req.f" S\" STRUCTURE pt FIELD x nosuch ;STRUCTURE\nPT:X\n" WRITE
   s" once-below.f" S\" require %/once-below-req.f\ndrop\n" PROGRAM
   s" E-BAD-DECLARATION" s" once-below-req.f:1:22" 70 CHECKS
   s" once-below.f:2:1" PROG$ GE-EXPECT-ERR-HAS
   2 RECORDS=
   \ The stop names the type that was rejected, since no record rejected G.
   s" once-cause.f" S\" STRUCTURE bad FIELD x nosuch ;STRUCTURE\n: G ( -- ^bad ) 1 ;\nG\n" PROGRAM
   s" E-BAD-DECLARATION" s" once-cause.f:1:23" 70 CHECKS
   s" because: `bad` was rejected" PROG$ GE-EXPECT-ERR-HAS
   s" once-cause-cast.f" S\" STRUCTURE bad FIELD x nosuch ;STRUCTURE\nCAST: >K ( bad -- n )\n1 >K\n" PROGRAM
   s" E-BAD-DECLARATION" s" once-cause-cast.f:1:23" 70 CHECKS
   s" because: `bad` was rejected" PROG$ GE-EXPECT-ERR-HAS
   \ A word whose `parses:` mark was rejected is not told again as having none, nor its export.
   s" once-reads.f" S\" : V ( -- ) parse-name drop ; immediate\nparses: V 0\n: F ( -- ) V ;\npackage RQ public\nEXPORT V\n;package\n: H ( -- ) RQ:V ;\n: G ( -- ) 1 ;\n" PROGRAM
   s" 2:9 8:12" TOLD
   \ An immediate with no count ends no check in a body a rejected word left unjudged.
   s" once-unjudged.f" S\" : K ( -- ) parse-name drop ; immediate\n: BAD ( -- nosuch ) 1 ;\n: F ( -- ) BAD K ;\n: G ( -- ) 1 ;\n" PROGRAM
   s" 2:12 4:12" TOLD ;

\ The check reads on past a word that does not run and stops where only its run
\ tells what follows; then no exit action the program added runs.
: READS-ON ( -- )
   s" act-bad.f" S\" require src/lib/fs.f\ns\" %/x\" s\" a\" FS:WRITE-ALL\n: BAD ( -- n ) 1 2 ;\n" PROGRAM
   s" E-MISMATCH" s" act-bad.f:3:18" 70 CHECKS
   1 RECORDS=
   s" actreq.f" S\" : Q ( -- ) ;\n" WRITE
   s" act-req.f" S\" require src/lib/fs.f\ns\" %/x\" s\" a\" FS:WRITE-ALL\nrequire %/actreq.f\n" PROGRAM
   s" E-CHECK-STOPPED" s" act-req.f:3:1" 1 CHECKS
   s" which reads source a word that did not run may have written" PROG$ GE-EXPECT-ERR-HAS
   \ The comment after W ends at its line, so Q is read after W.
   s" line-comment.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\nW \\ c\n: Q ( -- ) ;\n" PROGRAM
   s" " s" " 0 CHECKS
   \ W reads one token, not the ten it declares.
   s" parses.f" S\" require src/lib/fs.f\nvariable F : W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL parse-name drop F @ if parse-name drop then ;\nparses: W 10\nW X : Q ( -- n ) 1 2 ;\n" PROGRAM
   s" E-CHECK-STOPPED" s" parses.f:4:1" 1 CHECKS
   \ W reads the backslash, so the load reads Q.
   s" parses-comment.f" S\" require src/lib/fs.f\nvariable F : W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL parse-name drop F @ if parse-name drop then ;\nparses: W 10\nW \\ : Q ( -- n ) 1 2 ;\n" PROGRAM
   s" E-CHECK-STOPPED" s" parses-comment.f:4:1" 1 CHECKS
   \ After a rejection too: skipping the three tokens W declares would report Q,
   \ which the load reads as the name `:` defines.
   s" parses-loose.f" S\" require src/lib/fs.f\nvariable F : W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL parse-name drop F @ if parse-name drop then ;\nparses: W 3\nW X 1 : Q ( -- n ) 1 2 ; drop\n" LOOSE-PROGRAM
   s" parses-loose.f:4:1" STOPS
   2 RECORDS=
   s" the check ends at `W`" PROG$ GE-EXPECT-ERR-HAS
   \ MAIN ends the load with 0 before BAD, which the check reads.
   s" dies.f" S\" require src/lib/fs.f\n: MAIN ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  s\" %/x\" FS:EXISTS? if s\" \" 0 die then ;\nMAIN\n: BAD ( -- n ) 1 2 ;\n" PROGRAM
   s" E-MISMATCH" s" dies.f:4:18" 70 CHECKS
   s" imm-act.f" S\" require src/lib/fs.f\n: IW ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ; immediate\n: X ( -- n ) IW 1 ;\n" PROGRAM
   s" " s" " 0 CHECKS
   \ After FIX's skip IM does not run: it would throw without FIX's write.
   s" imm-throw.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: IM ( -- ) V @ 0= if 5 throw then ; immediate\nFIX\n: X ( -- n ) IM 1 ;\nX drop\n" PROGRAM
   s" " s" " 0 CHECKS
   \ The load ends 3 at the first IM, which the check does not run.
   s" imm-dead.f" S\" require src/lib/fs.f\n: IM ( -- ) s\" bad table\" 3 die ; immediate\ns\" %/x\" s\" a\" FS:WRITE-ALL\n: X ( -- n ) IM 1 ;\n" PROGRAM
   s" E-CHECK-STOPPED" s" imm-dead.f:4:14" 1 CHECKS
   s" the check ends at `IM`, which does not return" PROG$ GE-EXPECT-ERR-HAS
   s" imm-dead-act.f" S\" require src/lib/fs.f\n: IM ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  5 throw ; immediate\n: X ( -- n ) IM 1 ;\n" PROGRAM
   s" E-CHECK-STOPPED" s" imm-dead-act.f:3:14" 1 CHECKS
   s" listed.f" S\" require src/lib/fs.f\n: BAD ( -- n ) 1 2 ;\ns\" %/z\" s\" a\" FS:WRITE-ALL\n: BAD2 ( -- n ) 1 2 ;\n" PROGRAM
   s" E-MISMATCH" s" listed.f:2:18" 70 CHECKS
   2 RECORDS=
   s" listed.f:4:19" PROG$ GE-EXPECT-ERR-HAS
   s" last.f" S\" require src/lib/fs.f\n: MAIN ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\nMAIN\n" PROGRAM
   s" " s" " 0 CHECKS
   s" pkg-last.f" S\" require src/lib/fs.f\npackage EX\npublic\n: MAIN ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\nMAIN ( acts ) ;package\n\\ the end\n" PROGRAM
   s" " s" " 0 CHECKS
   \ H dies 3 while V, which only FIX writes, is unwritten.
   s" exit-late.f" S\" require src/lib/fs.f\nrequire src/lib/at-exit.f\nvariable V\n: H ( -- ) V @ 0= if s\" bye\" 3 die then ;\n' H AT-EXIT:ADD\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\nFIX\n" PROGRAM
   \ The check runs no exit action after FIX's skip, so H does not die.
   s" " s" " 0 CHECKS
   s" bye" PROG$ GE-EXPECT-ERR-LACKS
   \ H, added after the skip, does not run either.
   s" exit-added.f" S\" require src/lib/fs.f\nrequire src/lib/at-exit.f\nvariable V\n: H ( -- ) V @ 0= if s\" bye\" 3 die then ;\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\nFIX\n' H AT-EXIT:ADD\n" PROGRAM
   s" " s" " 0 CHECKS
   \ The check's H would die 0 after Q's rejection.
   s" exit-stop.f" S\" require src/lib/fs.f\nrequire src/lib/at-exit.f\nvariable V\n: H ( -- ) V @ 0= if s\" bye\" 0 die then ;\n' H AT-EXIT:ADD\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\nFIX\n: Q ( -- n ) 1 2 ;\n" PROGRAM
   s" E-MISMATCH" s" exit-stop.f:8:16" 70 CHECKS
   \ The load ends at BAD, before H is added.
   s" exit-after.f" S\" require src/lib/at-exit.f\n: BAD ( -- n ) 1 2 ;\n: H ( -- ) s\" bye\" 0 die ;\n' H AT-EXIT:ADD\n" PROGRAM
   s" E-MISMATCH" s" exit-after.f:2:18" 70 AGREES ;

\ After a rejected definition no exit action the program added runs, whenever
\ it was added, at a `die` or a RUN-NOW, and the status is 70.
: EXITS-HELD ( -- )
   \ H runs before `1 V !`.
   s" end-before.f" S\" require src/lib/at-exit.f\nvariable V\n: H ( -- ) V @ if s\" bye\" 0 die then ;\n' H AT-EXIT:ADD\n: BAD ( -- n ) 1 2 ;\n1 V !\n" PROGRAM
   s" E-MISMATCH" s" end-before.f:5:18" 70 CHECKS
   S\" error[E-CHECK-REJECTED]: the check ends after 1 rejection\n" PROG$ GE-EXPECT-ERR-HAS
   \ Q's immediate ADDH adds H after BAD.
   s" end-imm.f" S\" require src/lib/at-exit.f\n: H ( -- ) s\" bye\" 0 die ;\n: ADDH ( -- ) ['] H AT-EXIT:ADD ; immediate\n: BAD ( -- n ) 1 2 ;\n: Q ( -- ) ADDH ;\n" PROGRAM
   s" E-MISMATCH" s" end-imm.f:4:18" 70 CHECKS
   \ The load's `die` at BAD runs H, which ends it 0.
   s" end-zero.f" S\" require src/lib/at-exit.f\n: H ( -- ) s\" bye\" 0 die ;\n' H AT-EXIT:ADD\n: BAD ( -- n ) 1 2 ;\n" PROGRAM
   s" E-MISMATCH" s" end-zero.f:4:18" 70 CHECKS
   \ RUN-NOW takes every action, so none waits after FIX.
   s" end-taken.f" S\" require src/lib/fs.f\nrequire src/lib/at-exit.f\nAT-EXIT:RUN-NOW\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\nFIX\n" PROGRAM
   s" " s" " 0 CHECKS
   \ H, added after RUN-NOW, would die 0 after Q's rejection.
   s" end-taken-stop.f" S\" require src/lib/fs.f\nrequire src/lib/at-exit.f\nvariable V\n: H ( -- ) V @ 0= if s\" bye\" 0 die then ;\nAT-EXIT:RUN-NOW\n' H AT-EXIT:ADD\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\nFIX\n: Q ( -- n ) 1 2 ;\n" PROGRAM
   s" E-MISMATCH" s" end-taken-stop.f:9:16" 70 CHECKS
   \ H, added after BAD, never runs: it would not return.
   s" end-hang.f" S\" require src/lib/at-exit.f\n: H ( -- ) begin again ;\n: BAD ( -- n ) 1 2 ;\n' H AT-EXIT:ADD\ns\" \" 5 die\n" PROGRAM
   s" E-MISMATCH" s" end-hang.f:3:18" 70 CHECKS
   s" now-hang.f" S\" require src/lib/at-exit.f\n: BAD ( -- n ) 1 2 ;\n: H ( -- ) begin again ;\n' H AT-EXIT:ADD\nAT-EXIT:RUN-NOW\n" PROGRAM
   s" E-MISMATCH" s" now-hang.f:2:18" 70 CHECKS
   \ The status is no exit action: RUN-NOW, in H or before BAD, does not take it.
   s" now-in.f" S\" require src/lib/at-exit.f\n: H ( -- ) AT-EXIT:RUN-NOW ;\n' H AT-EXIT:ADD\n: BAD ( -- n ) 1 2 ;\ns\" \" 5 die\n" PROGRAM
   s" E-MISMATCH" s" now-in.f:4:18" 70 CHECKS
   s" now-before.f" S\" require src/lib/at-exit.f\nAT-EXIT:RUN-NOW\n: BAD ( -- n ) 1 2 ;\ns\" \" 5 die\n" PROGRAM
   s" E-MISMATCH" s" now-before.f:3:18" 70 CHECKS
   S\" error[E-CHECK-REJECTED]: the check ends after 1 rejection\n" PROG$ GE-EXPECT-ERR-HAS
   \ H would die 0: BAD and W move `here`.
   s" end-moved.f" S\" require src/lib/at-exit.f\nvariable V0\n: H ( -- ) here NULL-PTR - V0 @ <> if s\" moved\" 0 die then ;\n' H AT-EXIT:ADD\nhere NULL-PTR - V0 !\n: BAD ( -- n ) 1 2 ;\nvariable W\n" PROGRAM
   s" E-MISMATCH" s" end-moved.f:6:18" 70 CHECKS ;

\ A word that calls one that acts, or ticks the image's, does not run, and after
\ it none of the program's runs, such as W3, which only holds acting code.
: ACTING ( -- )
   s" write.f" S\" require src/lib/fs.f\ns\" %/x\" s\" a\" FS:WRITE-ALL\n: W2 ( -- ) s\" %/y\" s\" a\" ['] FS:WRITE-ALL execute ;\n: W3 ( -- ) s\" %/z\" s\" a\" [: FS:WRITE-ALL ;] execute ;\nW2 W3\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" E-MISMATCH" s" write.f:6:18" 70 CHECKS
   s" spawn.f" S\" require src/lib/process.f\nrequire src/lib/spawn.f\ns\" /usr/bin/touch\" PROCESS:NEW s\" %/x\" PROCESS:ARG PROCESS:SPAWN PROCESS:WAIT drop\n: S2 ( -- ) s\" /usr/bin/touch\" PROCESS:NEW s\" %/y\" PROCESS:ARG ['] PROCESS:SPAWN execute PROCESS:WAIT drop ;\n: S3 ( -- ) s\" /usr/bin/touch\" PROCESS:NEW s\" %/z\" PROCESS:ARG [: PROCESS:SPAWN ;] execute PROCESS:WAIT drop ;\nS2 S3\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" E-MISMATCH" s" spawn.f:7:18" 70 CHECKS
   s" function.f" S\" require src/lib/ffi-abi.f\nPROCESS-SYMBOLS\nFUNCTION: MKD mkdir ( ^u8 n -- i32 ) ;FUNCTION\nS\\\" %/x\\z\" STR:DATA 448 MKD drop\n: M2 ( -- ) S\\\" %/y\\z\" STR:DATA 448 ['] MKD execute drop ;\n: M3 ( -- ) S\\\" %/z\\z\" STR:DATA 448 [: MKD ;] execute drop ;\nM2 M3\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" E-MISMATCH" s" function.f:8:18" 70 CHECKS ;

\ GP's getpid acts. Naming or storing the program's acting word runs; entering
\ one stops the check, or ends an exit action's run with the status decided.
: SETUP ( -- )
   s" pg-good.f" S\" require src/lib/pg.f\n: GOOD ( -- n ) 1 ;\n" PROGRAM
   s" " s" " 0 CHECKS
   s" pg-bad.f" S\" require src/lib/pg.f\n: BAD ( -- n ) 1 2 ;\n" PROGRAM
   s" E-MISMATCH" s" pg-bad.f:2:18" 70 CHECKS
   s" kept-tick.f" S\" require src/lib/ffi-abi.f\nLIBRARY libc.so.6\nFUNCTION: GP getpid ( -- i32 ) ;FUNCTION\n: ACT ( -- ) GP drop ;\nTYPED-VARIABLE KV [ -- ]\n' ACT KV !\n: GOOD ( -- n ) 1 ;\n" PROGRAM
   s" " s" " 0 CHECKS
   s" kept-defer.f" S\" require src/lib/ffi-abi.f\nLIBRARY libc.so.6\nFUNCTION: GP getpid ( -- i32 ) ;FUNCTION\n: ACT ( -- ) GP drop ;\ndefer D ( -- )\n: W ( -- ) D ;\n: INSTALL ( -- ) [: ACT ;] is D ;\nINSTALL\n: GOOD ( -- n ) 1 ;\n" PROGRAM
   s" " s" " 0 CHECKS
   s" kept-literal.f" S\" require src/lib/ffi-abi.f\nLIBRARY libc.so.6\nFUNCTION: GP getpid ( -- i32 ) ;FUNCTION\n: ACT ( -- ) GP drop ;\nTYPED-VARIABLE KV [ -- ]\n: STASH ( [ -- ] -- ) KV ! ;\n: REG ( -- ) [: ACT ;] STASH ;\nREG\n: GOOD ( -- n ) 1 ;\n" PROGRAM
   s" " s" " 0 CHECKS
   \ HAND's run enters the literal as the last step.
   s" hand-last.f" S\" require src/lib/ffi-abi.f\nLIBRARY libc.so.6\nFUNCTION: GP getpid ( -- i32 ) ;FUNCTION\n: ACT ( -- ) GP drop ;\n: RUNQ ( [ -- ] -- ) execute ;\n: HAND ( -- ) [: ACT ;] RUNQ ;\nHAND\n" PROGRAM
   s" " s" " 0 CHECKS
   s" hand-more.f" S\" require src/lib/ffi-abi.f\nLIBRARY libc.so.6\nFUNCTION: GP getpid ( -- i32 ) ;FUNCTION\n: ACT ( -- ) GP drop ;\n: RUNQ ( [ -- ] -- ) execute ;\n: HAND ( -- ) [: ACT ;] RUNQ ;\nHAND\n: GOOD ( -- n ) 1 ;\n" PROGRAM
   s" E-CHECK-STOPPED" s" hand-more.f:7:1" 1 CHECKS
   s" because: its run enters a quotation or `does>` clause, which acts outside the process" PROG$ GE-EXPECT-ERR-HAS
   s" run-defer.f" S\" require src/lib/ffi-abi.f\nLIBRARY libc.so.6\nFUNCTION: GP getpid ( -- i32 ) ;FUNCTION\n: ACT ( -- ) GP drop ;\ndefer D ( -- )\n: W ( -- ) D ;\n: INSTALL ( -- ) [: ACT ;] is D ;\nINSTALL\nW\n: GOOD ( -- n ) 1 ;\n" PROGRAM
   s" E-CHECK-STOPPED" s" run-defer.f:9:1" 1 CHECKS
   s" because: its run enters a quotation or `does>` clause, which acts outside the process" PROG$ GE-EXPECT-ERR-HAS
   s" exit-enters.f" S\" require src/lib/at-exit.f\nrequire src/lib/ffi-abi.f\nLIBRARY libc.so.6\nFUNCTION: GP getpid ( -- i32 ) ;FUNCTION\n: H ( -- ) GP drop ;\n' H AT-EXIT:ADD\ns\" \" 5 die\n" PROGRAM
   s" " s" " 5 CHECKS
   \ H runs first and enters acting code, a skip, so H2, added before it, does
   \ not run and the die's status stands.
   s" exit-enters-left.f" S\" require src/lib/at-exit.f\nrequire src/lib/ffi-abi.f\nLIBRARY libc.so.6\nFUNCTION: GP getpid ( -- i32 ) ;FUNCTION\n: H ( -- ) GP drop ;\n: H2 ( -- ) s\" bye\" 3 die ;\n' H2 AT-EXIT:ADD\n' H AT-EXIT:ADD\ns\" \" 5 die\n" PROGRAM
   s" " s" " 5 CHECKS
   s" bye" PROG$ GE-EXPECT-ERR-LACKS
   \ The last step's skip would leave a cell, or one is below it, in its file or
   \ the file that loaded it, or a comment after it is never closed, or a
   \ `;package` after it closes no package: the load rejects that input's end or
   \ that `;package`.
   s" hand-left.f" S\" require src/lib/fs.f\n: ACT ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: HAND ( -- n ) [: ACT ;] execute 1 ;\nHAND\n" PROGRAM
   s" E-CHECK-STOPPED" s" hand-left.f:4:1" 1 CHECKS
   s" hand-below.f" S\" require src/lib/fs.f\n: ACT ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: HAND ( -- ) [: ACT ;] execute ;\n5\nHAND\n" PROGRAM
   s" E-CHECK-STOPPED" s" hand-below.f:5:1" 1 CHECKS
   s" handsub.f" S\" HAND\n" WRITE
   s" hand-nest.f" S\" require src/lib/fs.f\n: ACT ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: HAND ( -- ) [: ACT ;] execute ;\n5\ns\" %/handsub.f\" included\n" PROGRAM
   s" E-CHECK-STOPPED" s" handsub.f:1:1" 1 CHECKS
   s" which a check does not run, and whose input would end with cells on the stack" PROG$ GE-EXPECT-ERR-HAS
   \ The evaluated text runs on its caller's stack and drops the 5 below it.
   s" hand-eval.f" S\" require src/lib/fs.f\n: ACT ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: HAND ( -- ) [: ACT ;] execute ;\n5 S\\\" drop s\\\" %/handsub.f\\\" included\" evaluate\n" PROGRAM
   s" " s" " 0 CHECKS
   s" end-comment.f" S\" require src/lib/fs.f\n: ACT ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: HAND ( -- ) [: ACT ;] execute ;\nHAND\n( open comment\n" PROGRAM
   s" E-CHECK-STOPPED" s" end-comment.f:4:1" 1 CHECKS
   s" which a check does not run, and whose input would end inside a comment" PROG$ GE-EXPECT-ERR-HAS
   s" end-package.f" S\" require src/lib/fs.f\n: ACT ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: HAND ( -- ) [: ACT ;] execute ;\nHAND ;package\n" PROGRAM
   s" E-CHECK-STOPPED" s" end-package.f:4:1" 1 CHECKS
   s" which a check does not run, and after which a `;package` closes no package open in its input" PROG$ GE-EXPECT-ERR-HAS
   s" pkgsub.f" S\" package q\nHAND\n" WRITE
   s" end-package-left.f" S\" require src/lib/fs.f\n: ACT ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: HAND ( -- ) [: ACT ;] execute ;\ns\" %/pkgsub.f\" included ;package\n" PROGRAM
   s" " s" " 0 CHECKS
   \ An immediate's run inside a definition is never the last step, though the
   \ `included` that reads it is.
   s" handi-sub.f" S\" 5\n: FOO ( -- ) HANDI ;\n" WRITE
   s" handi.f" S\" require src/lib/fs.f\n: ACT ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: HANDI ( -- ) [: ACT ;] execute ; immediate\ns\" %/handi-sub.f\" included\n" PROGRAM
   s" E-CHECK-STOPPED" s" handi-sub.f:2:14" 1 CHECKS
   \ N1's own run enters the quotation: no word before it was skipped.
   s" enters-own.f" S\" require src/lib/fs.f\n: N1 ( -- ) [: s\" %/x\" s\" a\" FS:WRITE-ALL 1 throw ;] execute ;\nN1\n" PROGRAM
   s" E-CHECK-STOPPED" s" enters-own.f:3:1" 1 CHECKS
   s" because: its run enters a quotation or `does>` clause, which acts outside the process" PROG$ GE-EXPECT-ERR-HAS
   \ T's throw ends the load and runs H, which acts: the check ends with T's 9.
   s" exit-thrown.f" S\" require src/lib/fs.f\nrequire src/lib/at-exit.f\n: H ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n' H AT-EXIT:ADD\n: T ( -- ) 9 throw ;\nT\n" PROGRAM
   s" " s" " 9 CHECKS ;

\ Words that do not act run, the definers among them: had one not run, a later
\ word would be undefined or a `[if]` would take an unknown flag.
: RUNNING ( -- )
   s" read.txt" S\" ab\n" WRITE
   s" runs.f" S\" require src/lib/fs.f\nrequire src/lib/ffi-abi.f\nPROCESS-SYMBOLS\nFUNCTION: GP getpid ( -- i32 ) READ-ONLY ;FUNCTION\ns\" : EV ( -- n ) 4 ;\" evaluate\ncreate RB 8 allot\ncreate C 1 ,\nvariable V\n2 BUFFER: B\nSTRUCTURE pt DERIVE addr FIELD x n ;STRUCTURE\nENUM color red green ;ENUM\nSUMTYPE res VARIANT ok n ;VARIANT ;SUMTYPE\ns\" %/read.txt\" RB 8 FS:READ-ALL 3 = [if]\nGP 0 > [if]\nEV 4 = [if]\n: USE ( -- n ) C @ V @ + B drop PT:BYTES + COLOR:RED drop 5 RES:OK drop ;\n: BAD ( -- n ) 1 2 ;\n[then] [then] [then]\n" PROGRAM
   s" E-MISMATCH" s" runs.f:17:18" 70 AGREES ;

\ A value a skipped word left is unknown: a word that takes it or names a
\ constant made of it is skipped too, unless only its run tells what it does.
: UNKNOWN ( -- )
   s" constant.f" S\" require src/lib/fs.f\n: N ( -- n ) s\" %/x\" s\" a\" FS:WRITE-ALL 3 ;\nN constant K\n: USE ( -- ) K 0= if s\" zero\" 3 die then ;\nUSE\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" E-MISMATCH" s" constant.f:6:18" 70 CHECKS
   \ WAIT would not return without FIX's write, as a step, from an engine word or
   \ as an immediate.
   s" wait.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: WAIT ( -- ) begin V @ 0<> until ;\n: IW ( -- ) WAIT ; immediate\nFIX\nWAIT\n' WAIT execute\n: X ( -- n ) IW 1 ;\n: BAD ( -- n ) 1 2 ;\n" PROGRAM
   s" E-MISMATCH" s" wait.f:10:18" 70 CHECKS
   1 RECORDS=
   \ The constant's value, 65 in the load, fits a byte and divides.
   s" const-fits.f" S\" require src/lib/fs.f\n: T ( u8 -- ) drop ;\n: N ( -- n ) s\" %/x\" s\" a\" FS:WRITE-ALL 65 ;\nN constant K\nK T\n: F ( -- u8 ) K dup T ;\n: G ( -- n ) 7 K / ;\n" PROGRAM
   s" " s" " 0 CHECKS
   s" divisor.f" S\" require src/lib/fs.f\n: N ( -- n ) s\" %/x\" s\" a\" FS:WRITE-ALL 3 ;\nN constant K\n: F ( -- n ) 7 K / ;\n" LOOSE-PROGRAM
   s" E-MISMATCH" s" divisor.f:1:17" 70 CHECKS
   1 RECORDS=
   s" memory.f" S\" require src/lib/fs.f\nvariable V\n: N ( -- n ) s\" %/x\" s\" a\" FS:WRITE-ALL 3 ;\n: NA ( -- ^n ) s\" %/y\" s\" a\" FS:WRITE-ALL V ;\nN V !\nNA @ . cr\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" E-MISMATCH" s" memory.f:7:18" 70 CHECKS
   s" if.f" S\" require src/lib/fs.f\n: N ( -- bool ) s\" %/x\" s\" a\" FS:WRITE-ALL true ;\nN [if] : A ( -- n ) 1 ; [then]\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" if.f:3:3" STOPS
   s" definer.f" S\" require src/lib/fs.f\n: N ( -- n ) s\" %/x\" s\" a\" FS:WRITE-ALL 3 ;\nN BUFFER: BB\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" definer.f:3:3" STOPS
   \ Ticking W runs, so D's run enters W and stops the check.
   s" defer.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\ndefer D ( -- )\n: SETD ( [ -- ] -- ) is D ;\n' W SETD  D\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" defer.f:5:11" STOPS
   2 RECORDS=
   s" immediate.f" S\" require src/lib/fs.f\n: IW ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ; immediate\n: X ( -- n ) IW 1 ;\nX . cr\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" E-MISMATCH" s" immediate.f:5:18" 70 CHECKS
   \ Memory FIX skips writing decides what the load reads and defines: after a
   \ skip each value a run leaves is unknown, and a step whose run reaches MK,
   \ whose type does not tell what it does, stops, as does a skip inside MK's run.
   s" if3.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\nFIX\nV @ [if] : Q ( -- n ) 1 2 ; [then]\n" LOOSE-PROGRAM
   s" if3.f:5:5" STOPS
   s" if4.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\nFIX\nV FIX @ 0= [if] : Q ( -- n ) 1 2 ; [then]\n" LOOSE-PROGRAM
   s" if4.f:5:12" STOPS
   s" mk1.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: MK ( -- ) V @ if create else parse-name drop then ;\nFIX\nMK FOO\nFOO drop\n" LOOSE-PROGRAM
   s" mk1.f:6:1" STOPS
   s" a word before it did not run: `FS:WRITE-ALL`" PROG$ GE-EXPECT-ERR-HAS
   s" mk6.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: MK ( -- ) V @ if create else parse-name drop then ;\nFIX\n' MK execute FOO\nFOO drop\n" LOOSE-PROGRAM
   s" mk6.f:6:6" STOPS
   s" a word before it did not run: `FS:WRITE-ALL`" PROG$ GE-EXPECT-ERR-HAS
   \ MK-UNDER runs NOP over the cell N left, so its row copies that cell: it
   \ takes only 1 and NOP's quotation, both known.
   s" mk-under.f" S\" require src/lib/fs.f\n: NOP ( -- ) ;\n: N ( -- n ) s\" %/x\" s\" a\" FS:WRITE-ALL 3 ;\n: MK-UNDER ( R n [ R -- R ] -- R n ) swap >r execute r> create ;\nN 1 ' NOP MK-UNDER FOO\n" LOOSE-PROGRAM
   s" mk-under.f:5:11" STOPS
   s" a word before it did not run: `FS:WRITE-ALL`" PROG$ GE-EXPECT-ERR-HAS
   \ After a skip a loader word does not run the program's hook, and a skip in a
   \ run while a hook holds the program stops the check.
   \ MYLOAD runs the loader's quotation from LQ: as its own input, its facts would be the loader's.
   s" hookbad.f" S\" : BAD ( -- n ) 1 2 ;\n" WRITE
   s" hookfix.f" S\" FIX\n" WRITE
   s" hook1.f" S\" require src/lib/fs.f\nvariable V  TYPED-VARIABLE LQ [ n n -- nominal ]\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: MYLOAD ( str str str [ n n -- nominal ] -- ) {: p:str r:str s:str q :} q LQ !  V @ if 0 s STR:LEN LQ @ execute then ;\n' MYLOAD SOURCE-UNIT:USE\nFIX\ns\" %/hookbad.f\"\nincluded\n" LOOSE-PROGRAM
   s" hook1.f:8:1" STOPS
   s" the check ends at `included`, which may define words or load source" PROG$ GE-EXPECT-ERR-HAS
   s" hook2.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\nTYPED-VARIABLE NQ [ -- nominal ]\n: NOP ( -- ) ;\n' NOP NQ !\n: MYINT ( str n n -- ) {: s:str a:n b:n :} V @ if NQ @ execute then ;\n' MYINT SOURCE-ROOT:USE-INTERPRETER\nFIX\ns\" %/hookbad.f\"\nincluded\n" LOOSE-PROGRAM
   s" hook2.f:11:1" STOPS
   s" hook3.f" S\" require src/lib/fs.f\nvariable V  TYPED-VARIABLE LQ [ n n -- nominal ]\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: MYLOAD ( str str str [ n n -- nominal ] -- ) {: p:str r:str s:str q :} q LQ !  V @ 0= if 0 s STR:LEN LQ @ execute then ;\n' MYLOAD SOURCE-UNIT:USE\ns\" %/hookfix.f\"\nincluded\n: BAD ( -- n ) 1 2 ;\n" PROGRAM
   s" E-CHECK-STOPPED" s" hook3.f:7:1" 1 CHECKS
   s" quot.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: MYLOAD ( str str str [ n n -- nominal ] -- ) {: p:str r:str s:str q :} V @ if 0 s STR:LEN q execute then ;\n: INST ( -- ) [: MYLOAD ;] SOURCE-UNIT:USE ;\nINST\nFIX\ns\" %/hookbad.f\"\nincluded\n" LOOSE-PROGRAM
   s" quot.f:9:1" STOPS
   \ The `--load` stream's steps are the program's reading, as a check's top level.
   s" hook4.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: MYLOAD ( str str str [ n n -- nominal ] -- ) {: p:str r:str s:str q :} V @ if 0 s STR:LEN q execute then ;\n' MYLOAD SOURCE-UNIT:USE\nFIX\n: Z ( -- ) ;\n" PROGRAM
   s" " s" " 0 CHECKS
   s" " RUN-STREAM  UNTOUCHED  s" " s" " 0 GIVES
   s" door.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: INST ( -- ) ['] SOURCE-ROOT:CANON-OS [: V @ if drop s\" \" else SOURCE-ROOT:READ-OS then ;] SOURCE-INPUT:USE ;\nINST\nFIX\ns\" %/hookbad.f\"\nincluded\n" LOOSE-PROGRAM
   s" door.f:8:1" STOPS
   s" E-MISMATCH" s" <input>:8:1" 70 CHECKS-STDIN
   s" " RUN-STREAM  UNTOUCHED  s" E-MISMATCH" s" door.f:8:1" 70 GIVES
   s" fixf.f" S\" FIX\n" WRITE
   s" mk2.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: MK ( -- ) s\" %/fixf.f\" included  V @ if create else parse-name drop then ;\nMK FOO\nFOO drop\n" PROGRAM
   s" E-CHECK-STOPPED" s" mk2.f:5:1" 1 CHECKS
   s" a word before it did not run: `FS:WRITE-ALL`" PROG$ GE-EXPECT-ERR-HAS
   s" E-CHECK-STOPPED" s" <input>:5:1" 1 CHECKS-STDIN
   s" the check ends at `MK`, which may define words or load source" PROG$ GE-EXPECT-ERR-HAS
   \ The skip is inside `included`'s run, itself inside MK's: the stop names MK.
   s" inc.f" S\" s\" %/fixf.f\" included\n" WRITE
   s" mk3.f" S\" require src/lib/fs.f\nvariable V\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: MK ( -- ) s\" %/inc.f\" included  V @ if create else parse-name drop then ;\nMK FOO\nFOO drop\n" PROGRAM
   s" E-CHECK-STOPPED" s" mk3.f:5:1" 1 CHECKS
   s" the check ends at `MK`, which may define words or load source" PROG$ GE-EXPECT-ERR-HAS
   s" E-CHECK-STOPPED" s" <input>:5:1" 1 CHECKS-STDIN
   s" the check ends at `MK`, which may define words or load source" PROG$ GE-EXPECT-ERR-HAS
   \ A rejected word is named as the source spells it.
   s" rejected.f" S\" : P ( -- bool ) s\" zz\" FS:O-RDONLY 0 open drop true ;\nP [if] [then]\n" PROGRAM
   s" E-UNREQUIRED" s" rejected.f:1:24" 70 CHECKS
   s" `P` was rejected" PROG$ GE-EXPECT-ERR-HAS ;

\ After a skip a word that would throw does not run, and `throw`, `die` and a
\ word whose type does not tell what it does stop the check.
: ENDINGS ( -- )
   s" throw.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: T ( n -- ) 0<> if 5 throw then ;\nW  1 T\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" E-MISMATCH" s" throw.f:5:18" 70 CHECKS
   s" throw-unknown.f" S\" require src/lib/fs.f\n: W ( -- n ) s\" %/x\" s\" a\" FS:WRITE-ALL 0 ;\nW throw\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" throw-unknown.f:3:3" STOPS
   s" die.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\nW s\" bye\" 3 die\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" die.f:3:13" STOPS
   s" nested-die.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: D2 ( -- ) s\" bye\" 3 die ;\n: D1 ( -- ) s\" D2\" evaluate-closed ;\nW D1\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" nested-die.f:5:3" STOPS
   \ A stop after a rejected definition gives the load's status.
   s" stop-if.f" S\" require src/lib/fs.f\n: N ( -- bool ) s\" %/x\" s\" a\" FS:WRITE-ALL true ;\n: BAD ( -- n ) 1 2 ;\nN [if] : A ( -- n ) 1 ; [then]\n" PROGRAM
   s" E-MISMATCH" s" stop-if.f:3:18" 70 CHECKS
   2 RECORDS=
   s" stop-die.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: BAD ( -- n ) 1 2 ;\nW s\" bye\" 3 die\n" PROGRAM
   s" E-MISMATCH" s" stop-die.f:3:18" 70 CHECKS
   2 RECORDS=
   \ A declaration whose run records a rejection after a skip is rejected: the
   \ count may be a constant's stand-in 0, so only the declaration's run tells.
   \ The stop names the step's word, never the last token its run read.
   s" decl-const.f" S\" require src/lib/fs.f\n: N ( -- n ) s\" %/x\" s\" a\" FS:WRITE-ALL 3 ;\nN constant K\nSTRUCTURE sq DERIVE addr BUFFER raw K ;STRUCTURE\n: U ( -- n ) SQ:BYTES ;\n" LOOSE-PROGRAM
   s" decl-const.f:4:1" STOPS
   s" `STRUCTURE` was rejected" PROG$ GE-EXPECT-ERR-HAS
   s" put the code after `;STRUCTURE`" PROG$ GE-EXPECT-ERR-HAS
   s" decl-zero.f" S\" require src/lib/fs.f\n: N ( -- n ) s\" %/x\" s\" a\" FS:WRITE-ALL 3 ;\nN drop\nSTRUCTURE sq DERIVE addr BUFFER raw 0 ;STRUCTURE\n" LOOSE-PROGRAM
   s" decl-zero.f:4:1" STOPS
   s" `STRUCTURE` was rejected" PROG$ GE-EXPECT-ERR-HAS
   \ The stop notes the rejection the run records, or throws, with its place.
   s" decl-type.f" S\" require src/lib/fs.f\ns\" %/x\" s\" a\" FS:WRITE-ALL\nSTRUCTURE page FIELD x nope ;STRUCTURE\n" PROGRAM
   s" E-CHECK-STOPPED" s" decl-type.f:3:1" 1 CHECKS
   s" = rejection: E-BAD-DECLARATION at " PROG$ GE-EXPECT-ERR-HAS
   s" decl-type.f:3:24" PROG$ GE-EXPECT-ERR-HAS
   s" decl-user.f" S\" require src/lib/fs.f\nrequire src/lib/task.f\ns\" %/x\" s\" a\" FS:WRITE-ALL\n8 TASK:+USER dup\n" PROGRAM
   s" E-CHECK-STOPPED" s" decl-user.f:4:3" 1 CHECKS
   s" = rejection: E-DUPLICATE-DEFINITION at " PROG$ GE-EXPECT-ERR-HAS
   s" decl-user.f:4:14" PROG$ GE-EXPECT-ERR-HAS
   s" decl-exact.f" S\" STRUCTURE sq DERIVE addr BUFFER raw 0 ;STRUCTURE\nbogusword\n: U ( -- n ) SQ:BYTES ;\n" PROGRAM
   s" E-BAD-DECLARATION" s" decl-exact.f:1:37" 70 AGREES ;

\ A rejection a run catches is printed, not counted; after a rejected definition
\ a run entering acting code, and after a skip one that records or reads, stops.
: RUN-RECORDS ( -- )
   s" fault.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\nTYPED-VARIABLE V [ -- ]\n' W V !\nV @ execute\n: BAD ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" fault.f:5:5" STOPS
   2 RECORDS=
   \ T catches the rejection, which is printed as the load prints it.
   s" caught.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: T ( -- n ) [: s\" : Q ( -- n ) 1 2 ;\" evaluate-closed ;] catch ;\nT drop\nW\n" PROGRAM
   s" E-MISMATCH" s" caught.f:4:1" 0 CHECKS
   1 RECORDS=
   \ The program's text catches what `catch` run as a step throws: the check
   \ lists bad2.f's first rejection, as the load does, and BAD2's is not read.
   s" bad2.f" S\" : BAD ( -- n ) 1 2 ;\n: BAD2 ( -- n ) 1 2 ;\n" WRITE
   s" step-catch.f" S\" ' include catch %/bad2.f drop\n" PROGRAM
   s" E-MISMATCH" s" bad2.f:1:18" 0 CHECKS
   1 RECORDS=
   s" step-catch2.f" S\" variable X\n' include catch %/bad2.f X !\nX @ 0= [if] : WRONG ( -- n ) ; [then]\n" PROGRAM
   s" E-MISMATCH" s" bad2.f:1:18" 0 CHECKS
   1 RECORDS=
   s" ends.f" S\" require src/lib/fs.f\nrequire src/core/rejection.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\nW\n: E ( -- ) s\" E-X\" REJECTION:OPEN  s\" x\" REJECTION:EMIT-STR  3 REJECTION:END ;\nE\n" LOOSE-PROGRAM
   s" ends.f:6:1" STOPS
   2 RECORDS=
   s" loosens.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: T ( n -- ) 0<> if 5 throw then ;\ns\" : R ( -- n ) 1 2 ; W 1 T\" evaluate\n" PROGRAM
   s" E-MISMATCH" s" loosens.f:4:30" 70 AGREES
   s" inner.f" S\" : INNER ( -- ) ;\n: OUTER ( -- ) s\" INNER\" evaluate-closed  s\" : Q ( -- n ) 1 2 ;\" evaluate-closed ;\nOUTER\n" PROGRAM
   s" E-MISMATCH" s" inner.f:3:1" 70 AGREES
   \ IN goes LOOSE inside evaluated text, which the check then stops at: R2 and
   \ BAD go unread.
   s" inner-loose.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n: IN ( -- ) s\" W\" evaluate-closed ;\ns\" : R1 ( -- n ) 1 2 ; IN : R2 ( -- n ) 1 2 ;\" evaluate\n: BAD ( -- n ) 1 2 ;\n" PROGRAM
   s" E-MISMATCH" s" inner-loose.f:4:48" 70 CHECKS
   2 RECORDS=
   s" error[E-CHECK-STOPPED]: the check ends at `IN`" PROG$ GE-EXPECT-ERR-HAS
   s" put the code after `IN` in" PROG$ GE-EXPECT-ERR-HAS
   \ A source a run reads after a skip, a file or text a run hands the
   \ interpreter, a literal's copy included, stops the check, as does a skip in
   \ such text: a skipped word may have written it.
   s" w.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n" WRITE
   s" bad.f" S\" : BAD ( -- n ) 1 2 ;\n" WRITE
   s" lib1.f" S\" require %/w.f\nW\n: BAD ( -- n ) 1 2 ;\n" LOOSE-WRITE
   s" req-lib.f" S\" require %/lib1.f\n" PROGRAM
   s" E-MISMATCH" s" lib1.f:3:18" 70 CHECKS
   s" req-bad.f" S\" require %/w.f\nW\nrequire %/bad.f\n" LOOSE-PROGRAM
   s" req-bad.f:3:1" STOPS
   s" eval-bad.f" S\" require %/w.f\ns\" : BAD ( -- n ) 1 2 ;\" evaluate\nW\n" PROGRAM
   s" E-MISMATCH" s" eval-bad.f:2:26" 70 CHECKS
   s" eval-stop.f" S\" require %/w.f\nW\ns\" : BAD ( -- n ) 1 2 ;\" evaluate\n" LOOSE-PROGRAM
   s" eval-stop.f:3:26" STOPS
   s" which reads source a word that did not run may have written" PROG$ GE-EXPECT-ERR-HAS
   s" caught-stop.f" S\" require %/w.f\nW\n: T ( -- n ) [: s\" : Q ( -- n ) 1 2 ;\" evaluate-closed ;] catch ;\nT drop\n" LOOSE-PROGRAM
   s" caught-stop.f:4:1" STOPS
   s" g1.f" S\" : Q ( -- n ) 1 2 ;\n" WRITE
   s" gen1.f" S\" require src/lib/fs.f\n: GEN ( -- ) s\" %/g1.f\" s\" : Q ( -- n ) 1 ;\" FS:WRITE-ALL ;\nGEN\ns\" %/g1.f\"\nincluded\n" LOOSE-PROGRAM
   s" gen1.f:5:1" STOPS
   s" g2.f" S\" : Q ( -- n ) 1 ;\n" WRITE
   s" gen2.f" S\" require src/lib/fs.f\n: GEN ( -- ) s\" %/g2.f\" s\" : Q ( -- n ) 1 2 ;\" FS:WRITE-ALL ;\nGEN\ns\" %/g2.f\"\nincluded\n" LOOSE-PROGRAM
   s" gen2.f:5:1" STOPS
   s" mem1.f" S\" require src/lib/fs.f\ncreate BUF 32 allot\n: PUT ( str -- ) {: t:str :} t STR:DATA BUF t STR:LEN BYTE-COPY ;\ns\" : Q ( -- n ) 1 2 ;\" PUT\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL s\" : Q ( -- n ) 1   ;\" PUT ;\nFIX\nBUF 18 >str evaluate\n" LOOSE-PROGRAM
   s" mem1.f:7:13" STOPS
   s" mem2.f" S\" require src/lib/fs.f\ncreate BUF 64 allot\n: PUT ( str -- ) {: t:str :} t STR:DATA BUF t STR:LEN BYTE-COPY ;\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  32 BUF 19 + c! ;\ns\" FIX : Q ( -- n ) 1 2 ;\" PUT\nBUF 22 >str evaluate\n" PROGRAM
   s" E-CHECK-STOPPED" s" mem2.f:6:13" 1 CHECKS
   s" put the code after `evaluate` in" PROG$ GE-EXPECT-ERR-HAS
   \ The help names the step's token, not the last token of the file it read.
   s" nest.f" S\" W\n: Z ( -- ) ;\n" WRITE
   s" nested.f" S\" require %/w.f  : NEST ( -- str ) s\" %/nest.f\" ;\ns\" NEST included : R ( -- n ) 1 2 ;\" evaluate\n" LOOSE-PROGRAM
   s" nested.f:2:38" STOPS
   s" put the code after `included` in" PROG$ GE-EXPECT-ERR-HAS
   \ A file's return into text a skipped word may have written stops the
   \ check: FIX in g4.f blanks the `2` the text reads after `included`.
   s" g4.f" S\" FIX\n" WRITE
   s" ret1.f" S\" require src/lib/fs.f\ncreate BUF 64 allot\n: PUT ( str -- ) {: t:str :} t STR:DATA BUF t STR:LEN BYTE-COPY ;\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  32 BUF 26 + c! ;\n: P ( -- str ) s\" %/g4.f\" ;\ns\" P included : Q ( -- n ) 1 2 ;\" PUT\nBUF 29 >str evaluate\n" LOOSE-PROGRAM
   s" ret1.f:7:13" STOPS
   \ The root runner is the command line's own: a program cannot hand it text.
   s" rr1.f" S\" require src/lib/fs.f\ncreate BUF 64 allot\n: PUT ( str -- ) {: t:str :} t STR:DATA BUF t STR:LEN BYTE-COPY ;\n: FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  32 BUF 19 + c! ;\ns\" FIX : Q ( -- n ) 1 2 ;\" PUT\nBUF 22 >str SOURCE-ROOT:RUN-ROOT\n" PROGRAM
   s" E-UNDEFINED" s" rr1.f:6:13" 70 AGREES
   \ FIX blanks the `2` of line 5, which the evaluated slice reads.
   s" self2.f" S\" require src/lib/fs.f\n: FIX ( ^u8 -- ) {: p:^ :} s\" %/x\" s\" a\" FS:WRITE-ALL  32 p c! ;\nparse-name M STR:DATA 81 + FIX\nparse-name M STR:DATA 35 + 18 >str evaluate\n\\ : Q ( -- n ) 1 2 ;\n" LOOSE-PROGRAM
   s" self2.f:4:36" STOPS
   s" sk.f" S\" require %/w.f\nW\n" LOOSE-PROGRAM
   s" bad.f" RUN-STREAM  UNTOUCHED
   70 PROG$ GE-EXPECT-RC
   s" /bad.f`, which reads source a word that did not run may have written" PROG$ GE-EXPECT-ERR-HAS
   s" /bad.f:1:1" PROG$ GE-EXPECT-ERR-HAS
   s" /bad.f` on its own, or load the program to run it" PROG$ GE-EXPECT-ERR-HAS
   \ An empty file is named with no place: the one place is R0's.
   s" empty.f" s" " WRITE
   s" empty.f" RUN-STREAM  UNTOUCHED
   70 PROG$ GE-EXPECT-RC
   s" /empty.f`, which reads source a word that did not run may have written" PROG$ GE-EXPECT-ERR-HAS
   s" /empty.f` on its own, or load the program to run it" PROG$ GE-EXPECT-ERR-HAS
   GT-ERR$ s" -->" STR:COUNT-SUB 1 <> if PROG$ GE-FAIL then
   s" lib1.f" PROG-BUF GT-PATH PROG-U !
   s" " RUN-STREAM  UNTOUCHED  s" E-MISMATCH" s" lib1.f:3:18" 70 GIVES ;

\ Checks a program that stops at place, at tok, as the policy it would set is
\ not known.
: POLICY-STOPS ( str str -- ) {: place:str tok:str :}
   s" E-CHECK-STOPPED" place 1 CHECKS
   SB-RESET  s" the check ends at `" SB-APPEND  tok SB-APPEND
   s" `, which may change which names the source may use" SB-APPEND
   SB$ PROG$ GE-EXPECT-ERR-HAS ;

\ Checks a program that skips W, which makes call: the check stops there only
\ while check-run.f lists the word the call names.
: LISTED ( str -- ) {: call:str :}
   SB-RESET
   S\" require src/lib/fs.f\nrequire src/core/requires.f\nrequire src/core/include.f\n" SB-APPEND
   S\" require src/core/checker.f\nrequire src/core/layout-buffer.f\nrequire src/habu/xref.f\n" SB-APPEND
   S\" require src/habu/interpreter.f\nrequire src/compiler/native/publish.f\n" SB-APPEND
   S\" require src/compiler/native/definition.f\n" SB-APPEND
   S\" variable V  256 BUFFER: B  : S ( -- str ) s\" a\" ;\n: W ( -- ) " SB-APPEND
   call SB-APPEND
   S\"  ;\ns\" %/x\" s\" a\" FS:WRITE-ALL\nW\n" SB-APPEND
   s" pol-call.f" SB$ PROGRAM
   s" --check" RUN  UNTOUCHED  1 call GE-EXPECT-RC
   s" the check ends at `W`, which may change which names the source may use"
   call GE-EXPECT-ERR-HAS ;

: LISTEDS ( -- )
   s" S policy-admit" LISTED
   s" policy-seal" LISTED
   s" S provided" LISTED
   s" S 1 XREF-RETIRE-WL" LISTED
   s" 1 XREF-RETIRE-INDEX" LISTED
   s" S [: ;] SOURCE-ROOT:POLICY-ROOT" LISTED
   s" S SOURCE-ROOT:POLICY-ROOT!" LISTED
   s" S [: ;] [: ;] SOURCE-ROOT:POLICY-WITH-ROOT" LISTED
   s" SOURCE-ROOT:PUSHPATH" LISTED
   s" S S SOURCE-ROOT:REQUIRE-HELD" LISTED
   s" S 1 S SOURCE-ROOT:REQUIRE-STORED drop" LISTED
   s" [: true ;] [: ;] SOURCE-INPUT:USE" LISTED
   s" SOURCE-INPUT:RESET" LISTED
   s" B V REQUIRES:POLICY-ROOT!" LISTED
   s" B V REQUIRES:CWD!" LISTED
   s" B V REQUIRES:ENGINE!" LISTED
   s" 1 REQUIRES:CURRENT!" LISTED
   s" S S REQUIRES:MINT drop" LISTED
   s" S 1 REQUIRES:EDGE" LISTED
   s" 1 1 1 REQUIRES:SPAN" LISTED
   s" REQUIRES:PERSIST" LISTED
   s" S REQUIRE-REG:APPEND" LISTED
   s" S REQUIRE-REG:APPEND-FILE" LISTED
   s" 1 REQUIRE-REG:REWIND" LISTED
   s" 1 REQUIRE-REG:TRUNCATE" LISTED
   s" 1 REQUIRE-REG:REMOVE" LISTED
   s" REQUIRE-REG:PERSIST" LISTED
   s" 1 S REQUIRE-REG:MINT drop" LISTED
   s" REQUIRE-REG:SNAPSHOT" LISTED
   s" REQUIRE-REG:RESTORE" LISTED
   s" V XREF:RETIRE" LISTED
   s" 1 XREF:RETIRE-ABOVE" LISTED
   s" S XREF:UNDEFINE-NAME" LISTED
   s" V XREF:SEAL" LISTED
   s" V XREF:MARK-COPY" LISTED
   s" V XREF:CLEAR-COPY" LISTED
   s" V XREF:MARK-UNITS" LISTED
   s" S true INTERPRETER:PACKAGE-RECORD drop" LISTED
   s" 1 INTERPRETER:PACKAGE-PRIVATE" LISTED
   s" S S 1 1 INTERPRETER:DEF-RECORD" LISTED
   s" S true CHECKER-OVERLAY:NS-ENSURE drop" LISTED
   s" S CHECK:DEFINITION drop" LISTED
   s" S 1 LBUF:TYPED-VARIABLE-NODE" LISTED
   s" NDEFINITION:CHECK-SOURCE drop" LISTED
   s" NDEFINITION:CHECK-DOES-HEAD" LISTED
   s" NDEFINITION:DECLARE-SIG drop" LISTED
   s" NPUB:PUBLISH-PENDING" LISTED
   s" NPUB:PUBLISH-RAW" LISTED
   s" S NPUB:PUBLISH-RAW-COPY" LISTED
   s" 1 NPUB:PUBLISH-PENDING-DEFER" LISTED
   s" S NPUB:PUBLISH-PENDING-COPY" LISTED
   s" 1 NPUB:PUBLISH-PENDING-DOES" LISTED
   s" S true S 1 1 NPUB:IMPORT-PENDING drop" LISTED
   s" S true 1 S 1 1 NPUB:IMPORT-PENDING-DOES drop" LISTED
   s" S true 1 S 1 1 NPUB:IMPORT-PENDING-DEFER drop" LISTED
   s" S true S S 1 1 NPUB:IMPORT-PENDING-COPY drop" LISTED
   s" 1 1 NPUB:IMPORT-ENTRY drop" LISTED
   s" NPUB:UNCOPY" LISTED ;

\ A skipped word that may change which names or files the source may use stops
\ the check, however the program reaches it.
: POLICIES ( -- )
   s" pol-b.f" S\" package VP public : W ( -- n ) 7 ; ;package\n" WRITE
   s" pol-a.f" S\" require %/pol-b.f\n" WRITE
   s" sub/pol-in.f" S\" : IN ( -- n ) 7 ;\n" WRITE
   \ The load accepts X, whose VP:W needs the admission.
   s" pol-use.f" S\" require src/lib/vocabulary.f\nrequire src/lib/fs.f\nrequire %/pol-a.f\nvariable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\nFIX\ns\" VP\" VOCABULARY:ALLOW-PACKAGE\nVOCABULARY:RESTRICT\n: X ( -- n ) VP:W ;\n" PROGRAM
   s" pol-use.f:6:8" s" VOCABULARY:ALLOW-PACKAGE" POLICY-STOPS
   \ The load rejects `+`, which the sealed source may not use.
   s" pol-seal.f" S\" require src/lib/vocabulary.f\nrequire src/lib/fs.f\nrequire %/pol-a.f\nvariable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\ns\" VP\" VOCABULARY:ALLOW-PACKAGE\nFIX\nVOCABULARY:RESTRICT\n: X ( -- n ) 1 2 + ;\n" PROGRAM
   s" pol-seal.f:7:1" s" VOCABULARY:RESTRICT" POLICY-STOPS
   s" pol-root.f" S\" require src/lib/vocabulary.f\nrequire src/lib/fs.f\nrequire %/pol-a.f\nvariable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\nFIX\ns\" %/sub\"\nVOCABULARY:SOURCE-ROOT!\nVOCABULARY:RESTRICT\nrequire pol-in.f\n" PROGRAM
   s" pol-root.f:7:1" s" VOCABULARY:SOURCE-ROOT!" POLICY-STOPS
   s" pol-wrap.f" S\" require src/lib/vocabulary.f\nrequire src/lib/fs.f\nrequire %/pol-a.f\nvariable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: ADMIT ( -- ) s\" VP\" VOCABULARY:ALLOW-PACKAGE ;\nFIX\nADMIT\nVOCABULARY:RESTRICT\n: X ( -- n ) VP:W ;\n" PROGRAM
   s" pol-wrap.f:7:1" s" ADMIT" POLICY-STOPS
   s" pol-export.f" S\" require src/lib/vocabulary.f\nrequire src/lib/fs.f\nrequire %/pol-a.f\nvariable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\npackage PEX public EXPORT VOCABULARY:RESTRICT ;package\nFIX\nPEX:RESTRICT\n" PROGRAM
   s" pol-export.f:7:1" s" PEX:RESTRICT" POLICY-STOPS
   \ Once code that seals is kept, in a does> clause, a cell or a quotation, any
   \ word may run it, so the next skip stops.
   s" pol-does.f" S\" require src/lib/vocabulary.f\nrequire src/lib/fs.f\nrequire %/pol-a.f\nvariable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: MK ( -- ) create does> ( -- ) drop VOCABULARY:RESTRICT ;\nMK Z\nFIX\nZ\n" PROGRAM
   s" pol-does.f:7:1" s" FIX" POLICY-STOPS
   s" pol-tick.f" S\" require src/lib/vocabulary.f\nrequire src/lib/fs.f\nrequire %/pol-a.f\nvariable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\nTYPED-VARIABLE KV [ -- ]\n' VOCABULARY:RESTRICT KV !\n: GO ( -- ) KV @ execute ;\nFIX\nGO\n" PROGRAM
   s" pol-tick.f:8:1" s" FIX" POLICY-STOPS
   s" pol-quote.f" S\" require src/lib/vocabulary.f\nrequire src/lib/fs.f\nrequire %/pol-a.f\nvariable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\nTYPED-VARIABLE KV [ -- ]\n: HOLD-SEAL ( -- ) [: VOCABULARY:RESTRICT ;] KV ! ;\nHOLD-SEAL\nFIX\n" PROGRAM
   s" pol-quote.f:8:1" s" FIX" POLICY-STOPS
   s" pol-imm.f" S\" require src/lib/vocabulary.f\nrequire src/lib/fs.f\nrequire %/pol-a.f\nvariable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: IM ( -- ) VOCABULARY:RESTRICT ; immediate\nFIX\n: X ( -- n ) IM 1 2 + ;\n" PROGRAM
   s" pol-imm.f:7:14" s" IM" POLICY-STOPS
   \ Before a skip the seal runs as in the load.
   s" pol-exact.f" S\" require src/lib/vocabulary.f\nVOCABULARY:RESTRICT\n: X ( -- n ) 1 2 + ;\n" PROGRAM
   s" E-POLICY" s" pol-exact.f:3:18" 70 AGREES
   \ VP's file is reached through pol-a.f alone, so X needs the policy root MOVE takes away.
   s" pol-move.f" S\" require src/core/requires.f\nrequire src/lib/fs.f\nrequire %/pol-a.f\n256 BUFFER: RB  variable RU  variable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: MOVE ( -- ) s\" %/none\" {: s:str :} s STR:DATA RB s STR:LEN BYTE-COPY  s STR:LEN RU !  RB RU REQUIRES:POLICY-ROOT! ;\nFIX\nMOVE\n: X ( -- n ) VP:W ;\n" PROGRAM
   s" pol-move.f:7:1" s" MOVE" POLICY-STOPS
   \ The scope gives AA's symbol number back, and BA takes it.
   s" pol-scope.f" S\" require src/lib/fs.f\nrequire src/core/check-walk.f\nrequire src/habu/verify-source.f\nvariable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\n: CK ( -- ) [: S\\\" : AA ( -- ) policy-seal ;\\n\" VERIFY:SOURCE-BUF-IN-SCOPE ;] CHECK:SCOPED ;\nCK\n: BA ( -- ) V @ drop ;\nFIX\nBA\n: X ( -- n ) 1 ;\n" PROGRAM
   s" --check" RUN  UNTOUCHED  0 PROG$ GE-EXPECT-RC
   \ A checked text whose code is not made keeps nothing, though its quotation seals.
   s" pol-replay.f" S\" require src/lib/fs.f\nrequire src/core/check-walk.f\nrequire src/habu/verify-source.f\n: CK ( -- ) [: S\\\" : AA ( -- ) [: policy-seal ;] drop ;\\n\" VERIFY:SOURCE-BUF-IN-SCOPE ;] CHECK:SCOPED ;\nCK\ns\" %/x\" s\" a\" FS:WRITE-ALL\n: X ( -- n ) 1 ;\n" PROGRAM
   s" --check" RUN  UNTOUCHED  0 PROG$ GE-EXPECT-RC
   \ A token a failed text stored is still there, so the next skip stops.
   s" pol-failed.f" S\" require src/lib/fs.f\nvariable V  : FIX ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL  1 V ! ;\nTYPED-VARIABLE KV [ -- ]\n: T ( -- ) s\" : AA ( -- ) policy-seal ; ' AA KV ! 5 throw\" evaluate-closed ;\n' T catch drop\nFIX\n" PROGRAM
   s" pol-failed.f:6:1" s" FIX" POLICY-STOPS ;

\ A descriptor the check inherited reaches nothing: a `write` to it leaves the
\ file it is open on empty.
: INHERITED ( -- )
   s" held.txt" s" " WRITE
   s" inherited.f" S\" 7 s\" junk\" write drop\n" PROGRAM
   SB-RESET  s" exec '" SB-APPEND  GE-HB$ SB-APPEND  s" ' --check '" SB-APPEND
   PROG$ SB-APPEND  s" ' 7>>'" SB-APPEND  s" held.txt" SPOT$ SB-APPEND  s" '" SB-APPEND
   GE-HB-RESET  s" -c" GE-ARG+  SB$ GE-ARG+
   s" /bin/sh" GE-RUN-ENV
   0 PROG$ GE-EXPECT-RC
   s" held.txt" SPOT$ FS:FILE-SIZE 0<> if
      s" a check wrote to a descriptor it inherited" GE-FAIL
   then ;

\ A routine the program loaded runs as in the load however engine code enters
\ it: a rejection inside it throws, and a `catch` inside it owns the rejection.
: OWNED ( -- )
   s" ownbad.f" S\" : BAD ( -- n ) 1 2 ;\n" WRITE
   s" ownbad2.f" S\" : BAD ( -- n ) 1 2 ;\n: BAD2 ( -- n ) 1 2 ;\n" WRITE
   s" own-x.f" S\" : E ( -- ) s\" : BAD ( -- n ) 1 2 ;\" evaluate-closed  begin again ;\n' E execute\n" PROGRAM
   s" E-MISMATCH" s" own-x.f:2:5" 70 AGREES
   s" own-l.f" S\" : L ( -- ) [: s\" %/ownbad.f\" included ;] catch drop ;\n' L execute\n" PROGRAM
   s" E-MISMATCH" s" ownbad.f:1:18" 0 AGREES
   \ A quotation and a `does>` child the program loaded run at OWN when a step
   \ enters them: Q's quotation leaves 5, Z's run 7, so WRONG is not defined.
   s" a2.f" S\" : Q ( -- [ -- n ] ) [: 5 ;] ;\nQ execute 5 <> [if] : WRONG ( -- n ) ; [then]\n" PROGRAM
   s" " s" " 0 AGREES
   s" a4.f" S\" : MK ( n -- ) create , does> ( -- n ) @ ;\n7 MK Z\n' Z execute 7 <> [if] : WRONG ( -- n ) ; [then]\n" PROGRAM
   s" " s" " 0 AGREES
   \ SQ and E have entry units: a step enters SQ at its xt, TW calls it past
   \ its xt, and E's rejection throws as own-x.f's does.
   s" a6.f" S\" : SQ ( n -- n ) dup * ;\n: TW ( n -- n ) SQ SQ ;\n3 SQ 9 <>  4 ' SQ execute 16 <> or  3 TW 81 <> or [if] : WRONG ( -- n ) ; [then]\n" PROGRAM
   s" " s" " 0 AGREES
   s" own-e.f" S\" : E ( n -- n ) s\" : BAD ( -- n ) 1 2 ;\" evaluate-closed  begin again ;\n1 E drop\n" PROGRAM
   s" E-MISMATCH" s" own-e.f:2:3" 70 AGREES
   \ After the skip what R's run records, the rejection its `catch` owns
   \ included, is not the check's: R0's record is the only one.
   s" mute1.f" S\" require src/lib/fs.f\nrequire src/core/rejection.f\nrequire src/core/exit-status.f\ns\" %/x\" s\" a\" FS:WRITE-ALL\n: R ( -- ) [: s\" E-X\" REJECTION:OPEN  s\" x\" REJECTION:EMIT-STR  EXIT-STATUS:REJECTED REJECTION:STOP ;] catch drop ;\n' R execute\n" LOOSE-PROGRAM
   s" E-MISMATCH" s" mute1.f:1:17" 70 CHECKS
   1 RECORDS=
   \ R's immediate run at READ keeps its record out of the `included` step.
   s" m1sub.f" S\" : BAD ( -- n ) 1 2 ;\ns\" %/x\" s\" a\" FS:WRITE-ALL\n: FOO ( -- ) R ;\n" WRITE
   s" m1.f" S\" require src/lib/fs.f\nrequire src/core/rejection.f\nrequire src/core/exit-status.f\n: R ( -- ) [: s\" E-X\" REJECTION:OPEN  s\" x\" REJECTION:EMIT-STR  EXIT-STATUS:REJECTED REJECTION:STOP ;] catch drop ; immediate\ns\" %/m1sub.f\" included\n: BAD2 ( -- n ) 1 2 ;\n" PROGRAM
   s" E-MISMATCH" s" m1sub.f:1:18" 70 CHECKS
   s" error[E-MISMATCH]: BAD2 ends with" PROG$ GE-EXPECT-ERR-HAS
   2 RECORDS=
   \ The unit runner MYLOAD catches the rejection of the file it reads.
   s" own-hook.f" S\" : MYLOAD ( str str str [ n n -- nominal ] -- ) {: p:str r:str s:str q :} [: 0 s STR:LEN q execute ;] catch drop ;\n' MYLOAD SOURCE-UNIT:USE\ns\" %/ownbad2.f\" included\n" PROGRAM
   s" E-MISMATCH" s" ownbad2.f:1:18" 0 AGREES
   \ MYREAD returns before the file is read, so the check lists both rejections.
   s" own-read.f" S\" : MYREAD ( str -- str ) SOURCE-ROOT:READ-OS ;\n' SOURCE-ROOT:CANON-OS ' MYREAD SOURCE-INPUT:USE\ns\" %/ownbad2.f\" included\n" PROGRAM
   s" E-MISMATCH" s" ownbad2.f:1:18" 70 CHECKS
   2 RECORDS= ;

\ A checker probe's record is its answer to the program, as in the load,
\ however a step reaches the probe: none of BAD's records is a rejection.
: PROBED ( -- )
   s" probe.f" S\" s\" BAD ( n -- str ) \" CHECK! 0<> [if] : WRONG ( -- n ) ; [then]\ns\" BAD ( n -- str ) \" ' CHECK! execute 0<> [if] : WRONG ( -- n ) ; [then]\ns\" BAD ( n -- str ) \" CHECK-CANDIDATE! 0<> [if] : WRONG ( -- n ) ; [then]\ns\" BAD ( n -- str ) \" CHECK-QUIET-CANDIDATE! 0<> [if] : WRONG ( -- n ) ; [then]\n" PROGRAM
   s" --check" RUN  UNTOUCHED  s" E-MISMATCH" s" --> " s" <input>:1:18" 0 GIVES-AT
   3 RECORDS=
   s" --load" RUN  s" E-MISMATCH" s" --> " s" <input>:1:18" 0 GIVES-AT
   3 RECORDS= ;

\ A record a step that defines nothing writes is the program's, as in the load,
\ whether the step returns or throws.
: COUNTS ( -- )
   s" keep.f" S\" require src/core/rejection.f\ns\" E-PROG\" REJECTION:OPEN  s\" the program says so\" REJECTION:EMIT-STR  REJECTION:KEEP\n" PROGRAM
   s" --check" RUN  UNTOUCHED  0 PROG$ GE-EXPECT-RC
   S\" error[E-PROG]: the program says so\n" PROG$ GE-EXPECT-ERR-HAS
   1 RECORDS=
   s" --load" RUN  0 PROG$ GE-EXPECT-RC
   S\" error[E-PROG]: the program says so\n" PROG$ GE-EXPECT-ERR-HAS
   1 RECORDS=
   s" stop.f" S\" require src/core/rejection.f\ns\" E-PROG\" REJECTION:OPEN  s\" the program says so\" REJECTION:EMIT-STR  3 REJECTION:STOP\n" PROGRAM
   s" --check" RUN  UNTOUCHED  3 PROG$ GE-EXPECT-RC
   1 RECORDS=
   s" --load" RUN  3 PROG$ GE-EXPECT-RC
   1 RECORDS= ;

\ Checks the program with `--json`, each of whose records is one line of
\ standard output, a JSON object.
: RUN-JSON ( -- )
   GE-HB-RESET  s" --check" GE-ARG+  s" --json" GE-ARG+  PROG$ GE-ARG+
   GE-HB$ GE-RUN-ENV  UNTOUCHED ;

: FACT$ ( -- str ) S\" {\"fact\":" ;

: USE$ ( -- str ) S\" {\"fact\":\"use\"" ;

\ What a line of a check with `--json` is: a use, another fact, or a record.
ENUM line DERIVE eq record fact use ;ENUM
: LINE-KIND ( str -- line ) {: line:str :}
   line USE$ STR:STARTS-WITH? if LINE-USE exit then
   line FACT$ STR:STARTS-WITH? if LINE-FACT else LINE-RECORD then ;

\ The line k, from 0, of those of a kind; empty past the last.
: LINE$ ( n line -- str ) {: k:n kind:line :}
   GT-OUT$ {: err:str :}
   k 0 begin
      err 10 rot STR:SPLIT-NEXT {: line:str next:n more:bool :}
      line LINE-KIND kind LINE-EQ if
         dup 0= if drop line exit then
         1-
      then
      next more 0=
   until 2drop s" " ;

\ Record k, from 0; its line is one JSON value or JSON:PARSE throws.
: RECORD ( n -- JSON:value ) LINE-RECORD LINE$ JSON:PARSE ;

: REQUIRE ( bool -- ) 0= if PROG$ GE-FAIL then ;

: USES ( -- n ) GT-OUT$ USE$ STR:COUNT-SUB ;

\ The facts other than uses.
: FACTS ( -- n ) GT-OUT$ FACT$ STR:COUNT-SUB  USES - ;

\ The run's status and how many records it wrote, each of standard output's lines
\ ended by a line feed.
: JSON-GIVES ( n n -- ) {: records:n rc:n :}
   rc PROG$ GE-EXPECT-RC
   GT-OUT$ S\" \n" STR:COUNT-SUB  FACTS - USES -  records = REQUIRE
   GT-OUT$ S\" }\n" STR:ENDS-WITH? REQUIRE ;

\ Record k's severity and code.
: CODED ( n str str -- ) {: k:n sev:str code:str :}
   k RECORD {: v :}
   v s" severity" sev JSON:MEMBER= REQUIRE
   v s" code" code JSON:MEMBER= REQUIRE ;

\ Record k's place: what its path ends with, its line and its token's first byte.
: PLACED ( n str n n -- ) {: k:n file:str line:n at:n :}
   k RECORD {: v :}
   v s" file" JSON:GET [: file STR:ENDS-WITH? ;] JSON:WITH-STRING REQUIRE
   v s" line" JSON:GET JSON:>N line = REQUIRE
   v s" byte_start" JSON:GET JSON:>N at = REQUIRE ;

: HOLDS ( n str str -- ) {: k:n name:str part:str :}
   k RECORD name JSON:GET [: part STR:CONTAINS? ;] JSON:WITH-STRING REQUIRE ;

: JSONS ( -- )
   s" json-two.f" S\" : A ( -- n ) 1 2 ;\n: B ( -- n ) 1 2 ;\n" PROGRAM
   RUN-JSON  3 70 JSON-GIVES
   0 s" error" s" E-MISMATCH" CODED  0 s" /json-two.f" 1 15 PLACED
   1 s" error" s" E-MISMATCH" CODED  1 s" /json-two.f" 2 34 PLACED
   2 s" error" s" E-CHECK-REJECTED" CODED
   \ W's effect holds a cell `catch` may have overwritten, which no effect says.
   s" json-warn.f" S\" defer D ( -- n )\n: W [: D ;] catch ;\n" PROGRAM
   RUN-JSON  1 0 JSON-GIVES
   0 s" warning" s" W-EFFECT-NOT-RECORDED" CODED  0 s" /json-warn.f" 2 19 PLACED
   s" json-q.f" S\" : Q ( -- ) ;\n" WRITE
   s" json-stop.f" S\" require src/lib/fs.f\ns\" %/x\" s\" a\" FS:WRITE-ALL : A ( -- n ) 1 2 ;\nrequire json-q.f\n" PROGRAM
   RUN-JSON  2 70 JSON-GIVES
   0 s" error" s" E-MISMATCH" CODED
   1 s" error" s" E-CHECK-STOPPED" CODED
   1 s" message" s" the check ends at `require`" HOLDS
   s" json-throw.f" S\" 1 drop\n-5000 throw\n" PROGRAM
   RUN-JSON  1 85 JSON-GIVES
   0 s" error" s" E-THROW" CODED  0 s" /json-throw.f" 2 13 PLACED
   \ A name holds a quote and a byte that is no UTF-8, its line a control byte.
   s" json-odd.f" S\" : A\"\xFFb ( -- n ) 1 2 ; \x01\n" PROGRAM
   RUN-JSON  2 70 JSON-GIVES
   0 s" error" s" E-MISMATCH" CODED  0 s" /json-odd.f" 1 18 PLACED
   0 s" message" S\" A\"\xEF\xBF\xBDb ends" HOLDS
   0 s" source_line" S\" ; \x01" HOLDS
   s" json-good.f" S\" : G ( -- n ) 1 ;\n" PROGRAM
   RUN-JSON  0 0 JSON-GIVES ;

\ Record k is a warning that the program ends itself with status rc at the
\ token at byte at of line.
: ENDED-AT ( n n n n -- ) {: k:n rc:n line:n at:n :}
   k s" warning" s" W-CHECK-ENDED" CODED  k PROG$ FS:BASENAME line at PLACED
   SB-RESET  s" the program ends itself here with status " SB-APPEND  rc FMT:SB-U
   s" , so nothing after it is checked" SB-APPEND
   k s" message" SB$ HOLDS ;

\ What the program writes on standard error stays there, and no line of the
\ check's is glued to it.
: JSON-TEXTS ( -- )
   s" json-err.f" S\" : T ( -- ) 2 s\" half\" write drop ;\nT\n: A ( -- n ) 1 2 ;\n" PROGRAM
   RUN-JSON  2 70 JSON-GIVES
   0 s" error" s" E-MISMATCH" CODED  0 s" /json-err.f" 3 52 PLACED
   GT-ERR$ s" half" STR:= REQUIRE
   s" json-die.f" S\" s\\\" one\\ntwo\" 3 die\n: A ( -- n ) 1 2 ;\n" PROGRAM
   RUN-JSON  1 3 JSON-GIVES  0 3 1 16 ENDED-AT
   GT-ERR$ S\" one\ntwo\n" STR:= REQUIRE
   s" json-die-end.f" S\" s\\\" one\\ntwo\" 3 die\n\\ nothing is left\n" PROGRAM
   RUN-JSON  0 3 JSON-GIVES
   GT-ERR$ S\" one\ntwo\n" STR:= REQUIRE
   \ The count follows what the end left: the load rejects A, so it exits 70.
   s" json-die-rej.f" S\" : A ( -- n ) 1 2 ;\ns\" \" 3 die\n: B ( -- n ) 1 2 ;\n" PROGRAM
   RUN-JSON  3 70 JSON-GIVES
   1 3 2 26 ENDED-AT  2 s" error" s" E-CHECK-REJECTED" CODED ;

\ The same end without `--json`.
: ENDS-ITSELF ( -- )
   s" ends-mid.f" S\" : Q ( -- ) s\" bye\" 3 die ;\nQ\n: A ( -- n ) 1 ;\n" PROGRAM
   s" --check" RUN  3 PROG$ GE-EXPECT-RC
   s" warning[W-CHECK-ENDED]: the program ends itself here with status 3, so nothing after it is checked" PROG$ GE-EXPECT-ERR-HAS
   s" /ends-mid.f:2:1" PROG$ GE-EXPECT-ERR-HAS
   s" ends-last.f" S\" : Q ( -- ) s\" bye\" 3 die ;\nQ\n" PROGRAM
   s" --check" RUN  3 PROG$ GE-EXPECT-RC
   GT-ERR$ S\" bye\n" STR:= REQUIRE ;

\ The check's lines are JSON on its descriptor whatever the program sets.
: JSON-HOLDS ( -- )
   s" json-off.f" S\" false REJECTION:JSON!\n2 REJECTION:FD!\n: A ( -- n ) 1 2 ;\nREJECTION:CAPTURE\n: B ( -- n ) 1 2 ;\nREJECTION:BUFFER-OFF\n: C ( -- n ) 1 2 ;\n" PROGRAM
   RUN-JSON  4 70 JSON-GIVES
   0 s" /json-off.f" 3 53 PLACED  1 s" /json-off.f" 5 90 PLACED
   2 s" /json-off.f" 7 130 PLACED  3 s" error" s" E-CHECK-REJECTED" CODED
   GT-ERR$ STR:LEN 0= REQUIRE
   \ A record a word of the program's captures has the form the program reads.
   s" json-own.f" S\" : BAD ( -- ) s\" : X ( -- n ) 1 2 ;\" evaluate-closed ;\n: W ( -- bool ) REJECTION:CAPTURE [: BAD ;] catch drop REJECTION:BUFFER$ s\" error[\" STR:STARTS-WITH? REJECTION:BUFFER-OFF ;\nfalse REJECTION:JSON!\nW 0= [if] no-such-word [then]\n: A ( -- n ) 1 2 ;\n" PROGRAM
   RUN-JSON  2 70 JSON-GIVES
   0 s" error" s" E-MISMATCH" CODED
   \ The program ends on a rejection it captured as prose.
   s" json-fatal.f" S\" : W ( -- ) REJECTION:CAPTURE s\" E-MINE\" REJECTION:OPEN 70 REJECTION:END ;\nfalse REJECTION:JSON!\nW\n" PROGRAM
   RUN-JSON  1 70 JSON-GIVES
   0 s" error" s" E-CHECK-REJECTED" CODED  0 s" /json-fatal.f" 3 96 PLACED
   GT-ERR$ s" error[E-MINE]" STR:STARTS-WITH? REQUIRE ;

\ A load or a fault in a word's run stands at the token that runs the word, with
\ `--check` and without.
: PLACED-RUN ( str str str str n str -- )
   {: name:str text:str code:str place:str rc:n label:str :}
   name text PROGRAM
   code place rc AGREES
   label PROG$ GE-EXPECT-ERR-HAS ;

: PLACED-RUNS ( -- )
   s" run-missing.f" S\" : LOADS ( -- ) s\" nothing.f\" included ;\nLOADS\n" s" E-MISSING-SOURCE" s" run-missing.f:2:1" 70
   s" this word's run looked for the file" PLACED-RUN
   RUN-JSON  2 70 JSON-GIVES
   2 LINE-FACT LINE$ JSON:PARSE {: missing :}
   missing s" outcome" s" missing" JSON:MEMBER= REQUIRE
   missing s" byte_start" JSON:GET JSON:>N 40 = REQUIRE
   s" run-dir.f" S\" : LOADS ( -- ) s\" sub\" included ;\nLOADS\n" s" E-UNREADABLE-SOURCE" s" run-dir.f:2:1" 74
   s" this word's run looked for the file" PLACED-RUN
   s" run-fault.f" S\" : BAD ( -- ) NULL-PTR c@ drop ;\nBAD\n" s" E-MEMORY-FAULT" s" run-fault.f:2:1" 110
   S\" this faulted\n  = address: 0x0000000000000000\n  = in: BAD\n" PLACED-RUN
   RUN-JSON  1 110 JSON-GIVES  0 s" /run-fault.f" 2 32 PLACED
   s" run-deep.f" S\" : DEEP ( -- n ) recurse 1 + ;\nDEEP drop\n" s" E-STACK-BOUNDS" s" run-deep.f:2:1" 102
   s" help: give a recursion an exit, or keep fewer values on the stack" PLACED-RUN
   \ `drop` is left.
   RUN-JSON  2 102 JSON-GIVES  0 s" /run-deep.f" 2 30 PLACED  1 102 2 30 ENDED-AT ;

\ The test's root as the check names it, canonical: the first fact is the file of
\ the program, which lies right under the root.
: ROOT-NAMED$ ( -- str )
   0 LINE-FACT LINE$ {: line:str :}
   S\" {\"fact\":\"file\",\"file\":\"" STR:LEN {: at:n :}
   line 34 at STR:SPLIT-NEXT 2drop {: path:str :}
   path STR:DATA  path STR:LEN PROG-U @ GT-ROOT STR:LEN - -  >str ;

\ Line k of a kind is text, which spells a quote `'` and the root `%`.
: LINE= ( n line str -- ) {: k:n kind:line text:str :}
   ROOT-NAMED$ {: root:str :}
   GE-SRC-RESET
   text STR:LEN 0 ?do
      text STR:DATA i + c@ {: ch:n :}
      ch 37 = if root GE-SRC+ else
      ch 39 = if 34 GE-SRC-C else ch GE-SRC-C then then
   loop
   k kind LINE$  GE-SRC-BUF GE-SRC-U @ >str  STR:= REQUIRE ;

: FACT= ( n str -- ) {: k:n text:str :} k LINE-FACT text LINE= ;

\ Fact k is the file name under the root, size bytes read from the disk, whose
\ two times one write set.
: DISK-FACT ( n str n -- ) {: k:n name:str size:n :}
   k LINE-FACT LINE$ JSON:PARSE {: v :}
   v s" fact" s" file" JSON:MEMBER= REQUIRE
   v s" file" JSON:GET [: name STR:ENDS-WITH? ;] JSON:WITH-STRING REQUIRE
   v s" source" s" disk" JSON:MEMBER= REQUIRE
   v s" size" JSON:GET JSON:>N size = REQUIRE
   v s" mtime_sec" JSON:GET JSON:>N  v s" ctime_sec" JSON:GET JSON:>N = REQUIRE
   v s" mtime_ns" JSON:GET JSON:>N  v s" ctime_ns" JSON:GET JSON:>N = REQUIRE ;

\ Every file read is a fact as its reading starts, a loader act's operand with
\ it, and an act that finds its file held reads none.
: READ-FACTS ( -- )
   s" fact-dep.f" S\" : D ( -- n ) 1 ;\n" WRITE
   s" fact-reads.f" S\" require fact-dep.f\nrequire fact-dep.f\n" PROGRAM
   RUN-JSON  0 0 JSON-GIVES  FACTS 5 = REQUIRE
   0 s" /fact-reads.f" 38 DISK-FACT
   1 s" {'fact':'load','in':'%/fact-reads.f','byte_start':8,'byte_end':18,'path':'%/fact-dep.f','outcome':'read'}" FACT=
   2 s" /fact-dep.f" 17 DISK-FACT
   3 s" {'fact':'definition','kind':':','class':'word','word':'D','decl_visit':2,'decl_name':'d','package':'','visibility':'global','effect':'-- n','file':'%/fact-dep.f','byte_start':2,'byte_end':3}" FACT=
   4 s" {'fact':'load','in':'%/fact-reads.f','byte_start':27,'byte_end':37,'path':'%/fact-dep.f','outcome':'held'}" FACT= ;

\ An act the loader rejects tells the paths it looked for, the program's
\ directory first and the engine's root after it, or the one it cannot read.
: UNREAD-FACTS ( -- )
   s" fact-none.f" S\" require fact-gone.f\n" PROGRAM
   RUN-JSON  2 70 JSON-GIVES  FACTS 3 = REQUIRE
   1 s" {'fact':'load','in':'%/fact-none.f','byte_start':8,'byte_end':19,'path':'%/fact-gone.f','outcome':'missing'}" FACT=
   2 LINE-FACT LINE$ JSON:PARSE s" outcome" s" missing" JSON:MEMBER= REQUIRE
   s" fact-unread.f" S\" require /\n" PROGRAM
   RUN-JSON  2 70 JSON-GIVES  FACTS 2 = REQUIRE
   1 s" {'fact':'load','in':'%/fact-unread.f','byte_start':8,'byte_end':9,'path':'/','outcome':'unread'}" FACT= ;

\ Fact k is a definition with these members, its token at byte at.
: DEFINES ( n str str str str n -- )
   {: k:n kind:str class:str word:str effect:str at:n :}
   k LINE-FACT LINE$ JSON:PARSE {: v :}
   v s" kind" kind JSON:MEMBER= REQUIRE
   v s" class" class JSON:MEMBER= REQUIRE
   v s" word" word JSON:MEMBER= REQUIRE
   v s" effect" effect JSON:MEMBER= REQUIRE
   v s" byte_start" JSON:GET JSON:>N at = REQUIRE ;

: KIND-FACTS ( -- )
   s" fact-kinds.f" S\" : MK ( n -- ) create , does> ( -- n ) @ ;\npackage P\npublic\n: W ( n -- n ) 1+ ;\n7 constant K\nprivate\nvariable V\nSUMTYPE sh VARIANT ci n ;VARIANT ;SUMTYPE\nDEFTYPE CT\n5 MK FIVE\nEXPORT MK\n;package\n: GEN ( -- ) s\" MADE\" EFFECT:EMPTY EFFECT:N EFFECT:OUT define-word 4 literal postpone ; ;\nENUM en er ;ENUM\nSTRUCTURE pr FIELD x n ;STRUCTURE\nMUTUAL ma STRUCTURE ma FIELD x ^ma ;STRUCTURE ;MUTUAL\nGEN\nrequire src/lib/ffi-abi.f\nPROCESS-SYMBOLS\nFUNCTION: GP getpid ( -- i32 ) ;FUNCTION\n" PROGRAM
   RUN-JSON  0 0 JSON-GIVES  FACTS 19 = REQUIRE
   1 s" {'fact':'definition','kind':':','class':'word','word':'MK','decl_visit':1,'decl_name':'mk','package':'','visibility':'global','effect':'n --','file':'%/fact-kinds.f','byte_start':2,'byte_end':4}" FACT=
   2 s" {'fact':'definition','kind':':','class':'word','word':'W','decl_visit':1,'decl_name':'w','package':'p','visibility':'public','effect':'n -- n','file':'%/fact-kinds.f','byte_start':61,'byte_end':62}" FACT=
   3 s" {'fact':'definition','kind':'constant','class':'constant','word':'K','decl_visit':1,'decl_name':'k','package':'p','visibility':'public','effect':'-- n','file':'%/fact-kinds.f','byte_start':90,'byte_end':91}" FACT=
   4 s" {'fact':'definition','kind':'variable','class':'storage','word':'V','decl_visit':1,'decl_name':'v','package':'p','visibility':'private','effect':'-- ^a','file':'%/fact-kinds.f','byte_start':109,'byte_end':110}" FACT=
   5 s" {'fact':'definition','kind':'VARIANT','class':'constructor','word':'ci','decl_visit':1,'decl_name':'sh-ci','package':'p','visibility':'private','effect':'n -- p:sh','file':'%/fact-kinds.f','byte_start':130,'byte_end':132}" FACT=
   6 s" {'fact':'definition','kind':'DEFTYPE','class':'word','word':'>CT','decl_visit':1,'decl_name':'>ct','package':'p','visibility':'private','effect':'n -- p:ct','file':'%/fact-kinds.f','byte_start':161,'byte_end':163}" FACT=
   7 s" {'fact':'definition','kind':'DEFTYPE','class':'word','word':'CT>N','decl_visit':1,'decl_name':'ct>n','package':'p','visibility':'private','effect':'p:ct -- n','file':'%/fact-kinds.f','byte_start':161,'byte_end':163}" FACT=
   8 s" {'fact':'definition','kind':'MK','class':'storage','word':'FIVE','decl_visit':1,'decl_name':'five','package':'p','visibility':'private','effect':'-- n','file':'%/fact-kinds.f','byte_start':169,'byte_end':173}" FACT=
   9 s" {'fact':'definition','kind':'EXPORT','class':'export','word':'MK','decl_visit':1,'decl_name':'mk','package':'p','visibility':'private','effect':'n --','file':'%/fact-kinds.f','byte_start':181,'byte_end':183}" FACT=
   10 s" :" s" word" s" GEN" s" --" 195 DEFINES
   11 s" ENUM" s" constructor" s" er" s" -- en" 288 DEFINES
   12 s" STRUCTURE" s" word" s" PR:MAKE" s" n -- pr" 310 DEFINES
   13 s" STRUCTURE" s" word" s" PR:UNMAKE" s" pr -- n" 310 DEFINES
   14 s" MUTUAL" s" word" s" MA:MAKE" s" ^ma -- ma" 334 DEFINES
   15 s" MUTUAL" s" word" s" MA:UNMAKE" s" ma -- ^ma" 334 DEFINES
   16 s" GEN" s" word" s" MADE" s" -- n" 388 DEFINES
   18 s" FUNCTION:" s" word" s" GP" s" -- n" 444 DEFINES ;

\ Later text may use A, whose record the rejection withdrew, by the effect it states.
: REJECTED-FACTS ( -- )
   s" fact-rej.f" S\" : A ( -- n ) 1 2 ;\n: B ( -- n ) 1 ;\n" PROGRAM
   RUN-JSON  2 70 JSON-GIVES  FACTS 3 = REQUIRE
   1 s" {'fact':'definition','kind':':','class':'word','word':'A','decl_visit':1,'decl_name':'a','package':'','visibility':'global','effect':'-- n','file':'%/fact-rej.f','byte_start':2,'byte_end':3}" FACT=
   2 s" {'fact':'definition','kind':':','class':'word','word':'B','decl_visit':1,'decl_name':'b','package':'','visibility':'global','effect':'-- n','file':'%/fact-rej.f','byte_start':21,'byte_end':22}" FACT= ;

\ W does not run, so every step after it runs with standard error muted; >CT's
\ line is written within DEFTYPE's.
: MUTED-FACTS ( -- )
   s" fact-w.f" S\" require src/lib/fs.f\n: W ( -- ) s\" %/x\" s\" a\" FS:WRITE-ALL ;\n" WRITE
   s" fact-muted.f" S\" require fact-w.f\nW\n: L ( -- n ) 1 ;\nDEFTYPE CT\n" PROGRAM
   RUN-JSON  0 0 JSON-GIVES  FACTS 8 = REQUIRE
   5 s" {'fact':'definition','kind':':','class':'word','word':'L','decl_visit':1,'decl_name':'l','package':'','visibility':'global','effect':'-- n','file':'%/fact-muted.f','byte_start':21,'byte_end':22}" FACT=
   6 s" {'fact':'definition','kind':'DEFTYPE','class':'word','word':'>CT','decl_visit':1,'decl_name':'>ct','package':'','visibility':'global','effect':'n -- ct','file':'%/fact-muted.f','byte_start':44,'byte_end':46}" FACT=
   7 s" {'fact':'definition','kind':'DEFTYPE','class':'word','word':'CT>N','decl_visit':1,'decl_name':'ct>n','package':'','visibility':'global','effect':'ct -- n','file':'%/fact-muted.f','byte_start':44,'byte_end':46}" FACT= ;

: JSON-STDIN ( -- )
   GE-HB-RESET  s" --check" GE-ARG+  s" --json" GE-ARG+
   GE-HB$ S\" : A ( -- n ) 1 2 ;\n" GE-RUN-STDIN
   2 70 JSON-GIVES
   0 s" error" s" E-MISMATCH" CODED  0 s" <input>" 1 15 PLACED
   1 s" error" s" E-CHECK-REJECTED" CODED ;

\ Adds to GE-SRC-BUF the frame of a path and the text that stands in for its file's.
: FRAME+ ( str str -- ) {: path:str text:str :}
   path STR:LEN GE-SRC-U+  GE-SRC-SP  text STR:LEN GE-SRC-U+  GE-SRC-LF
   path GE-SRC+  text GE-SRC+ ;

\ Checks the program by route, `--load` or empty, over the frames in GE-SRC-BUF.
: RUN-FRAMED ( str -- ) {: route:str :}
   GE-HB-RESET  s" --check" GE-ARG+  s" --overlay" GE-ARG+
   route STR:LEN 0<> if route GE-ARG+ then
   PROG$ GE-ARG+  GE-HB$ GE-SRC-BUF GE-SRC-U @ >str GE-RUN-STDIN ;

\ Names the program without writing its file.
: UNSAVED ( str -- )
   PROG-BUF GT-PATH PROG-U ! ;

\ The check over the frames in GE-SRC-BUF gives the same by both routes.
: FRAMED-GIVES ( str str n -- ) {: code:str place:str rc:n :}
   s" " RUN-FRAMED  code place rc GIVES
   s" --load" RUN-FRAMED  code place rc GIVES ;

: OVERLAYS ( -- )
   s" over-dep.f" S\" : D ( -- n ) 1 ;\n" WRITE
   s" over.f" S\" require over-dep.f\n: U ( -- n ) D ;\n" PROGRAM
   GE-SRC-RESET
   s" " s" " 0 FRAMED-GIVES
   PROG$ S\" : A ( -- n ) 1 2 ;\n" FRAME+
   s" E-MISMATCH" s" over.f:1:16" 70 FRAMED-GIVES
   GE-SRC-RESET
   s" over-dep.f" SPOT$ S\" : D ( -- n n ) 1 2 ;\n" FRAME+
   s" over-dep.f" SPOT$ S\" : D ( -- n ) 1 ;\n" FRAME+
   s" E-MISMATCH" s" over.f:2:14" 70 FRAMED-GIVES
   \ No disk holds the program or the file it requires.
   s" ghost.f" UNSAVED
   GE-SRC-RESET
   PROG$ S\" require sub/../ghost-dep.f\n: U ( -- n ) GD GD ;\n" FRAME+
   s" ghost-dep.f" SPOT$ S\" : GD ( -- n ) 1 ;\n" FRAME+
   s" E-MISMATCH" s" ghost.f:2:17" 70 FRAMED-GIVES ;

\ A name its step takes back, or the check never knew, has no fact, nor does a
\ later name in the record it had. A rejected `defer` has one without its effect.
: TAKEN-BACK ( -- )
   s" fact-back.f" S\" : TRY ( str -- ) {: s:str :} [: s evaluate-closed ;] catch drop ;\npackage O public : W ( -- n ) 1 ; ;package\npackage P public\ns\" : QA ( -- n ) 1 ; : QB ( -- n ) 2 ; 7 throw\" TRY\nEXPORT O:W\n;package\ns\" 5 constant Q1 undefine Q1\" evaluate\ndefer D1 ( zork -- )\nSTRUCTURE pt DERIVE init FIELD x n FIELD y u8 ;STRUCTURE\n: A ( -- n ) 1 2 ;\n: A true if 1 then ;\n" PROGRAM
   RUN-JSON  5 70 JSON-GIVES  FACTS 7 = REQUIRE
   2 s" :" s" word" s" W" s" -- n" 85 DEFINES
   3 s" EXPORT" s" export" s" O:W" s" -- n" 185 DEFINES
   4 s" {'fact':'definition','kind':'defer','class':'word','word':'D1','decl_visit':1,'decl_name':'d1','package':'','visibility':'global','file':'%/fact-back.f','byte_start':243,'byte_end':245}" FACT=
   5 s" :" s" word" s" A" s" -- n" 317 DEFINES
   6 s" {'fact':'definition','kind':':','class':'word','word':'A','decl_visit':1,'decl_name':'a','package':'','visibility':'global','file':'%/fact-back.f','byte_start':336,'byte_end':337}" FACT= ;

\ What an evaluated text makes before it loads a file waits for the text's end: QA
\ goes with its throw, D stays. GX's record becomes the package's.
: TEXT-FACTS ( -- )
   s" fact-dep.f" S\" : D ( -- n ) 1 ;\n" WRITE
   s" fact-text.f" S\" : TRY ( str -- ) {: s:str :} [: s evaluate-closed ;] catch drop ;\n: ZED ( n n -- ) 2drop ;\n: GENX ( -- ) s\" GX\" EFFECT:EMPTY EFFECT:N EFFECT:OUT define-word 7 throw ;\n: GENC ( -- ) [: GENX ;] catch drop ;\ns\" GENC package ZED ;package\" evaluate\ns\" : QA ( -- n ) 1 ; require fact-dep.f 7 throw\" TRY\ns\" : QB ( -- n ) 1 ; require fact-dep.f : QC ( -- n ) 2 ;\" evaluate\ns\" BEGIN-STRUCTURE bs create BU 8 allot END-STRUCTURE\" evaluate\n" PROGRAM
   RUN-JSON  0 0 JSON-GIVES  FACTS 13 = REQUIRE
   4 s" :" s" word" s" GENC" s" --" 169 DEFINES
   6 s" :" s" word" s" D" s" -- n" 2 DEFINES
   8 s" :" s" word" s" D" s" -- n" 2 DEFINES
   9 s" evaluate" s" word" s" QB" s" -- n" 356 DEFINES
   10 s" evaluate" s" word" s" QC" s" -- n" 356 DEFINES
   11 s" evaluate" s" constant" s" bs" s" -- n" 420 DEFINES
   12 s" evaluate" s" storage" s" BU" s" -- ^a" 420 DEFINES ;

\ A record a word leaves open holds what later steps write to it, the facts
\ between them left out.
: OPEN-RECORD ( -- )
   s" fact-open.f" S\" : R1 ( -- ) create 0 , s\" E-MINE\" REJECTION:OPEN s\" half \" REJECTION:EMIT-STR ;\nR1 FOO\ns\" msg\" REJECTION:EMIT-STR\nREJECTION:HELP s\" helpful\" REJECTION:EMIT-STR\n70 REJECTION:END\n" PROGRAM
   RUN-JSON  1 70 JSON-GIVES  FACTS 3 = REQUIRE
   0 s" error" s" E-MINE" CODED
   0 s" message" s" half msg" HOLDS
   0 s" help" s" helpful" HOLDS
   2 s" R1" s" storage" s" FOO" s" -- ^a" 83 DEFINES ;

\ W does not run, so FOUR's effect is its definer's; BAD's stands for its
\ rejected body.
: EFFECT-FACTS ( -- )
   s" fact-effect.f" S\" require fact-w.f\n: MK ( n -- ) create , does> ( -- n ) @ ;\npackage P public\nW\n8 MK FOUR\n: BAD ( -- n ) 1 2 ;\n;package\npackage Q public\nEXPORT P:FOUR\nEXPORT P:BAD\n;package\n" PROGRAM
   RUN-JSON  2 70 JSON-GIVES  FACTS 10 = REQUIRE
   6 s" MK" s" storage" s" FOUR" s" -- n" 83 DEFINES
   7 s" :" s" word" s" BAD" s" -- n" 90 DEFINES
   8 s" EXPORT" s" export" s" P:FOUR" s" -- n" 142 DEFINES
   9 s" EXPORT" s" export" s" P:BAD" s" -- n" 156 DEFINES ;

\ The kind is the word of the step that made the name, whatever token stands
\ before the name or whatever word it is spelled like.
: STEP-FACTS ( -- )
   s" fact-steps.f" S\" SUMTYPE s2 VARIANT ( two ) two n ;VARIANT ;SUMTYPE\ns\" ENUM en r1 ;ENUM\" evaluate\n: EN ( -- ) s\" ENUM eo r2 ;ENUM\" evaluate-closed ;\n7 constant SEVEN EN\n: GEN ( -- ) s\" MADE\" EFFECT:EMPTY EFFECT:N EFFECT:OUT define-word 4 literal postpone ; ;\nBEGIN-STRUCTURE bs GEN CELL +FIELD bs.a END-STRUCTURE\npackage P\n: BEGIN-STRUCTURE ( -- ) create 0 , ;\nBEGIN-STRUCTURE FOO\n: SUMTYPE ( -- ) s\" ENUM ep r3 ;ENUM\" evaluate-closed ;\nSUMTYPE\n;package\n" PROGRAM
   RUN-JSON  0 0 JSON-GIVES  FACTS 14 = REQUIRE
   1 s" VARIANT" s" constructor" s" two" s" n -- s2" 27 DEFINES
   2 s" evaluate" s" constructor" s" r1" s" -- en" 72 DEFINES
   5 s" EN" s" constructor" s" r2" s" -- eo" 149 DEFINES
   7 s" BEGIN-STRUCTURE" s" constant" s" bs" s" -- n" 258 DEFINES
   8 s" GEN" s" word" s" MADE" s" -- n" 261 DEFINES
   11 s" BEGIN-STRUCTURE" s" storage" s" FOO" s" -- ^a" 360 DEFINES
   13 s" SUMTYPE" s" constructor" s" r3" s" -- p:ep" 420 DEFINES ;

variable PRIMS-U                        \ how many bytes of prims.f PRIMS holds
create PRIMS 131072 allot
: PRIMS-READ ( -- )
   s" src/habu/prims.f" PRIMS 131072 FS:READ-ALL PRIMS-U ! ;

\ The member k of a use as digits, after the mark c.
: NUM+ ( JSON:value str n -- ) {: v k:str c:n :}
   c GE-SRC-C  v k JSON:GET JSON:>N GE-SRC-U+ ;

\ Adds a record's code; a line that is no JSON object throws here.
: CODE+ ( str -- ) {: line:str :}
   line JSON:PARSE {: v :}
   v JSON:OBJECT? REQUIRE
   line LINE-KIND LINE-RECORD LINE-EQ 0= if exit then
   32 GE-SRC-C  v s" code" JSON:GET [: GE-SRC+ ;] JSON:WITH-STRING ;

: CODES$ ( -- str )
   GE-SRC-RESET
   GT-OUT$ {: out:str :}
   0 begin out 10 rot STR:SPLIT-NEXT {: line:str next:n more:bool :}
      line STR:LEN 0<> if line CODE+ then
   next more 0= until drop
   GE-SRC-BUF GE-SRC-U @ >str ;

\ Checks text after BAD, which a rejection leaves, MINE, which one of its own
\ with the same status leaves, CATCHES, which catches BAD's, and FAULTS: the
\ run's status and its records in order.
: CATCH-GIVES ( str n str -- ) {: text:str rc:n want:str :}
   s" catches.f" PROG-BUF GT-PATH PROG-U !
   s" catches.f" S\" : BAD ( -- ) s\" : X ( -- n ) nope ;\" evaluate-closed ;\n: MINE ( -- ) s\" E-MINE\" REJECTION:OPEN 70 REJECTION:STOP ;\n: CATCHES ( -- ) [: BAD ;] catch drop ;\n: FAULTS ( -- ) NULL-PTR c@ drop ;\n" text WRITE-LED
   RUN-JSON  rc PROG$ GE-EXPECT-RC
   CODES$ {: got:str :}
   got want STR:= 0= if got GE-FAIL then ;

\ A run that returns has told none of its records; one that fails tells all of
\ them, those the program had caught before too, in order.
: CAUGHTS ( -- )
   s\" CATCHES\n" 0 s" " CATCH-GIVES
   s\" : T ( -- ) CATCHES BAD ;\nT\n" 70 s"  E-UNDEFINED E-UNDEFINED E-CHECK-REJECTED" CATCH-GIVES
   s\" : T ( -- ) CATCHES s\" E-THREE\" REJECTION:OPEN 3 REJECTION:STOP ;\nT\n" 3 s"  E-UNDEFINED E-THREE" CATCH-GIVES
   s\" : T ( -- ) ['] BAD catch ['] MINE catch drop throw ;\nT\n" 70 s"  E-UNDEFINED E-MINE E-CHECK-REJECTED" CATCH-GIVES
   s\" : T ( -- ) [: BAD ;] [: ['] MINE catch drop ;] finally ;\nT\n" 70
   s"  E-UNDEFINED E-MINE E-CHECK-REJECTED" CATCH-GIVES
   \ A run that returns in one that fails, and one that fails in one that
   \ returns, of a text and of a file.
   s\" : T ( -- ) ['] MINE catch drop s\" CATCHES\" evaluate-closed BAD ;\nT\n" 70
   s"  E-MINE E-UNDEFINED E-CHECK-REJECTED" CATCH-GIVES
   s\" : T ( -- ) CATCHES BAD ;\n: U ( -- ) [: s\" T\" evaluate-closed ;] catch drop ;\nU\n" 0 s" " CATCH-GIVES
   s" caught-bad.f" S\" CATCHES\nMINE\n" WRITE
   s\" : T ( -- ) s\" caught-bad.f\" included ;\nT\n" 70 s"  E-MINE E-CHECK-REJECTED" CATCH-GIVES
   s\" : T ( -- ) [: s\" caught-bad.f\" included ;] catch drop ;\nT\n" 0 s" " CATCH-GIVES
   \ A probe the program calls, and words of its own the loader and the
   \ compiler call.
   s\" s\" X ( n -- str ) \" CHECK! drop\n" 0 s" " CATCH-GIVES
   s" caught-dep.f" S\" : DEP ( -- ) ;\n" WRITE
   s\" : MYREAD ( str -- str ) ['] FAULTS catch drop SOURCE-ROOT:READ-OS ;\n' SOURCE-ROOT:CANON-OS ' MYREAD SOURCE-INPUT:USE\ninclude caught-dep.f\n" 0 s" " CATCH-GIVES
   s\" : R ( -- ) ['] FAULTS catch drop ; immediate\n: T ( -- ) R ;\n" 0 s" " CATCH-GIVES
   \ A warning waits for nothing.
   s\" : T ( -- ) CATCHES s\" defer D ( -- n ) : W [: D ;] catch ;\" evaluate-closed ;\nT\n" 0
   s"  W-EFFECT-NOT-RECORDED" CATCH-GIVES ;

\ A fault has one record once it leaves the code that could catch it.
: FAULTS-LEAVE ( -- )
   s\" : T ( -- ) ['] FAULTS catch drop ;\nT\n" 0 s" " CATCH-GIVES
   s\" : T ( -- ) ['] FAULTS catch CATCHES throw ;\nT\n" 110 s"  E-UNDEFINED E-MEMORY-FAULT" CATCH-GIVES
   1 RECORD s" notes" JSON:GET s" in" s" FAULTS" JSON:MEMBER= REQUIRE
   s\" : T ( -- ) REJECTION:CAPTURE FAULTS ;\nT\n" 110 s"  E-MEMORY-FAULT" CATCH-GIVES
   s\" : T ( -- ) false REJECTION:JSON! REJECTION:CAPTURE 1 REJECTION:QUIET! FAULTS ;\nT\n" 110
   s"  E-MEMORY-FAULT" CATCH-GIVES
   \ Under a nearer catch the record stands at the running step.
   s\" : T ( -- ) [: FAULTS ;] [: ;] finally ;\nT\n" 110 s"  E-MEMORY-FAULT" CATCH-GIVES
   0 s" label" s" this faulted" HOLDS  0 s" token" s" T" HOLDS
   \ Two faults, the first thrown on: its address and word are the second's.
   s\" : DEEPER ( -- ) NULL-PTR 8 + c@ drop ;\n: T ( -- ) ['] FAULTS catch ['] DEEPER catch drop throw ;\nT\n" 110
   s"  E-MEMORY-FAULT" CATCH-GIVES
   0 RECORD s" notes" JSON:FIND MATCH option none OF ENDOF some OF drop PROG$ GE-FAIL ENDOF ;MATCH
   \ One whose text the program read, and one the text's own reader took first.
   s\" require src/lib/reason.f\n: T ( -- ) ['] FAULTS catch dup REASON:TEXT$ drop CATCHES throw ;\nT\n" 110
   s"  E-UNDEFINED E-MEMORY-FAULT" CATCH-GIVES
   1 s" message" s" , in FAULTS" HOLDS
   s\" : T ( -- ) s\" FAULTS\" evaluate-closed ;\nT\n" 110 s"  E-MEMORY-FAULT" CATCH-GIVES
   s\" require src/lib/reason.f\n: T ( -- ) ['] FAULTS catch {: e:n :} e REASON:TEXT$ e REASON:THROW ;\nT\n" 110
   s"  E-MEMORY-FAULT" CATCH-GIVES
   \ A run that returned took its record of the fault with it.
   s\" require src/lib/reason.f\nvariable E\n: IN ( -- ) [: s\" FAULTS\" evaluate-closed ;] catch E ! ;\n: T ( -- ) s\" IN\" evaluate-closed s\" lost\" E @ REASON:THROW ;\nT\n" 110
   s"  E-MEMORY-FAULT" CATCH-GIVES
   s\" require src/lib/reason.f\n: T ( -- ) ['] FAULTS catch {: e:n :} e REASON:TEXT$ e REASON:THROW ;\n: U ( -- ) s\" T\" evaluate-closed ;\nU\n" 110
   s"  E-MEMORY-FAULT" CATCH-GIVES
   \ The program's own throw of the code is no fault.
   s\" : T ( -- ) ['] FAULTS catch drop 110 throw ;\nT\n" 110 s" " CATCH-GIVES ;

\ A run the process ends in: by the program, or by the check.
: ENDS-IN-RUN ( -- )
   s\" : T ( -- ) CATCHES s\" \" 0 die ;\nT\n: LATER ( -- ) ;\n" 0 s"  W-CHECK-ENDED" CATCH-GIVES
   s\" : T ( -- ) CATCHES s\" \" 1 die ;\nT\n: LATER ( -- ) ;\n" 1 s"  E-UNDEFINED W-CHECK-ENDED" CATCH-GIVES
   s\" : T ( -- ) CATCHES s\" E-LAST\" REJECTION:OPEN 70 REJECTION:END ;\nT\n" 70
   s"  E-UNDEFINED E-LAST" CATCH-GIVES
   s\" : RUNQ ( [ -- ] -- ) execute ;\n: T ( -- ) CATCHES [: 0 0 kill drop ;] RUNQ ;\nT\n: LATER ( -- ) ;\n" 1
   s"  E-CHECK-STOPPED" CATCH-GIVES
   s\" : RUNQ ( [ -- ] -- ) execute ;\n: T ( -- ) ['] FAULTS catch drop [: 0 0 kill drop ;] RUNQ ;\nT\n" 0 s" " CATCH-GIVES
   s\" : T ( -- ) [: BAD ;] [: 0 0 kill drop ;] finally ;\nT\n: LATER ( -- ) ;\n" 1
   s"  E-CHECK-STOPPED" CATCH-GIVES
   \ In the last step an error the load may still end on stops the check.
   s\" : PARSE ( -- ) depth 0 >= if s\" E-ARG\" REJECTION:OPEN 64 REJECTION:STOP then ;\n: CLEAN ( -- ) 0 0 kill drop ;\n: T ( -- ) ['] PARSE ['] CLEAN finally ;\nT\n" 1
   s"  E-CHECK-STOPPED" CATCH-GIVES
   0 s" message" s" whose errors may end the program" HOLDS
   s\" : T ( -- ) [: FAULTS ;] [: 0 0 kill drop ;] finally ;\nT\n" 1 s"  E-CHECK-STOPPED" CATCH-GIVES
   s\" : F ( -- ) depth 0 >= if -4000 throw then ;\n: T ( -- ) ['] F [: 0 0 kill drop ;] finally ;\nT\n" 1
   s"  E-CHECK-STOPPED" CATCH-GIVES
   s\" : F ( -- ) depth 0 >= if -4000 throw then ;\n: T ( -- ) ['] F catch drop [: ;] [: 0 0 kill drop ;] finally ;\nT\n" 0
   s" " CATCH-GIVES ;

\ An exit action runs as a word of the program's does.
: EXITS-RUN ( -- )
   s\" require src/lib/at-exit.f\n: X ( -- ) ['] MINE catch drop ;\n' X AT-EXIT:ADD\n" 0 s" " CATCH-GIVES
   s\" require src/lib/at-exit.f\n: X ( -- ) ['] MINE catch drop MINE ;\n' X AT-EXIT:ADD\n" 70 s"  E-MINE E-MINE" CATCH-GIVES
   s\" require src/lib/at-exit.f\n: X ( -- ) ['] MINE catch drop s\" \" 5 die ;\n' X AT-EXIT:ADD\n" 5 s"  E-MINE" CATCH-GIVES
   s\" require src/lib/at-exit.f\n' FAULTS AT-EXIT:ADD\n" 110 s"  E-MEMORY-FAULT" CATCH-GIVES
   \ One after another: the first catches, the second fails.
   s\" require src/lib/at-exit.f\n: X ( -- ) ['] MINE catch drop ;\n' MINE AT-EXIT:ADD\n' X AT-EXIT:ADD\n" 70 s"  E-MINE" CATCH-GIVES
   \ After a run that caught one and ended the process, the program's word or an
   \ exit action.
   s\" require src/lib/at-exit.f\n' MINE AT-EXIT:ADD\n: T ( -- ) ['] MINE catch drop s\" \" 0 die ;\nT\n" 70 s"  E-MINE" CATCH-GIVES
   s\" require src/lib/at-exit.f\n: X ( -- ) ['] MINE catch drop s\" \" 0 die ;\n' FAULTS AT-EXIT:ADD\n' X AT-EXIT:ADD\n" 110 s"  E-MEMORY-FAULT" CATCH-GIVES
   s\" require src/lib/at-exit.f\n: X ( -- ) false REJECTION:JSON! REJECTION:CAPTURE ['] MINE catch drop REJECTION:RELEASE s\" \" 5 die ;\n' X AT-EXIT:ADD\n" 5
   s"  E-CHECK-REJECTED" CATCH-GIVES
   s\" require src/lib/at-exit.f\n: X ( -- ) ['] MINE [: 0 0 kill drop ;] finally ;\n' X AT-EXIT:ADD\n" 1
   s"  E-CHECK-STOPPED" CATCH-GIVES
   0 s" message" s" the check ends at an exit action" HOLDS
   s\" require src/lib/at-exit.f\n: X ( -- ) 0 0 kill drop ;\n' X AT-EXIT:ADD\n: T ( -- ) [: FAULTS ;] [: s\" \" 3 die ;] finally ;\nT\n" 3
   s" " CATCH-GIVES ;

\ What a capture of the program's holds, in the form it chose.
: CAPTURES ( -- )
   s\" : T ( -- ) REJECTION:CAPTURE CATCHES REJECTION:BUFFER-OFF MINE ;\nT\n" 70 s"  E-MINE E-CHECK-REJECTED" CATCH-GIVES
   s\" : T ( -- ) REJECTION:CAPTURE CATCHES REJECTION:RELEASE ;\nT\n" 0 s" " CATCH-GIVES
   s\" : T ( -- ) CATCHES REJECTION:CAPTURE ['] MINE catch drop REJECTION:RELEASE s\" \" 3 die ;\nT\n" 3
   s"  E-UNDEFINED E-MINE" CATCH-GIVES
   s\" : T ( -- ) false REJECTION:JSON! REJECTION:CAPTURE CATCHES REJECTION:RELEASE ;\nT\n" 0 s" " CATCH-GIVES
   GT-ERR$ s" error[E-UNDEFINED]" STR:STARTS-WITH? REQUIRE
   s\" : T ( -- ) false REJECTION:JSON! REJECTION:CAPTURE CATCHES true REJECTION:JSON! ['] MINE catch drop REJECTION:RELEASE BAD ;\nT\n" 70
   s"  E-MINE E-UNDEFINED E-CHECK-REJECTED E-CHECK-REJECTED" CATCH-GIVES
   GT-ERR$ s" error[E-UNDEFINED]" STR:STARTS-WITH? REQUIRE
   GT-ERR$ s" {" STR:CONTAINS? 0= REQUIRE
   s\" : T ( -- ) false REJECTION:JSON! REJECTION:CAPTURE CATCHES REJECTION:RELEASE s\" \" 3 die ;\nT\n" 3
   s"  E-CHECK-REJECTED" CATCH-GIVES
   \ One a declaration or a load makes inside the run.
   s\" : T ( -- ) false REJECTION:JSON! REJECTION:CAPTURE [: s\" DEFTYPE zz nosuch\" evaluate-closed ;] catch drop REJECTION:RELEASE s\" \" 3 die ;\nT\n" 3
   s"  E-CHECK-REJECTED" CATCH-GIVES
   s" prose-bad.f" S\" : Q ( -- n ) nope ;\n" WRITE
   s\" : T ( -- ) false REJECTION:JSON! REJECTION:CAPTURE [: s\" require prose-bad.f\" evaluate-closed ;] catch drop REJECTION:RELEASE s\" \" 3 die ;\nT\n" 3
   s"  E-CHECK-REJECTED" CATCH-GIVES
   \ A later run answers for none of what one that returned left.
   s\" : U ( -- ) false REJECTION:JSON! REJECTION:CAPTURE CATCHES ;\n: T ( -- ) 3 throw ;\nU\nT\n" 3 s" " CATCH-GIVES
   \ A line of a prose record that starts as JSON does is none, and a record has
   \ the form it was opened in.
   s\" : T ( -- ) false REJECTION:JSON! REJECTION:CAPTURE s\" E-MINE\" REJECTION:OPEN S\\\" x\\n{ y\" REJECTION:EMIT-STR 70 REJECTION:STOP ;\nT\n" 70
   s"  E-CHECK-REJECTED E-CHECK-REJECTED" CATCH-GIVES
   GT-ERR$ S\" x\n{ y\n" STR:CONTAINS? REQUIRE
   s\" : T ( -- ) false REJECTION:JSON! REJECTION:CAPTURE s\" E-MINE\" REJECTION:OPEN REJECTION:BUFFER-OFF true REJECTION:JSON! 3 REJECTION:STOP ;\nT\n" 3
   s"  E-CHECK-REJECTED" CATCH-GIVES
   \ One the program left on is sent as a throw ends the load, and not by a `die`.
   s\" : T ( -- ) REJECTION:CAPTURE CATCHES 3 throw ;\nT\n" 3 s"  E-UNDEFINED" CATCH-GIVES
   s\" : T ( -- ) REJECTION:CAPTURE CATCHES s\" \" 3 die ;\nT\n" 3 s" " CATCH-GIVES
   \ The load ends on a rejection the program made prose.
   s\" : T ( -- ) CATCHES false REJECTION:JSON! REJECTION:CAPTURE MINE ;\nT\n" 70
   s"  E-UNDEFINED E-CHECK-REJECTED E-CHECK-REJECTED" CATCH-GIVES
   1 s" message" s" it made as prose" HOLDS  1 s" token" s" T" HOLDS
   GT-ERR$ s" error[E-MINE]" STR:CONTAINS? REQUIRE ;

\ A rejection is the check's whatever the program's quiet scope says.
: QUIETS ( -- )
   s" quiet-def.f" S\" 1 REJECTION:QUIET!\n: A ( -- n ) 1 2 ;\n" PROGRAM
   s" E-MISMATCH" s" quiet-def.f:2:16" 70 CHECKS
   s\" 1 REJECTION:QUIET!\n: A ( -- n ) 1 2 ;\n" 70 s"  E-MISMATCH E-CHECK-REJECTED" CATCH-GIVES
   s\" : T ( -- ) 1 REJECTION:QUIET! CATCHES 0 REJECTION:QUIET! ;\nT\n" 0 s" " CATCH-GIVES
   s\" : T ( -- ) 1 REJECTION:QUIET! s\" : X ( -- n ) 1 2 ;\" evaluate-closed ;\nT\n" 70
   s"  E-MISMATCH E-CHECK-REJECTED" CATCH-GIVES
   s\" : T ( -- ) 1 REJECTION:QUIET! s\" E-LAST\" REJECTION:OPEN 70 REJECTION:END ;\nT\n" 70 s"  E-LAST" CATCH-GIVES
   \ Nor what it says in a step after one that did not run.
   s\" 1 REJECTION:QUIET!\n0 0 kill drop\nparses: NOPE 1\n" 1 s"  E-CHECK-STOPPED" CATCH-GIVES
   \ A scope of the engine's drops what it holds.
   s\" : T ( -- ) s\" X ( n -- str ) \" CHECK-QUIET-CANDIDATE! drop MINE ;\nT\n" 70 s"  E-MINE E-CHECK-REJECTED" CATCH-GIVES
   \ The program reads the count it set.
   s\" 1 REJECTION:QUIET!\n: T ( -- ) REJECTION:QUIET@ 1 <> if 0 REJECTION:QUIET! MINE then ;\nT\n" 0 s" " CATCH-GIVES ;

\ A throw of a status ends the program as a `die` does.
: THROWS-STATUS ( -- )
   s" status.f" S\" : T ( -- ) 5 throw ;\nT\n: LATER ( -- n ) 1 2 ;\n" PROGRAM
   RUN-JSON  1 5 JSON-GIVES  0 5 2 21 ENDED-AT
   s" --check" RUN  5 PROG$ GE-EXPECT-RC
   s" warning[W-CHECK-ENDED]: the program ends itself here with status 5" PROG$ GE-EXPECT-ERR-HAS
   s\" : T ( -- ) 5 throw ;\nT\n" 5 s" " CATCH-GIVES
   s\" s\" 5 throw : Z ( -- ) ;\" evaluate\n: LATER ( -- ) ;\n" 5 s"  W-CHECK-ENDED" CATCH-GIVES
   s\" s\" 5 throw\" evaluate\n: LATER ( -- ) ;\n" 5 s"  W-CHECK-ENDED" CATCH-GIVES
   s\" : R ( -- ) 5 throw ; immediate\n: T ( -- ) R ;\n" 5 s"  W-CHECK-ENDED" CATCH-GIVES
   s\" : A ( -- n ) 1 2 ;\n5 throw\n: LATER ( -- ) ;\n" 70
   s"  E-MISMATCH W-CHECK-ENDED E-CHECK-REJECTED" CATCH-GIVES
   s\" : T ( -- ) [: 5 throw ;] catch drop ;\nT\n: LATER ( -- ) ;\n" 0 s" " CATCH-GIVES
   \ A rejection the load throws with a status of its own has its record; the
   \ program's own throw of one ends the program.
   s\" require /\n: LATER ( -- ) ;\n" 70 s"  E-UNREADABLE-SOURCE E-CHECK-REJECTED" CATCH-GIVES
   s\" : T ( -- ) s\" E-THREE\" REJECTION:OPEN 3 REJECTION:STOP ;\nT\n: LATER ( -- ) ;\n" 3
   s"  E-THREE W-CHECK-ENDED" CATCH-GIVES
   s\" : T ( -- ) 70 throw ;\nT\n: LATER ( -- ) ;\n" 70 s"  W-CHECK-ENDED" CATCH-GIVES
   s\" BAD\n: LATER ( -- ) ;\n" 70 s"  E-UNDEFINED E-CHECK-REJECTED" CATCH-GIVES
   s\" FAULTS\n: LATER ( -- ) ;\n" 110 s"  E-MEMORY-FAULT W-CHECK-ENDED" CATCH-GIVES
   s\" : T ( -- ) ['] FAULTS catch drop 110 throw ;\nT\n: LATER ( -- ) ;\n" 110 s"  W-CHECK-ENDED" CATCH-GIVES ;

\ The bytes at..end of prims.f are the name of the primitive a use's target is.
: PRIM-AT ( str n n -- ) {: name:str at:n end:n :}
   end PRIMS-U @ <= REQUIRE
   PRIMS at + end at - >str name STR:= REQUIRE ;

\ Adds use k to GE-SRC-BUF: where it starts, its target's name and, for a word a
\ file declares, that file's last name and the target's start and visit.
: USE+ ( n -- ) {: k:n :}
   k LINE-USE LINE$ JSON:PARSE {: v :}
   32 GE-SRC-C  v s" byte_start" JSON:GET JSON:>N GE-SRC-U+  62 GE-SRC-C
   v s" decl_name" JSON:GET [: GE-SRC+ ;] JSON:WITH-STRING
   v s" target_start" JSON:GET JSON:>N  v s" target_end" JSON:GET JSON:>N {: at:n end:n :}
   v s" decl_visit" JSON:GET JSON:>N 0 > if
      64 GE-SRC-C  v s" file" JSON:GET [: FS:BASENAME GE-SRC+ ;] JSON:WITH-STRING
      v s" target_start" 58 NUM+  v s" decl_visit" 47 NUM+
   else
      v s" file" JSON:GET [: s" /src/habu/prims.f" STR:ENDS-WITH? ;] JSON:WITH-STRING REQUIRE
      v s" decl_name" JSON:GET [: at end PRIM-AT ;] JSON:WITH-STRING
   then ;

\ The uses, in order, as USE+ adds them.
: USES= ( str -- ) {: want:str :}
   GE-SRC-RESET  USES 0 ?do i USE+ loop
   GE-SRC-BUF GE-SRC-U @ >str {: got:str :}
   got want STR:= 0= if got GE-FAIL then ;

\ Checks the files a and b of a `--load` with `--json`.
: LOADS-JSON ( str str -- ) {: a:str b:str :}
   GE-HB-RESET  s" --check" GE-ARG+  s" --json" GE-ARG+
   s" --load" GE-ARG+  a GE-ARG+  b GE-ARG+
   GE-HB$ GE-RUN-ENV ;

\ A use in a file the command line names has the place its target's definition line
\ gives; one in the file it requires, of a local, `recurse` and a word of the
\ engine has no line.
: KIND-USES ( -- )
   s" use-dep.f" S\" : D ( -- n ) 1 ;\n: E ( -- n ) D ;\n" WRITE
   s" use-kinds.f" S\" require use-dep.f\nrequire src/lib/string.f\npackage P\n: W ( n -- n ) D + ;\n: U ( n -- n ) {: k:n :} k W ;\n: R ( n -- n ) dup 0 > if 1 - recurse then ;\nEXPORT D\n;package\nSTRUCTURE pr DERIVE addr FIELD x n ;STRUCTURE\n: M ( ^pr -- n ) PR:X @ ;\npackage S public SUMTYPE sh VARIANT ci n ;VARIANT ;SUMTYPE ;package\n: C ( -- S:sh ) 1 S-SH:CI ;\n: SP ( -- n ) STR:SPACE ;\ndefer H ( -- )\n: G ( -- ) ;\n: GG ( -- ) ['] G is H [: G ;] is H ;\n' G drop\n7 constant K\nK drop\n: SEEK ( str -- ) drop ;\nnames: SEEK\n: N ( -- ) s\" G\" SEEK ;\ns\" G\" SEEK\ns\" G\" ( c ) SEEK\ns\" G\" \\ c\nSEEK\n" PROGRAM
   RUN-JSON  0 0 JSON-GIVES
   s"  68>d@use-dep.f:2/2 70>+ 101>w@use-kinds.f:55/1 120>dup 126>> 133>- 157>d@use-dep.f:2/2 231>x@use-kinds.f:178/1 236>@ 326>ci@use-kinds.f:276/1 406>g@use-kinds.f:379/1 411>h@use-kinds.f:368/1 416>g@use-kinds.f:379/1 424>h@use-kinds.f:368/1 430>g@use-kinds.f:379/1 432>drop 450>k@use-kinds.f:448/1 452>drop 475>drop 489>seek@use-kinds.f:459/1 511>seek@use-kinds.f:459/1 508>g@use-kinds.f:379/1 524>seek@use-kinds.f:459/1 521>g@use-kinds.f:379/1 541>seek@use-kinds.f:459/1 532>g@use-kinds.f:379/1 556>seek@use-kinds.f:459/1 549>g@use-kinds.f:379/1" USES=
   0 LINE-USE s" {'fact':'use','byte_start':68,'byte_end':69,'in':'%/use-kinds.f','file':'%/use-dep.f','target_start':2,'target_end':3,'decl_visit':2,'decl_name':'d','package':'','visibility':'global'}" LINE=
   2 LINE-USE s" {'fact':'use','byte_start':101,'byte_end':102,'in':'%/use-kinds.f','file':'%/use-kinds.f','target_start':55,'target_end':56,'decl_visit':1,'decl_name':'w','package':'p','visibility':'private'}" LINE= ;

\ A clause's uses are in its definer's text. W does not run, so the check declares
\ what MK makes after it.
: DEFINER-USES ( -- )
   s" use-made.f" S\" require fact-w.f\n: MK ( n -- ) create , does> ( -- n ) @ ;\nW\n8 MK FOUR\n: F ( -- n ) FOUR ;\n" PROGRAM
   RUN-JSON  0 0 JSON-GIVES
   s"  31>create 38>, 55>@ 59>w@fact-w.f:23/2 63>mk@use-made.f:19/1 84>four@use-made.f:66/1" USES= ;

: REJECTED-USES ( -- )
   s" use-rej.f" S\" : BAD ( -- n ) 1 2 ;\n: UB ( -- n ) BAD ;\n: RD ( n -- ) create , does> ( -- n ) @ 2 ;\nBAD drop\n" PROGRAM
   RUN-JSON  3 70 JSON-GIVES
   s"  35>bad@use-rej.f:2/1 55>create 62>, 79>@ 85>bad@use-rej.f:2/1 89>drop" USES= ;

\ A step that makes a word and evaluates the file's own text naming it: the use's
\ line comes after the word's, and goes with QB, which a throw takes back.
: WAITING-USES ( -- )
   s" use-wait.f" S\" TYPED-VARIABLE NEXT-NAME str\n: GO ( -- ) NEXT-NAME @ evaluate-closed ;\n: TRY ( -- ) parse-name NEXT-NAME ! [: s\" : QB ( -- ) ; GO 7 throw\" evaluate-closed ;] catch drop ;\nparses: TRY 1\n: MADE ( -- ) parse-name NEXT-NAME ! s\" : QC ( -- ) ; GO\" evaluate-closed ;\nparses: MADE 1\nTRY QB\nMADE QC\n" PROGRAM
   RUN-JSON  0 0 JSON-GIVES
   s"  41>next-name@use-wait.f:15/1 51>@ 53>evaluate-closed 84>parse-name 95>next-name@use-wait.f:15/1 105>! 139>evaluate-closed 158>catch 164>drop 179>try@use-wait.f:73/1 199>parse-name 210>next-name@use-wait.f:15/1 220>! 243>evaluate-closed 269>made@use-wait.f:187/1 276>try@use-wait.f:73/1 283>made@use-wait.f:187/1 288>qc@use-wait.f:288/1" USES=
   GT-OUT$ S\" \"decl_name\":\"qc\",\"package\":\"\",\"visibility\":\"global\"}\n" STR:ENDS-WITH? REQUIRE ;

\ The program's text from standard input has uses, at its bytes; the file it
\ requires has none.
: FRAMED-USES ( -- )
   s" use-dep.f" S\" : D ( -- n ) 1 ;\n: E ( -- n ) D ;\n" WRITE
   s" use-framed.f" S\" : A ( -- n ) 1 2 ;\n" PROGRAM
   GE-SRC-RESET
   PROG$ S\" require use-dep.f\n: A ( -- n ) D ;\nA drop\n" FRAME+
   s" --json" RUN-FRAMED  0 0 JSON-GIVES
   s"  31>d@use-dep.f:2/2 35>a@use-framed.f:20/1 37>drop" USES= ;

\ Each file `--load` names has uses, whether the other loads it first or not.
: NAMED-USES ( -- )
   s" use-dep.f" S\" : D ( -- n ) 1 ;\n: E ( -- n ) D ;\n" WRITE
   s" use-two.f" S\" require use-dep.f\n: A ( -- n ) D ;\n" PROGRAM
   PROG$ s" use-dep.f" SPOT$ LOADS-JSON  0 0 JSON-GIVES
   s"  30>d@use-dep.f:2/2 31>d@use-dep.f:2/2" USES=
   s" use-dep.f" SPOT$ PROG$ LOADS-JSON  0 0 JSON-GIVES
   s"  30>d@use-dep.f:2/1 31>d@use-dep.f:2/1" USES= ;

\ The program's own tokens stay while the check looks primitives up.
: LEXING-USES ( -- )
   s" use-lex.f" S\" require src/lib/source-lex.f\ns\" a b c\" LINT-LEX:SOURCE\ndepth drop\nLINT-LEX:COUNT 3 = 0= [if] no-such-word [then]\n" PROGRAM
   RUN-JSON  0 0 JSON-GIVES
   s"  55>depth 61>drop 83>= 85>0=" USES= ;

\ The uses of a scope the program opens go to its own handler, and later ones to
\ the check's, whether the scope returns or throws.
: SCOPED-USES ( -- )
   s" use-scope.f" S\" require src/core/check-walk.f\nrequire src/habu/verify-source.f\nvariable SEEN\n: H ( n n str n n n n -- ) 1 SEEN +! SEEN @ 3 = if 7 throw then 2drop 2drop drop 2drop ;\n: SEES ( -- ) ['] H is VERIFY:ON-USE ;\n: V ( -- ) s\" : XA ( -- n ) 1 dup + ;\" s\" xa.f\" s\" xa.f\" VERIFY:SOURCE-COMPOSE-QUIET-IN-SCOPE ;\n: GO ( -- ) [: V ;] CHECK:SCOPED ;\nSEES GO\n' GO catch 7 <> [if] no-such-word [then]\nSEEN @ 3 <> [if] no-such-word [then]\nGO\n" PROGRAM
   RUN-JSON  0 0 JSON-GIVES
   s"  106>seen@use-scope.f:72/1 111>+! 114>seen@use-scope.f:72/1 119>@ 123>= 130>throw 141>2drop 147>2drop 153>drop 158>2drop 184>h@use-scope.f:79/1 316>v@use-scope.f:207/1 336>sees@use-scope.f:168/1 341>go@use-scope.f:303/1 346>go@use-scope.f:303/1 349>catch 357><> 385>seen@use-scope.f:72/1 390>@ 394><> 422>go@use-scope.f:303/1" USES= ;

\ A frame stands in for a file whose own text the check would reject.
: FRAMED-FACTS ( -- )
   s" fact-dep.f" S\" : D ( -- n ) 1 2 ;\n" WRITE
   s" fact-framed.f" S\" require fact-dep.f\n" PROGRAM
   GE-SRC-RESET
   s" fact-dep.f" SPOT$ S\" : D ( -- n ) 1 ;\n" FRAME+
   s" --json" RUN-FRAMED  0 0 JSON-GIVES  FACTS 4 = REQUIRE
   0 s" /fact-framed.f" 19 DISK-FACT
   1 s" {'fact':'load','in':'%/fact-framed.f','byte_start':8,'byte_end':18,'path':'%/fact-dep.f','outcome':'read'}" FACT=
   2 s" {'fact':'file','file':'%/fact-dep.f','source':'overlay'}" FACT=
   3 s" {'fact':'definition','kind':':','class':'word','word':'D','decl_visit':2,'decl_name':'d','package':'','visibility':'global','effect':'-- n','file':'%/fact-dep.f','byte_start':2,'byte_end':3}" FACT= ;

\ The input in is rejected, and the record says fault.
: UNFRAMED ( str str -- ) {: in:str fault:str :}
   GE-SRC-RESET  in GE-SRC+
   s" " RUN-FRAMED
   65 in GE-EXPECT-RC
   s" error[E-CHECK-FRAME]" in GE-EXPECT-ERR-HAS
   fault in GE-EXPECT-ERR-HAS ;

\ A check under `--overlay` whose starter is killed while the program loops ends
\ with it: its standard output closes with no fact of the word after the loop.
\ The program's first line shows the check has begun.
: STARTER-KILLED ( -- )
   HB-TARGET-LINUX? 0= if exit then
   s" looping.f" S\" : L ( -- ) 0 begin 1 + dup 100000000000 = until drop ;\nL\n: AFTER ( -- ) ;\n" PROGRAM
   GE-HB-RESET  s" -c" GE-ARG+
   S\" mkfifo \"$3\"; /bin/sh -c '\"$1\" --check --json --overlay \"$2\" </dev/null >\"$3\" & wait' starter \"$1\" \"$2\" \"$3\" & s=$!; exec 3<\"$3\"; read -r first <&3; kill -9 $s; cat <&3" GE-ARG+
   s" sh" GE-ARG+  GE-HB$ GE-ARG+  PROG$ GE-ARG+  s" lines" SPOT$ GE-ARG+
   s" /bin/sh" GE-RUN-ENV
   0 PROG$ GE-EXPECT-RC
   GT-OUT$ S\" \"word\":\"AFTER\"" STR:CONTAINS? 0= REQUIRE ;

: BAD-FRAMES ( -- )
   s" bad-frame.f" S\" : G ( -- n ) 1 ;\n" PROGRAM
   s" x" s" expected a path's length and a space at byte 0" UNFRAMED
   S\" 2 y\n/a" s" expected a text's length and a newline at byte 2" UNFRAMED
   S\" 2 3\n/axy" s" expected as many bytes as the path's and the text's lengths at byte 4" UNFRAMED
   S\" 2 1\n/axz" s" expected a path's length and a space at byte 7" UNFRAMED ;

\ Runs `--check` with flag, `--json` or `--load` or empty, then a and, unless
\ empty, b.
: CHECK-FILES ( str str str -- ) {: flag:str a:str b:str :}
   GE-HB-RESET  s" --check" GE-ARG+
   flag STR:LEN 0<> if flag GE-ARG+ then
   a GE-ARG+  b STR:LEN 0<> if b GE-ARG+ then
   GE-HB$ GE-RUN-ENV ;

\ The run rejected the n files hb carries, the last one file, and loaded none.
: CARRIED ( str n -- ) {: file:str n:n :}
   70 file GE-EXPECT-RC
   n RECORDS= ;

: SAYS-CARRIED ( str -- ) {: file:str :}
   SB-RESET  s" /" SB-APPEND  file SB-APPEND
   S\" `, so a check loads nothing from it\n  = help: rebuild bin/hb to check a change to it\n" SB-APPEND
   SB$ file GE-EXPECT-ERR-HAS
   s" error[E-ENGINE-PROVIDED]: the engine provides `" file GE-EXPECT-ERR-HAS ;

: CARRIED-JSON ( -- )
   1 70 JSON-GIVES
   0 s" error" s" E-ENGINE-PROVIDED" CODED
   0 s" message" s" /src/lib/fsm.f`, so a check loads nothing from it" HOLDS
   0 s" help" s" rebuild bin/hb to check a change to it" HOLDS ;

\ A check of files hb carries loads none of them, so it says so and never
\ passes; one before a program is the program's prerequisite.
: CARRIEDS ( -- )
   s" src/lib/fsm.f" s" src/lib/error.f" {: fsm:str err:str :}
   s" --load" fsm s" " CHECK-FILES  fsm 1 CARRIED  fsm SAYS-CARRIED
   s" " fsm s" " CHECK-FILES  fsm 1 CARRIED  fsm SAYS-CARRIED
   s" --load" fsm err CHECK-FILES  err 2 CARRIED  fsm SAYS-CARRIED  err SAYS-CARRIED
   s" --json" fsm s" " CHECK-FILES  CARRIED-JSON
   s" --json" s" --load" fsm CHECK-FILES  CARRIED-JSON
   s" carried.f" S\" : BAD ( -- n ) 1 2 ;\n" PROGRAM
   s" --load" fsm PROG$ CHECK-FILES
   s" E-MISMATCH" s" carried.f:1:18" 70 GIVES  1 RECORDS= ;

\ A `#!` program's requires never search the working directory, so a check run
\ where the required file is rejects it as its run does.
: COMMANDS ( -- )
   s" sub/cmd-only.f" S\" : ONLY ( -- n ) 1 ;\n" WRITE
   s" cmd.f" S\" #!/usr/bin/env hb\nrequire cmd-only.f\n" PROGRAM
   SB-RESET  s" cd '" SB-APPEND  s" sub" SPOT$ SB-APPEND
   s" ' && exec '" SB-APPEND  GE-HB$ SB-APPEND
   s" ' --check '" SB-APPEND  PROG$ SB-APPEND  s" '" SB-APPEND
   GE-HB-RESET  s" -c" GE-ARG+  SB$ GE-ARG+
   s" /bin/sh" GE-RUN-ENV
   s" E-MISSING-SOURCE" s" cmd.f:2:9" 70 GIVES ;

public

: MAIN ( -- )
   T-RESET
   s" habu-check-run" GT-START
   s" sub" SPOT$ FS:MAKE-DIR
   STACKS EVALUATES EXPORTS DEFINERS THROWN WITHHELD
   TYPES-ONCE WORDS-ONCE TEXT-LEFT COMMENTS-PASSED STILL-TOLD STEPS-ONCE READS-ON EXITS-HELD ACTING SETUP RUNNING
   UNKNOWN ENDINGS
   RUN-RECORDS LISTEDS POLICIES OWNED PROBED COUNTS INHERITED
   JSONS JSON-TEXTS JSON-HOLDS ENDS-ITSELF PLACED-RUNS STARTER-KILLED
   CAUGHTS FAULTS-LEAVE ENDS-IN-RUN EXITS-RUN CAPTURES QUIETS THROWS-STATUS
   JSON-STDIN READ-FACTS KIND-FACTS REJECTED-FACTS MUTED-FACTS
   TAKEN-BACK TEXT-FACTS OPEN-RECORD EFFECT-FACTS STEP-FACTS FRAMED-FACTS
   PRIMS-READ KIND-USES DEFINER-USES REJECTED-USES WAITING-USES FRAMED-USES
   NAMED-USES LEXING-USES SCOPED-USES OVERLAYS BAD-FRAMES CARRIEDS COMMANDS
   GT-CLEANUP
   T-REPORT ;

MAIN

;package
