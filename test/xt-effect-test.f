\ xt-effect-test.f - xt<effect> value regressions (docs/design.md "Typed top
\ level"). `['] W` is xt<effect(W)>, a T-QUOT of W's certified effect;
\ execute, catch and is fit-check it by quotation unification
\ (src/core/checker.f BTICK-TOK).
\ Run: bin/hb --load src/lib/error.f src/lib/string.f src/lib/memory.f src/lib/fs.f
\   src/lib/fs-mutate.f src/lib/process.f src/lib/process-argv.f test/xt-effect-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/test/ending.f
require src/lib/engine-candidate.f
require src/lib/time.f

package XT-EFFECT-TEST

4096 constant XE-CAP

variable XE-ROOT-U
variable XE-CHILD-U
variable XE-OUT-U
variable XE-ERR-U
variable XE-EXITED
variable XE-RC

create XE-ROOT-BUF PATH-CAP allot
create XE-CHILD-BUF PATH-CAP allot
create XE-OUT XE-CAP allot
create XE-ERR XE-CAP allot
create XE-EMPTY 1 allot

: XE-COPY! ( str ^u8 ^n -- ) {: src:str dst:^ lenp:^ :}
   src STR:LEN PATH-CAP > if E-FS-CAPACITY throw then
   src STR:DATA dst src STR:LEN BYTE-COPY
   src STR:LEN lenp ! ;

: XE-ROOT ( -- str ) XE-ROOT-BUF XE-ROOT-U @ >str ;
: XE-CHILD ( -- str ) XE-CHILD-BUF XE-CHILD-U @ >str ;
: XE-OUT$ ( -- str ) XE-OUT XE-OUT-U @ >str ;
: XE-ERR$ ( -- str ) XE-ERR XE-ERR-U @ >str ;

: XE-STORE! ( len len PROCESS:ending str -- )
   {: outu:len erru:len oc src:str :}
   outu LEN>N XE-OUT-U !  erru LEN>N XE-ERR-U !
   oc MATCH PROCESS:ending
     exited OF XE-RC ! 0 0= XE-EXITED ! ENDOF
     signaled OF XE-RC ! 0 0= 0= XE-EXITED ! ENDOF
     timeout OF src XE-OUT$ XE-ERR$ T-TIMED-OUT ENDOF
   ;MATCH ;

: XE-RUN ( str -- ) {: src:str :}
   XE-CHILD src FS:WRITE-ALL
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+
   XE-CHILD PROC-ARGV+
   ENGINE-CANDIDATE:PATH$  XE-EMPTY 0 >str  XE-OUT XE-CAP >LEN
   XE-ERR XE-CAP >LEN  TIME:FOREVER  RUN-ARGV-STDIN-CAPTURE-OUTCOME
   src XE-STORE! ;

: XE-LF ( -- ) 10 SB-APPEND-C ;
: XE-LINE ( str -- ) SB-APPEND XE-LF ;

\ ---- candidate program prelude + emitter -------------------------------------
\ A: a net-+1 word; SP: a stack-preserving word; ACT: a deferred ( n -- n ). The
\ child prints one verdict marker per CHECK-CANDIDATE!, so the parent reads the
\ outcome without depending on checker-internal diagnostics.
: XE-PRELUDE ( -- )
   SB-RESET
   s" require src/lib/error.f" XE-LINE
   s" require src/lib/string.f" XE-LINE
   s" : A ( n -- n n ) dup ;" XE-LINE
   s" : SP ( n -- n ) 1 + ;" XE-LINE
   s" defer ACT ( n -- n )" XE-LINE
   s" : XE-SHOW ( n -- )" XE-LINE
   S\" dup -1 = if drop .\" <<CERT>>\" cr exit then" XE-LINE
   S\" dup 0=  if drop .\" <<REJ>>\"  cr exit then" XE-LINE
   S\" drop .\" <<UNCK>>\" cr ;" XE-LINE ;

\ The child prints "<tag><<CERT>>" or "<tag><<REJ>>"; cand must hold no '"'.
: XE-CASE-LINE ( str str -- ) {: ts:str cs:str :}
   S\" .\" " SB-APPEND  ts SB-APPEND  S\" \"  " SB-APPEND
   S\" s\" " SB-APPEND  cs SB-APPEND  S\" \" CHECK-CANDIDATE! XE-SHOW" XE-LINE ;

\ All value cases run in one child; the parent reads "<tag><verdict>" back.
: XE-VALUES-PROG$ ( -- str )
   XE-PRELUDE
   s" v1:" s" B ( n -- n n ) ['] A execute"     XE-CASE-LINE
   s" v2:" s" C ( -- n ) ['] A execute"         XE-CASE-LINE
   s" v3:" s" M ( n n -- n n n ) ['] A execute" XE-CASE-LINE
   s" v4:" s" H ( n -- n n ) ['] SP catch"      XE-CASE-LINE
   s" v5:" s" XI ( n -- n n ) ['] A catch"      XE-CASE-LINE
   s" v6:" s" XJ ( -- ) ['] SP is ACT"          XE-CASE-LINE
   s" v7:" s" K ( -- ) ['] A is ACT"            XE-CASE-LINE
   s" v8:" s" F ( -- ) ['] deflinear execute"     XE-CASE-LINE
   s" v9:" s" E ( n -- n ) ['] A +"             XE-CASE-LINE
   SB$ ;

\ ---- assertions --------------------------------------------------------------
: XE-HAS ( str -- ) XE-OUT$ swap STR:CONTAINS? TTRUE ;

\ v9 (`['] A +`) is the scalar-sink case: the retype has no consumer lookahead, so
\ the tick is a T-QUOT that cannot unify with +'s `n` input and the body REJECTS.
\ Adding a code address as a number is a raw-cell operation and needs a TRUSTED:
\ row that says so; the engine's own `['] B+ FPRIM-L` sites declare `[ -- ]`.
: XE-VALUES ( -- )
   XE-VALUES-PROG$ XE-RUN
   XE-EXITED @ TTRUE
   XE-RC @ 0 T=
   s" ['] A execute fits ( n -- n n ) and certifies" T-LABEL
   s" v1:<<CERT>>" XE-HAS
   s" ['] A execute on ( -- n ) misfits (A needs 1 input) and rejects" T-LABEL
   s" v2:<<REJ>>" XE-HAS
   s" ['] A execute keeps surplus depth (row-poly) and certifies" T-LABEL
   s" v3:<<CERT>>" XE-HAS
   s" ['] SP catch (stack-preserving) certifies" T-LABEL
   s" v4:<<CERT>>" XE-HAS
   s" ['] A catch leaves n n and the code, not ( n -- n n ), and rejects" T-LABEL
   s" v5:<<REJ>>" XE-HAS
   s" ['] SP is ACT (effect fits the defer) certifies" T-LABEL
   s" v6:<<CERT>>" XE-HAS
   s" ['] A is ACT (effect misfits the defer) rejects" T-LABEL
   s" v7:<<REJ>>" XE-HAS
   s" ['] deflinear execute (unsafe definer tick) rejects" T-LABEL
   s" v8:<<REJ>>" XE-HAS
   s" ['] A + (scalar sink) rejects: the tick is a quotation, not a number" T-LABEL
   s" v9:<<REJ>>" XE-HAS ;

\ ---- `[']` of a using-imported bare name ------------------------------------
\ A tick resolves its token as a call does. Each program runs in a child, so a
\ regression is a red test, not a crashed suite.

: XE-USING-PRELUDE ( -- )
   SB-RESET
   s" require src/lib/error.f" XE-LINE
   s" require src/lib/string.f" XE-LINE
   s" package XEU-P" XE-LINE
   s" public" XE-LINE
   s" : XEU-W ( n -- n ) 1 + ;" XE-LINE
   s" ;package" XE-LINE
   s" using XEU-P" XE-LINE ;

\ Each case prints "<tag>:<value>".
: XE-USING-PROG$ ( -- str )
   XE-USING-PRELUDE
   s" package XEU-T" XE-LINE
   s" : XEU-BARE ( n -- n ) ['] XEU-W execute ;" XE-LINE
   s" : XEU-QUAL ( n -- n ) ['] XEU-P:XEU-W execute ;" XE-LINE
   s" : XEU-CBARE ( n -- n n ) ['] XEU-W catch ;" XE-LINE
   s" : XEU-CQUAL ( n -- n n ) ['] XEU-P:XEU-W catch ;" XE-LINE
   s" : XEU-LOCAL ( n -- n ) ['] XEU-W {: v q :} v q execute ;" XE-LINE
   s" : XEU-DROP ( -- n ) 7 ['] XEU-W drop ;" XE-LINE
   s" : XEU-DROPQ ( -- n ) 7 ['] XEU-P:XEU-W drop ;" XE-LINE
   S\" .\" u1:\" 6 XEU-BARE ." XE-LINE
   S\" .\" u2:\" 6 XEU-QUAL ." XE-LINE
   S\" 6 XEU-CBARE .\" u3rc:\" . .\" u3:\" ." XE-LINE
   S\" 6 XEU-CQUAL .\" u4rc:\" . .\" u4:\" ." XE-LINE
   S\" .\" u5:\" 6 XEU-LOCAL ." XE-LINE
   S\" .\" u6:\" XEU-DROP ." XE-LINE
   S\" .\" u7:\" XEU-DROPQ ." XE-LINE
   s" ;package" XE-LINE
   SB$ ;

\ Two used packages exporting one tail, and one body line to compile against
\ them: the rejections a tick shares with a call.
: XE-AMB-PROG$ ( str -- str ) {: s:str :}
   SB-RESET
   s" require src/lib/error.f" XE-LINE
   s" package XEU-A  public  : XEU-W ( n -- n ) 1 + ;  ;package" XE-LINE
   s" package XEU-B  public  : XEU-W ( n -- n ) 2 + ;  ;package" XE-LINE
   s" using XEU-A" XE-LINE
   s" using XEU-B" XE-LINE
   s" package XEU-AMB" XE-LINE
   s XE-LINE
   s" ;package" XE-LINE
   SB$ ;

: XE-AMB-DIED ( -- )
   XE-EXITED @ TTRUE
   XE-RC @ 70 T=
   XE-ERR$ s" error[E-USING-AMBIGUOUS]: `XEU-W`" STR:CONTAINS? TTRUE ;

: XE-USING ( -- )
   XE-USING-PROG$ XE-RUN
   s" a body ticking a using-imported bare name runs to the end (rc 0)" T-LABEL
   XE-EXITED @ TTRUE  XE-RC @ 0 T=
   s" ['] XEU-W execute and ['] XEU-P:XEU-W execute give the same 7" T-LABEL
   s" u1:7" XE-HAS  s" u2:7" XE-HAS
   s" both ticks catch to 0 with the same 7" T-LABEL
   s" u3rc:0" XE-HAS  s" u3:7" XE-HAS  s" u4rc:0" XE-HAS  s" u4:7" XE-HAS
   s" a bare-name tick bound to a local executes" T-LABEL
   s" u5:7" XE-HAS
   s" the probe's shape: ['] XEU-W drop and ['] XEU-P:XEU-W drop both leave 7" T-LABEL
   s" u6:7" XE-HAS  s" u7:7" XE-HAS ;

: XE-USING-REJECTED ( -- )
   s" ['] of a bare name two used packages export dies" T-LABEL
   s" : XEU-TICK ( -- n ) 7 ['] XEU-W drop ;" XE-AMB-PROG$ XE-RUN
   XE-AMB-DIED
   s" a CALL of that bare name dies the same way (same message, same rc)" T-LABEL
   s" : XEU-CALL ( -- n ) 7 XEU-W ;" XE-AMB-PROG$ XE-RUN
   XE-AMB-DIED
   s" ['] of a name nothing resolves is undefined, never a silent no-op" T-LABEL
   s" : XEU-NONE ( -- n ) 7 ['] XEU-NOSUCH drop ;" XE-AMB-PROG$ XE-RUN
   XE-EXITED @ TTRUE  XE-RC @ 70 T=
   XE-ERR$ s" E-UNDEFINED" STR:CONTAINS? TTRUE
   XE-ERR$ s" XEU-NOSUCH" STR:CONTAINS? TTRUE ;

\ ---- fact words in a quotation type -------------------------------------------
\ Each program runs in its own child: a rejection ends its load.
: XE-FACT-REJECTED ( str str -- ) {: src:str want:str :}
   src XE-RUN
   XE-EXITED @ TTRUE  XE-RC @ 70 T=
   XE-ERR$ want STR:CONTAINS? TTRUE ;

: XE-FACT-WORDS ( -- )
   s" a fact word is stated once" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XB [ -- renders renders ]" XE-LINE
   SB$ s" does not parse" XE-FACT-REJECTED
   s" no type follows a fact word" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XD [ -- renders n ]" XE-LINE
   SB$ s" does not parse" XE-FACT-REJECTED
   s" the facts follow the last outputs, never a return clause" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XE [ -- renders | -- ]" XE-LINE
   SB$ s" does not parse" XE-FACT-REJECTED
   s" a typed cell's quotation shows its stated facts" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ -- renders ]" XE-LINE  s" : XG ( -- n ) XV @ ;" XE-LINE
   SB$ s" found: [ -- renders ]" XE-FACT-REJECTED
   s" a field's quotation type keeps its stated facts" T-LABEL
   SB-RESET  s" STRUCTURE xfr DERIVE addr FIELD run [ -- renders ] ;STRUCTURE" XE-LINE
   s" : XF ( ^xfr -- n ) XFR:RUN @ ;" XE-LINE
   SB$ s" found: [ -- renders ]" XE-FACT-REJECTED
   s" a recorded output keeps its quotation's facts" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" : MKR ['] EVC ;" XE-LINE
   s" : XH ( -- n ) MKR ;" XE-LINE
   SB$ s" found: [ -- renders ]" XE-FACT-REJECTED
   s" a literal's term carries its body's facts" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" : MKL [: EVC ;] ;" XE-LINE
   s" : XH ( -- n ) MKL ;" XE-LINE
   SB$ s" found: [ -- renders ]" XE-FACT-REJECTED
   s" a literal that is never run charges nothing" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" : DR [: EVC ;] drop ;" XE-LINE
   s" : XH ( -- n ) ['] DR ;" XE-LINE
   SB$ s" found: [ -- ]" XE-FACT-REJECTED ;

: XE-DEFER-FACTS ( -- )
   s" a defer's effect states facts after its outputs" T-LABEL
   SB-RESET  s" defer DV ( -- renders )" XE-LINE
   s" : MKR ['] DV ;" XE-LINE  s" : XH ( -- n ) MKR ;" XE-LINE
   SB$ s" found: [ -- renders ]" XE-FACT-REJECTED
   s" a call of a defer may throw and keeps no input intact" T-LABEL
   SB-RESET  s" defer DT ( n -- n )" XE-LINE
   s" : R ( n -- n ) ['] DT catch drop 1 + ;" XE-LINE
   SB$ s" E-STALE-READ" XE-FACT-REJECTED
   s" a colon word's effect states no facts" T-LABEL
   SB-RESET  s" : CF ( -- renders ) ;" XE-LINE
   SB$ s" bad signature at `renders`" XE-FACT-REJECTED
   s" a TRUSTED: effect states no facts" T-LABEL
   SB-RESET  s" TRUSTED: TX ( -- renders ) ;" XE-LINE
   SB$ s" the signature does not parse here" XE-FACT-REJECTED
   s" a defer's inputs state no facts" T-LABEL
   SB-RESET  s" defer DI ( renders -- )" XE-LINE
   SB$ s" does not parse" XE-FACT-REJECTED
   s" a defer's facts follow the last outputs, never a return clause" T-LABEL
   SB-RESET  s" defer DE ( -- renders | )" XE-LINE
   SB$ s" does not parse" XE-FACT-REJECTED ;

: XE-FACT-ACCEPTED ( str -- )
   XE-RUN  XE-EXITED @ TTRUE  XE-RC @ 0 T= ;

\ A quotation kept in a slot has only the facts the slot's type states; one a
\ callee only runs charges the caller.
: XE-KEPT-FACTS ( -- )
   s" a typed cell keeps only a quotation its type states the facts of" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE XV [ -- ]" XE-LINE  s" : S ( -- ) ['] EVC XV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   XE-ERR$ s" state `renders`" STR:CONTAINS? TTRUE
   s" a declared output keeps only a quotation its type states the facts of" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" : MK ( -- [ -- ] ) [: EVC ;] ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a defer keeps only a quotation its effect states the facts of" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" defer DV ( -- )" XE-LINE  s" : IN ( -- ) ['] EVC is DV ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a parameter the callee keeps takes only a quotation its type states the facts of" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE XV [ -- ]" XE-LINE  s" : XKEEP ( [ -- ] -- ) XV ! ;" XE-LINE
   s" : K ( -- ) ['] EVC XKEEP ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a parameter the callee only runs charges the caller with its facts" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE XV [ -- ]" XE-LINE  s" : A ( [ -- ] -- ) execute ;" XE-LINE
   s" : R ( -- ) ['] EVC A ;" XE-LINE  s" : S3 ( -- ) ['] R XV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a pointer to a quotation cell keeps the cell's facts" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE XV [ -- ]" XE-LINE
   s" : W ( ^[ -- renders ] -- ) ['] EVC swap ! ;" XE-LINE  s" : C ( -- ) XV W ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   s" a pointer to a cell of quotations that take quotations keeps their inputs' facts" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE D [ -- ]" XE-LINE
   s" TYPED-VARIABLE C [ [ -- renders ] -- ]" XE-LINE
   s" : KEEPD ( [ -- ] -- ) D ! ;" XE-LINE
   s" : W ( ^[ [ -- ] -- ] -- ) ['] KEEPD swap ! ;" XE-LINE
   s" : P ( -- ) C W ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   XE-ERR$ s" : P ( -- ) C W ;" STR:CONTAINS? TTRUE
   s" a join meets its branches' quotation inputs: a quotation that does more than the kept input states is rejected where it is passed" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE XV [ -- ]" XE-LINE  s" : K1 ( [ -- ] -- ) XV ! ;" XE-LINE
   s" : K2 ( [ -- renders ] -- ) execute ;" XE-LINE
   s" : JN ( bool -- ) ['] EVC swap if ['] K2 else ['] K1 then execute ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   XE-ERR$ s" does more than the type that keeps it states" STR:CONTAINS? TTRUE
   s" a join meets its branches' quotation inputs in either branch order" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE XV [ -- ]" XE-LINE  s" : K1 ( [ -- ] -- ) XV ! ;" XE-LINE
   s" : K2 ( [ -- renders ] -- ) execute ;" XE-LINE
   s" : JN ( bool -- ) ['] EVC swap if ['] K1 else ['] K2 then execute ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   XE-ERR$ s" does more than the type that keeps it states" STR:CONTAINS? TTRUE
   s" a word compile, keeps states no facts" T-LABEL
   SB-RESET
   s" : V ( -- ) parse-name drop ;" XE-LINE  s" : C ( -- ) ['] V compile, ;" XE-LINE
   SB$ s" or keep a word without `parses`" XE-FACT-REJECTED
   s" a typed cell whose type states the facts keeps the quotation" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE XR [ -- renders ]" XE-LINE  s" : S2 ( -- ) ['] EVC XR ! ;" XE-LINE
   SB$ XE-RUN  XE-EXITED @ TTRUE  XE-RC @ 0 T=
   s" a defer whose effect states the facts keeps the quotation" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" defer DR ( -- renders )" XE-LINE  s" : IR ( -- ) ['] EVC is DR ;" XE-LINE
   SB$ XE-RUN  XE-EXITED @ TTRUE  XE-RC @ 0 T=
   s" a parameter the callee only runs takes any quotation" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" : A ( [ -- ] -- ) execute ;" XE-LINE  s" : R ( -- ) ['] EVC A ;" XE-LINE
   SB$ XE-RUN  XE-EXITED @ TTRUE  XE-RC @ 0 T=
   s" an unsigned word that returns a throwing quotation loads" T-LABEL
   SB-RESET
   s" : T ( n -- n ) drop 7 throw ;" XE-LINE  s" : MK [: T ;] ;" XE-LINE
   SB$ XE-FACT-ACCEPTED ;

\ A loop's body is judged with the quotation its start holds, so its back edge
\ carries none that does more, nor one whose input takes less; a `leave` goes past the body and may.
: XE-LOOP-FACTS ( -- )
   s" a loop keeps no carried quotation that does more than its start's" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] begin dup XV ! drop [: create , ;] over 0 > until 2drop ;" XE-LINE
   SB$ s" E-LOOP-CARRIED" XE-FACT-REJECTED
   XE-ERR$ s" does more than the one the loop started with" STR:CONTAINS? TTRUE
   XE-ERR$ s" cand.f:2:69" STR:CONTAINS? TTRUE
   XE-ERR$ s" whose type states `creates`" STR:CONTAINS? TTRUE
   s" a loop runs no carried quotation that does more than its start's" T-LABEL
   SB-RESET
   s" : L ( n -- ) [: drop ;] begin 5 over execute drop [: create , ;] over 0 > until 2drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   s" `repeat` carries no quotation that does more than the loop's start's" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] begin dup XV ! over 0 > while drop [: create , ;] repeat 2drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   s" `loop` carries no quotation that does more than the loop's start's" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] swap 0 ?do dup XV ! drop [: create , ;] loop drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   s" the return stack carries no quotation that does more than the loop's start's" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] >r begin r@ XV ! r> drop [: create , ;] >r dup 0 > until r> 2drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   s" a loop may throw where a later pass runs a quotation that may" T-LABEL
   SB-RESET  s" variable BUF" XE-LINE
   s" : L ( n -- ) [: ;] swap 0 ?do dup execute drop [: 5 throw ;] loop drop ;" XE-LINE
   s" : M ( n -- n ) [: drop 2 L BUF ;] catch drop @ ;" XE-LINE
   SB$ s" E-STALE-READ" XE-FACT-REJECTED
   XE-ERR$ s" cand.f:3:46" STR:CONTAINS? TTRUE
   s" a loop carries on the return stack a quotation that returns one that may throw" T-LABEL
   SB-RESET  s" variable BUF  variable BUF2  variable FL" XE-LINE
   s" : L ( n -- ) [: [: dup @ drop ;] FL @ if 5 throw then ;] >r 0 ?do r@ execute BUF swap catch drop @ . r> drop [: [: drop BUF2 5 throw ;] FL @ if 5 throw then ;] >r loop r> drop ;" XE-LINE
   SB$ s" E-STALE-READ" XE-FACT-REJECTED
   s" a loop carries a callback through a word with a declared output" T-LABEL
   SB-RESET  s" variable TOTAL" XE-LINE
   s" : VISIT ( n [ n -- ] -- [ n -- ] ) tuck execute ;" XE-LINE
   s" : SUM ( n -- ) 0 TOTAL !  [: TOTAL +! ;] swap 0 ?do i swap VISIT loop drop ;" XE-LINE
   s" 5 SUM TOTAL @ ." XE-LINE
   SB$ XE-FACT-ACCEPTED
   XE-OUT$ s" 10" STR:CONTAINS? TTRUE
   s" a loop carries a quotation that does no more than its start's" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] begin dup XV ! drop [: 1 + drop ;] over 0 > until 2drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a loop whose start's type states the facts carries the quotation" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XC [ n -- creates ]" XE-LINE
   s" : L ( n -- ) XC @ begin dup XC ! drop [: create , ;] over 0 > until 2drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a loop carries no quotation that recurses when its start lacks the definition's facts" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : GT: ( n -- ) create 0 , [: drop ;] begin dup XV ! drop [: recurse ;] over 0 > until 2drop ;" XE-LINE
   SB$ s" E-LOOP-CARRIED" XE-FACT-REJECTED
   XE-ERR$ s" cand.f:2:81" STR:CONTAINS? TTRUE
   s" a loop whose start's type states the definition's facts carries a quotation that recurses" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- parses creates ]" XE-LINE
   s" : GT: ( n -- ) create 0 , XV @ begin dup XV ! drop [: recurse ;] over 0 > until 2drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" `leave` takes out a quotation that does more than the loop's start's" T-LABEL
   SB-RESET
   s" : L ( n -- ) [: drop ;] swap 0 ?do i 3 = if drop [: create , ;] leave then loop drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a loop keeps no carried quotation whose input takes less than its start's" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE K1 [ -- ]" XE-LINE  s" TYPED-VARIABLE K2 [ -- renders ]" XE-LINE
   s" : T1 ( [ -- ] -- ) K1 ! ;" XE-LINE  s" : T2 ( [ -- renders ] -- ) K2 ! ;" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE  s" defer RW ( -- renders )" XE-LINE
   s" : R ( -- ) [: T2 ;] begin FL @ while drop [: T1 ;] repeat ['] RW swap execute ;" XE-LINE
   SB$ s" E-LOOP-CARRIED" XE-FACT-REJECTED
   XE-ERR$ s" whose input takes less than the one the loop started with" STR:CONTAINS? TTRUE
   XE-ERR$ s" whose input takes no `renders`, or carry one whose input takes `renders`" STR:CONTAINS? TTRUE ;

\ T in line calls F at pos with one `a` that parses or holds a quotation that
\ does; kv declares KV. `a` widens to it, so `[: KV ! ;]` no longer fits.
: XE-WIDEN-CALL ( str str str -- ) {: line:str kv:str pos:str :}
   SB-RESET
   kv XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : F ( a [ a -- ] a -- ) {: x f y :} FL @ if x else y then f execute ;" XE-LINE
   line XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   XE-ERR$ pos STR:CONTAINS? TTRUE ;

\ Where two paths or two arguments of one type meet, the value has the facts of
\ both; each quotation met, and whatever else holds it, keeps its own.
: XE-JOIN-FACTS ( -- )
   s" the join of an if's arms has the facts of its else arm" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : JF ( bool -- ) if [: drop ;] else [: create , ;] then XV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" the join of an if's arms has the facts of its if arm" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : JF ( bool -- ) if [: create , ;] else [: drop ;] then XV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a join leaves the type of the cell it read a quotation from" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : G ( -- ) KV dup @ FL @ if drop [: parse-name drop ;] then swap ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" the same with the read in the if arm" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : G ( -- ) KV dup @ FL @ if else drop [: parse-name drop ;] then swap ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a join leaves the type a later store goes through" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : H ( -- ) KV {: p :} p @ FL @ if drop [: parse-name drop ;] then drop [: parse-name drop ;] p ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" `endof` leaves the type of the cell it read a quotation from" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : E ( n -- ) KV {: p :} case 1 of p @ endof 2 of [: parse-name drop ;] endof [: ;] swap endcase" XE-LINE
   s"    drop [: parse-name drop ;] p ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a `match` arm leaves the type of the cell it read a quotation from" T-LABEL
   SB-RESET
   s" require src/lib/adt/option.f" XE-LINE
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : A ( option<n> -- ) KV {: p :} match option none of p @ endof some of drop [: parse-name drop ;] endof ;match" XE-LINE
   s"    drop [: parse-name drop ;] p ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" `exit` leaves the type of the cell it read a quotation from" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : X ( bool bool -- ) KV {: p :} [: if drop p @ exit then if [: parse-name drop ;] exit then" XE-LINE
   s"    [: parse-name drop ;] p ! [: ;] ;] execute drop ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a join leaves the output type of each quotation it picks from" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : N ( -- ) KV {: p :} FL @ if [: p @ ;] else [: [: parse-name drop ;] ;] then drop [: parse-name drop ;] p ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a join leaves the cell the outputs of the quotations it picks from reach" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : S ( -- ) KV dup @ {: p q :} FL @ if [: p q ;] else [: p [: parse-name drop ;] ;] then execute swap ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" two arguments of one type leave the type of the cell one came from" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : SAME ( a a -- ) 2drop ;" XE-LINE
   s" : S ( -- ) KV {: p :} p @ [: parse-name drop ;] SAME [: parse-name drop ;] p ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" two arguments of one type leave the cell a pointer below them reaches" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : SAME ( a a -- ) 2drop ;" XE-LINE
   s" : S ( -- ) KV dup @ [: parse-name drop ;] swap SAME [: parse-name drop ;] swap ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a pointer and two values of one type leave the cell the pointer reaches" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : STO ( ^a a a -- ) drop swap ! ;" XE-LINE
   s" : S ( -- ) KV dup @ [: parse-name drop ;] swap STO ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" two fields of one type leave the cell a pointer beside them reaches" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" ENUM duo<a> VARIANT nil ;VARIANT VARIANT both FIELD x a FIELD y a ;VARIANT ;ENUM" XE-LINE
   s" : S ( -- ) [: parse-name drop ;] [: KV dup @ ;] execute {: r p q :}" XE-LINE
   s"    r q construct duo both drop [: parse-name drop ;] p ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" two callbacks with one output leave the type of the cell one reads" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : TWO ( [ -- a ] [ -- a ] -- a ) drop execute ;" XE-LINE
   s" : T ( -- ) KV {: p :} [: p @ ;] [: [: parse-name drop ;] ;] TWO drop [: parse-name drop ;] p ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" an unsigned word's input keeps the facts of the cell that kept it" T-LABEL
   SB-RESET
   s" : SAME ( a a -- ) 2drop ;" XE-LINE
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : U dup KV ! [: parse-name drop ;] SAME ;" XE-LINE
   s" : V ( -- ) parse-name drop ;" XE-LINE
   s" : GO ( -- ) ['] V U ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a result of two arguments of one type has the facts of both" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : PICK ( a a -- a ) drop ;" XE-LINE
   s" : P ( -- ) [: ;] [: parse-name drop ;] PICK KV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" an if in a loop leaves the loop's start as it was" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] begin dup XV ! over 0 > if drop [: create , ;] then over 0 > until 2drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   s" `leave` leaves the loop's start as it was" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] swap 0 ?do dup XV ! drop i 3 = if [: create , ;] leave then [: create , ;] loop drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   s" a `leave` arm leaves the back edge's verdict as it was" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] swap 0 ?do dup XV ! i 3 = if drop [: create , ;] leave then" XE-LINE
   s"    drop [: create , ;] loop drop ;" XE-LINE
   SB$ s" E-LOOP-CARRIED" XE-FACT-REJECTED
   s" a join leaves the local the loop's start shares" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] {: q :} q begin dup XV ! drop q over 0 > if drop [: create , ;] then" XE-LINE
   s"    drop [: create , ;] over 0 > until 2drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   s" a join leaves the return-stack cell the loop's start shares" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] dup >r begin dup XV ! drop r> over 0 > if drop [: create , ;] then" XE-LINE
   s"    >r [: create , ;] over 0 > until 2drop r> drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   s" a join of options leaves the member the loop's start shares" T-LABEL
   SB-RESET
   s" require src/lib/adt/option.f" XE-LINE
   s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] begin dup XV ! dup OPTION:SOME true if drop [: create , ;] OPTION:SOME then" XE-LINE
   s"    drop drop [: create , ;] over 0 > until 2drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   s" a literal's second run leaves what its first returned" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : T ( -- ) [: dup drop ;] dup [: ;] swap execute swap [: parse-name drop ;] swap execute drop KV ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a second run of a literal leaves the first run's result" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : T ( -- ) [: dup drop ;] {: f :} [: ;] f execute begin dup KV ! drop" XE-LINE
   s"    [: parse-name drop ;] f execute drop [: parse-name drop ;] FL @ until drop ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" `leave` gives the code after the loop what it took out" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : T ( -- ) [: ;] 3 0 do FL @ if drop [: parse-name drop ;] leave then FL @ if leave then loop KV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a quotation a join only met keeps its own facts" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : SAME ( a a -- ) 2drop ;" XE-LINE
   s" : A ( -- ) [: ;] {: q :} FL @ if q else [: parse-name drop ;] then drop q KV ! ;" XE-LINE
   s" : B ( -- ) [: ;] {: q :} q [: parse-name drop ;] SAME q KV ! ;" XE-LINE
   s" : D ( -- ) [: ;] dup [: parse-name drop ;] swap SAME KV ! ;" XE-LINE
   s" : E ( -- ) [: ;] {: x :} [: parse-name drop ;] x SAME x KV ! ;" XE-LINE
   s" : C ( -- ) [: ;] dup FL @ if drop [: parse-name drop ;] then drop KV ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a cell whose type states the facts takes the joined quotation" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KP [ -- parses ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : G ( -- ) KP dup @ FL @ if drop [: parse-name drop ;] then swap ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a join meets the inputs of literals where one's input is its output and the other's output does more" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : S ( bool -- ) [: ;] swap if [: dup KV ! ;] else [: KV ! [: parse-name drop ;] ;] then execute drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" the met input takes only a quotation both literals' inputs take" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : S ( bool -- ) [: parse-name drop ;] swap if [: dup KV ! ;] else [: KV ! [: parse-name drop ;] ;] then execute drop ;" XE-LINE
   SB$ s" this quotation does more than the type that keeps it states" XE-FACT-REJECTED
   s" a call ends where one literal's input is its output and the other's output does more" T-LABEL
   SB-RESET
   s" defer RW ( -- renders )" XE-LINE  s" : T1 ( [ -- ] -- ) drop ;" XE-LINE
   s" : SAME ( a a -- ) 2drop ;" XE-LINE
   s" : R ( -- ) [: T1 [: RW ;] ;] [: dup T1 ;] SAME ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a call ends where one literal stores its input and the other stores and returns it" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : SAME ( a a -- a ) nip ;" XE-LINE
   s" : S ( -- ) [: ;] [: KV ! [: parse-name drop ;] ;] [: dup KV ! ;] SAME execute drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a join keeps a literal's input its output" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : T ( -- ) [: dup drop ;] {: f :}  [: ;] f execute drop" XE-LINE
   s"    f FL @ if drop [: drop [: ;] ;] then" XE-LINE
   s"    [: parse-name drop ;] swap execute KV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a store literal run twice keeps its pointee its value" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : T ( -- ) [: swap ! ;] {: s :}  KV [: ;] s execute  KV [: parse-name drop ;] s execute ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a loop in one arm leaves the facts of a quotation both arms hold" T-LABEL
   SB-RESET
   s" variable BUF" XE-LINE
   s" : M ( bool -- n ) [: dup @ drop ;] {: q :} q swap if 3 0 do loop then drop BUF q catch drop @ ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a definition with the facts of both arms runs the one an if picks" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : R ( -- ) FL @ if [: ;] else [: parse-name drop ;] then execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" an `of` leaves the type of a quotation both its paths hold" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : E ( n -- ) [: ;] dup rot case >r drop [: parse-name drop ;] r> 1 of drop endof nip endcase KV ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a cell a catch leaves holds the quotation its body returned" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : T ( -- ) [: ;] [: drop [: parse-name drop ;] ;] catch drop KV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a quotation a catch leaves may throw where the one its body returned may" T-LABEL
   SB-RESET
   s" : T ( -- ) [: ;] [: drop [: 5 throw ;] ;] catch drop execute ;" XE-LINE
   s" variable BUF" XE-LINE
   s" : M ( n -- n ) [: drop T BUF ;] catch drop @ ;" XE-LINE
   SB$ s" E-STALE-READ" XE-FACT-REJECTED
   XE-ERR$ s" cand.f:3:44" STR:CONTAINS? TTRUE
   s" a callback is judged with no tail a finished join left instantiable" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : F ( [ a -- ] a a -- ) {: f x y :} FL @ if x else y then f execute ;" XE-LINE
   s" : T ( -- ) [: KV ! ;] [: ;] [: ;] F ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a call judges a callback again once a later input widens its variable" T-LABEL
   s" : T ( -- ) [: parse-name drop ;] [: KV ! ;] [: ;] F ;"
   s" TYPED-VARIABLE KV [ -- ]" s" cand.f:4:51" XE-WIDEN-CALL
   s" a call judges a callback again once a quotation its variable holds widens" T-LABEL
   s" : T ( -- ) [: [: parse-name drop ;] ;] [: KV ! ;] [: [: ;] ;] F ;"
   s" TYPED-VARIABLE KV [ -- [ -- ] ]" s" cand.f:4:63" XE-WIDEN-CALL
   s" a callback whose variable a literal binds takes a ticked word that runs it" T-LABEL
   SB-RESET
   s" : R ( [ -- ] -- ) execute ;" XE-LINE
   s" : G ( a [ a -- ] -- ) execute ;" XE-LINE
   s" : T ( -- ) [: parse-name drop ;] ['] R G ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a call that binds no variable is judged once" T-LABEL
   SB-RESET
   s" : R ( [ -- ] -- ) execute ;" XE-LINE
   s" : H ( [ [ -- parses ] -- ] -- ) [: parse-name drop ;] swap execute ;" XE-LINE
   s" : T ( -- ) ['] R H ;" XE-LINE
   SB$ XE-FACT-ACCEPTED ;

: XE-RUN-LINE ( -- ) s" : RUN ( [ -- ] -- ) execute ;" XE-LINE ;

\ A kept quotation does what each quotation its slot hands it and it only runs
\ does, so the slot's type states those facts too; installing it charges nobody.
: XE-RUN-FACTS ( -- )
   s" a defer keeps a runner only if its effect states what the runner runs" T-LABEL
   SB-RESET  XE-RUN-LINE  s" defer DX ( [ -- renders ] -- )" XE-LINE
   s" : INST ( -- ) [: RUN ;] is DX ;" XE-LINE
   SB$ s" state `renders`" XE-FACT-REJECTED
   XE-ERR$ s" = note: it may run the `[ -- renders ]` the type that keeps it hands it" STR:CONTAINS? TTRUE
   s" a defer keeps a ticked runner only if its effect states what it runs" T-LABEL
   SB-RESET  XE-RUN-LINE  s" defer DX ( [ -- renders ] -- )" XE-LINE
   s" : INST ( -- ) ['] RUN is DX ;" XE-LINE
   SB$ s" state `renders`" XE-FACT-REJECTED
   XE-ERR$ s" = found: [ [ -- ] -- renders ]" STR:CONTAINS? TTRUE
   s" a defer whose effect states what the runner runs keeps it" T-LABEL
   SB-RESET  XE-RUN-LINE  s" defer DX ( [ -- renders ] -- renders )" XE-LINE
   s" : INST ( -- ) [: RUN ;] is DX ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a defer whose effect states what the ticked runner runs keeps it" T-LABEL
   SB-RESET  XE-RUN-LINE  s" defer DX ( [ -- renders ] -- renders )" XE-LINE
   s" : INST ( -- ) ['] RUN is DX ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a typed cell keeps a runner only if its type states what the runner runs" T-LABEL
   SB-RESET  XE-RUN-LINE  s" TYPED-VARIABLE XC [ [ -- renders ] -- ]" XE-LINE
   s" : S ( -- ) [: RUN ;] XC ! ;" XE-LINE
   SB$ s" state `renders`" XE-FACT-REJECTED
   s" a typed cell keeps a ticked runner only if its type states what it runs" T-LABEL
   SB-RESET  XE-RUN-LINE  s" TYPED-VARIABLE XC [ [ -- renders ] -- ]" XE-LINE
   s" : S ( -- ) ['] RUN XC ! ;" XE-LINE
   SB$ s" state `renders`" XE-FACT-REJECTED
   s" a typed cell whose type states what the runner runs keeps it" T-LABEL
   SB-RESET  XE-RUN-LINE  s" TYPED-VARIABLE XC [ [ -- renders ] -- renders ]" XE-LINE
   s" : S ( -- ) [: RUN ;] XC ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a typed cell whose type states what the ticked runner runs keeps it" T-LABEL
   SB-RESET  XE-RUN-LINE  s" TYPED-VARIABLE XC [ [ -- renders ] -- renders ]" XE-LINE
   s" : S ( -- ) ['] RUN XC ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" installing a runner charges the installer nothing" T-LABEL
   SB-RESET  XE-RUN-LINE  s" defer DX ( [ -- renders ] -- renders )" XE-LINE
   s" : INST ( -- ) [: RUN ;] is DX ;" XE-LINE
   s" TYPED-VARIABLE XV [ -- ]" XE-LINE  s" : S ( -- ) ['] INST XV ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a declared output whose type states what the runner runs keeps it" T-LABEL
   SB-RESET  XE-RUN-LINE
   s" : MK2 ( -- [ [ -- renders ] -- renders ] ) [: RUN ;] ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a declared output whose type states what the ticked runner runs keeps it" T-LABEL
   SB-RESET  XE-RUN-LINE
   s" : MK2 ( -- [ [ -- renders ] -- renders ] ) ['] RUN ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a declared output keeps a runner only if its type states what it runs" T-LABEL
   SB-RESET  XE-RUN-LINE
   s" : MK2 ( -- [ [ -- renders ] -- ] ) [: RUN ;] ;" XE-LINE
   SB$ s" state `renders`" XE-FACT-REJECTED
   s" a quotation type inside a quotation type keeps what it is handed" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : W2R ( [ [ -- ] -- ] [ -- ] -- ) swap execute ;" XE-LINE
   s" : C7 ( -- ) [: KV ! ;] [: EVC ;] W2R ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   XE-ERR$ s" : C7 ( -- ) [: KV ! ;] [: EVC ;] W2R ;" STR:CONTAINS? TTRUE
   s" a quotation kept twice is charged at each keeping" T-LABEL
   SB-RESET  XE-RUN-LINE
   s" TYPED-VARIABLE SV [ [ -- renders ] -- renders ]" XE-LINE
   s" TYPED-VARIABLE XN [ [ -- renders ] -- ]" XE-LINE
   s" : S ( -- ) [: RUN ;] dup SV ! XN ! ;" XE-LINE
   SB$ s" state `renders`" XE-FACT-REJECTED
   XE-ERR$ s" : S ( -- ) [: RUN ;] dup SV ! XN ! ;" STR:CONTAINS? TTRUE
   s" a keeping that hands its quotation more than its input type allows names that input" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE SV [ [ -- renders ] -- renders ]" XE-LINE
   s" : MKK2 ( -- [ [ -- ] -- ] ) [: KV ! ;] ;" XE-LINE
   s" : ST2 ( -- ) MKK2 SV ! ;" XE-LINE
   SB$ s" hands it a quotation its input type does not allow" XE-FACT-REJECTED
   XE-ERR$ s" : ST2 ( -- ) MKK2 SV ! ;" STR:CONTAINS? TTRUE
   XE-ERR$ s" state `renders` in the input `[ -- ]` of the quotation's type" STR:CONTAINS? TTRUE
   s" a parameter kept with more than its input type allows is rejected in its own word" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE SV [ [ -- renders ] -- renders ]" XE-LINE
   s" : ST3 ( [ [ -- ] -- ] -- ) SV ! ;" XE-LINE
   SB$ s" hands it a quotation its input type does not allow" XE-FACT-REJECTED
   XE-ERR$ s" : ST3 ( [ [ -- ] -- ] -- ) SV ! ;" STR:CONTAINS? TTRUE
   s" a signed word is saved with the facts its signature states" T-LABEL
   SB-RESET  XE-RUN-LINE
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : K2 ( bool [ -- ] -- ) dup KV ! swap if drop [: EVC ;] then RUN ;" XE-LINE
   s" : C ( -- ) false ['] EVC K2 ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   XE-ERR$ s" : C ( -- ) false ['] EVC K2 ;" STR:CONTAINS? TTRUE
   s" a body's join still reaches its output" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" : KJ ( bool [ -- ] -- [ -- ] ) swap if drop [: EVC ;] then ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   s" a bodyless defer's output keeps what it is handed" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE SV [ [ -- renders ] -- renders ]" XE-LINE
   s" defer DQ ( -- [ [ -- ] -- ] )" XE-LINE
   s" : MKK3 ( -- [ [ -- ] -- ] ) [: KV ! ;] ;" XE-LINE
   s" : INST ( -- ) ['] MKK3 is DQ ;" XE-LINE
   s" : S1 ( -- ) DQ SV ! ;" XE-LINE
   SB$ s" hands it a quotation its input type does not allow" XE-FACT-REJECTED
   XE-ERR$ s" : S1 ( -- ) DQ SV ! ;" STR:CONTAINS? TTRUE
   s" a quotation run where it is made hands on the facts of what it passes on" T-LABEL
   SB-RESET  XE-RUN-LINE
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : GO ( -- ) ['] EVC [: dup RUN ;] execute KV ! ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   XE-ERR$ s" : GO ( -- ) ['] EVC [: dup RUN ;] execute KV ! ;" STR:CONTAINS? TTRUE
   s" the note names only a handed quotation with a fact the keeping type lacks" T-LABEL
   SB-RESET
   s" : RUN2 ( [ -- ] [ -- ] -- ) execute execute ;" XE-LINE
   s" TYPED-VARIABLE SB [ [ -- parses ] [ -- renders ] -- parses ]" XE-LINE
   s" : B ( -- ) [: RUN2 ;] SB ! ;" XE-LINE
   SB$ s" it may run the `[ -- renders ]`" XE-FACT-REJECTED
   XE-ERR$ s" it may run the `[ -- parses ]`" STR:CONTAINS? TFALSE
   s" a quotation passed one its input type does not state, kept by no type, names the passing" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : W ( [ [ -- renders ] -- ] -- ) ['] EVC swap execute ;" XE-LINE
   s" : C ( -- ) [: KV ! ;] W ;" XE-LINE
   SB$ s" the type this quotation is passed as hands it" XE-FACT-REJECTED
   XE-ERR$ s" pass it as a type whose input states no `renders`" STR:CONTAINS? TTRUE ;

\ Line runs under the cell line; the rejection names the `!` that keeps the
\ quotation and the facts the cell's type lacks.
: XE-RECURSE-KEPT ( str str str -- ) {: cell:str line:str at:str :}
   SB-RESET  cell XE-LINE  line XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   XE-ERR$ at STR:CONTAINS? TTRUE
   XE-ERR$ s" state `parses creates` in the type that keeps it" STR:CONTAINS? TTRUE ;

\ NP makes the pointer that line hands to keep's word.
: XE-RECURSE-PTR ( str str -- ) {: keep:str line:str :}
   SB-RESET  s" defer NP ( a -- ^a )" XE-LINE  keep XE-LINE  line XE-LINE ;

\ A quotation that recurses runs its definition, whose facts only its end tells.
: XE-RECURSE-FACTS ( -- )
   s" a cell keeps a quotation that recurses only if its type states the definition's facts" T-LABEL
   s" TYPED-VARIABLE XV [ n -- ]"
   s" : GT: ( n -- ) create 0 , [: recurse ;] XV ! drop ;" s" :2:44" XE-RECURSE-KEPT
   s" the definition's facts count when they come after the keeping" T-LABEL
   s" TYPED-VARIABLE XV [ n -- ]"
   s" : GT: ( n -- ) [: recurse ;] XV ! create , ;" s" :2:33" XE-RECURSE-KEPT
   s" a quotation that runs one that recurses has the definition's facts" T-LABEL
   s" TYPED-VARIABLE XV [ n -- ]"
   s" : GT: ( n -- ) create 0 , [: [: recurse ;] execute ;] XV ! drop ;" s" :2:58" XE-RECURSE-KEPT
   s" a cell whose type states the definition's facts keeps a quotation that recurses" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- parses creates ]" XE-LINE
   s" : GT: ( n -- ) create 0 , [: recurse ;] XV ! drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a cell keeps a quotation that recurses in a definition with no facts" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : W ( n -- ) [: recurse ;] XV ! drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a quotation that recurses, run where it is made or by the word it is passed to, states nothing" T-LABEL
   SB-RESET  s" : RUNQ ( n [ n -- ] -- ) execute ;" XE-LINE
   s" : GT: ( n -- ) dup 0 > if 1- [: recurse ;] execute else create , then ;" XE-LINE
   s" : GU: ( n -- ) dup 0 > if 1- [: recurse ;] RUNQ else create , then ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a pointer to a quotation that recurses fits only a type that states the definition's facts" T-LABEL
   s" : WP ( ^[ n -- ] -- ) drop ;"
   s" : GT: ( n -- ) create 0 , [: recurse ;] NP WP drop ;" XE-RECURSE-PTR
   SB$ s" state `parses creates` in the type that keeps it" XE-FACT-REJECTED
   XE-ERR$ s" :3:44" STR:CONTAINS? TTRUE
   s" : WP ( ^[ n -- parses creates ] -- ) drop ;"
   s" : GT: ( n -- ) create 0 , [: recurse ;] NP WP drop ;" XE-RECURSE-PTR
   SB$ XE-FACT-ACCEPTED
   s" a pointer that shares its type with one to a quotation that recurses fits by the same facts" T-LABEL
   s" : SAME ( ^a ^a -- ) 2drop ;  TYPED-VARIABLE XV [ n -- ]"
   s" : GT: ( n -- ) create 0 , XV [: recurse ;] NP SAME drop ;" XE-RECURSE-PTR
   SB$ s" state `parses creates` in the type that keeps it" XE-FACT-REJECTED
   XE-ERR$ s" :3:47" STR:CONTAINS? TTRUE
   s" two pointers to quotations that recurse fit when each one's own facts are the definition's too" T-LABEL
   s" : SAME ( ^a ^a -- ) 2drop ;"
   s" : GT: ( n -- ) create 0 , [: create 0 , recurse ;] NP [: recurse ;] NP SAME drop ;" XE-RECURSE-PTR
   SB$ XE-FACT-ACCEPTED
   s" a pairing taken back when `catch` finds the body changes its input is not judged" T-LABEL
   s" TYPED-VARIABLE XV [ n -- ]"
   s" : GT: ( n -- ) create 0 , 5 XV [: 2drop true [: recurse ;] NP ;] catch drop 2drop drop ;" XE-RECURSE-PTR
   SB$ XE-FACT-ACCEPTED
   s" a pointer to a quotation that recurses does not fit a type stating a fact the definition lacks" T-LABEL
   s" : WP ( ^[ n -- renders parses creates ] -- ) drop ;"
   s" : GT: ( n -- ) create 0 , [: recurse ;] NP WP drop ;" XE-RECURSE-PTR
   SB$ s" the type states `renders`, which this quotation does not have" XE-FACT-REJECTED
   XE-ERR$ s" :3:44" STR:CONTAINS? TTRUE
   XE-ERR$ s" drop `renders` from the type that keeps it, or keep a word that also has `renders`" STR:CONTAINS? TTRUE
   s" a declared output that states a fact the definition lacks is the definition's" T-LABEL
   SB-RESET  s" defer NP ( a -- ^a )" XE-LINE
   s" : GT: ( n -- ^[ n -- renders ] ) create , [: recurse drop ;] NP ;" XE-LINE
   SB$ s" GT: declares a type that states `renders`, which this quotation does not have, but not `parses creates`, which it has"
      XE-FACT-REJECTED
   XE-ERR$ s" state `parses creates` in place of `renders` in the type GT: declares" STR:CONTAINS? TTRUE
   s" a declared output rejected for a fact the definition lacks infers the quotation's own facts" T-LABEL
   SB-RESET  s" defer NP ( a -- ^a )" XE-LINE
   s" : GT: ( n -- ^[ n -- renders parses creates ] ) create , [: recurse drop ;] NP ;" XE-LINE
   SB$ s" = inferred: n -- ^[ A n -- A parses creates ]" XE-FACT-REJECTED
   s" a declared output rejected for facts it does not state infers the quotation's own facts" T-LABEL
   SB-RESET  s" defer NP ( a -- ^a )" XE-LINE
   s" : GT: ( n -- ^[ n -- ] ) create , [: recurse drop ;] NP ;" XE-LINE
   SB$ s" = inferred: n -- ^[ A n -- A parses creates ]" XE-FACT-REJECTED
   s" pointers to quotations that meet at a join name no type that keeps them" T-LABEL
   s" TYPED-VARIABLE FL bool"
   s" : GT: ( n -- ) create 0 , drop FL @ if [: create 0 , recurse ;] NP else [: drop ;] NP then drop ;" XE-RECURSE-PTR
   SB$ s" `then` takes [ n -- ]; the stack holds [ n -- parses creates ]" XE-FACT-REJECTED
   XE-ERR$ s" :3:87" STR:CONTAINS? TTRUE
   s" pointers to quotations that meet at a back edge name no type that keeps them" T-LABEL
   s" TYPED-VARIABLE FL bool"
   s" : GT: ( n -- ) create 0 , drop [: drop ;] NP begin drop [: create 0 , recurse ;] NP FL @ until drop ;" XE-RECURSE-PTR
   SB$ s" `until` takes [ n -- ]; the stack holds [ n -- parses creates ]" XE-FACT-REJECTED
   XE-ERR$ s" :3:90" STR:CONTAINS? TTRUE
   s" where an `exit` meets the end, they are rejected at the closer" T-LABEL
   s" TYPED-VARIABLE FL bool  defer R0 ( -- renders )"
   s" : GT: ( n -- ^[ n -- parses creates ] ) create 0 , drop FL @ if [: recurse drop ;] NP exit then [: R0 create 0 , create 0 , drop ;] NP ;"
      XE-RECURSE-PTR
   SB$ s" `;` takes [ n -- renders parses creates ]; the stack holds [ n -- parses creates ]" XE-FACT-REJECTED
   XE-ERR$ s" :3:136" STR:CONTAINS? TTRUE ;

\ The child states MAIN as the entry, as an app build does, and clears it after the case.
: XE-ENTRY-PROG ( str -- ) {: line:str :}
   SB-RESET  S\" : XE-ENTRY ( -- ) s\" MAIN\" CHECK:ENTRY! ;" XE-LINE  s" XE-ENTRY" XE-LINE
   s" defer NP ( a -- ^a )  : MAIN ( -- ) ;" XE-LINE  line XE-LINE
   S\" s\" \" CHECK:ENTRY!" XE-LINE ;

\ No type states that a quotation runs the entry, and no type prints it.
: XE-ENTRY-FACTS ( -- )
   s" a pointer to a quotation that runs the entry fits no type" T-LABEL
   s" : WP ( ^[ n -- ] -- ) drop ;  : W ( n -- ) drop [: 0 > drop MAIN ;] NP WP ;" XE-ENTRY-PROG
   SB$ s" this quotation may run the entry `MAIN`, which the type it must match cannot state"
      XE-FACT-REJECTED
   XE-ERR$ s" help: keep only quotations that do not run `MAIN` here, or call `MAIN` outside them"
      STR:CONTAINS? TTRUE
   s" pointers to quotations that meet at a join agree on running the entry" T-LABEL
   s" : W ( bool -- ) if [: ;] NP else [: MAIN ;] NP then drop ;" XE-ENTRY-PROG
   SB$ s" the quotation this one must match may run the entry `MAIN`, which this one does not"
      XE-FACT-REJECTED ;

: XE-PREPARE ( -- )
   FS:CLEANUP-RESET
   s" habu-xe" FS:MKTEMP-DIR XE-ROOT-BUF XE-ROOT-U XE-COPY!

   XE-ROOT FS:CLEANUP-TREE+
   XE-ROOT s" cand.f" XE-CHILD-BUF FS:JOIN-PATH XE-CHILD-U ! ;

: XE-CLEANUP ( -- )
   FS:CLEANUP-RUN
   XE-ROOT FS:EXISTS? TFALSE ;

: XE-MAIN ( -- )
   T-RESET
   XE-PREPARE
   XE-VALUES
   XE-USING
   XE-USING-REJECTED
   XE-FACT-WORDS
   XE-DEFER-FACTS
   XE-KEPT-FACTS
   XE-LOOP-FACTS
   XE-JOIN-FACTS
   XE-RUN-FACTS
   XE-RECURSE-FACTS
   XE-ENTRY-FACTS
   XE-CLEANUP
   T-REPORT
   s" xt-effect: ok" type cr ;

XE-MAIN

;package
