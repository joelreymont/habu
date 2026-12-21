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
\ Each program is written to cand.f and loaded in this process under catch, its
\ rejection captured, so the record names its place in cand.f as a child's did.
\ It loads at top level, as a child's file does, which a load begun inside this
\ package is not: XE-MAIN runs after ;package. A load that ends throws XE-LOADED,
\ so the text that ran it fails either way and gives back every name the program
\ made; the next program meets none.
1 constant XE-LOADED
public
: XE-LOAD-FILE ( -- ) XE-CHILD included  XE-LOADED throw ;
private

: XE-LOAD-RUN ( -- ) s" XT-EFFECT-TEST:XE-LOAD-FILE" evaluate-closed ;

\ The code loading src throws: XE-LOADED when it loads.
: XE-LOAD ( str -- n )
   XE-CHILD swap FS:WRITE-ALL
   REJECTION:CAPTURE  ['] XE-LOAD-RUN catch  REJECTION:BUFFER-OFF ;

: XE-FACT-REJECTED ( str str -- ) {: src:str want:str :}
   src XE-LOAD 70 T=
   REJECTION:BUFFER$ want STR:CONTAINS? TTRUE ;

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

: XE-FACT-ACCEPTED ( str -- ) XE-LOAD XE-LOADED T= ;

\ A quotation kept in a slot has only the facts the slot's type states; one a
\ callee only runs charges the caller.
: XE-KEPT-FACTS ( -- )
   s" a typed cell keeps only a quotation its type states the facts of" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE XV [ -- ]" XE-LINE  s" : S ( -- ) ['] EVC XV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" state `renders`" STR:CONTAINS? TTRUE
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
   REJECTION:BUFFER$ s" : P ( -- ) C W ;" STR:CONTAINS? TTRUE
   s" a join meets its branches' quotation inputs: a quotation that does more than the kept input states is rejected where it is passed" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE XV [ -- ]" XE-LINE  s" : K1 ( [ -- ] -- ) XV ! ;" XE-LINE
   s" : K2 ( [ -- renders ] -- ) execute ;" XE-LINE
   s" : JN ( bool -- ) ['] EVC swap if ['] K2 else ['] K1 then execute ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" does more than the type that keeps it states" STR:CONTAINS? TTRUE
   s" a join meets its branches' quotation inputs in either branch order" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE XV [ -- ]" XE-LINE  s" : K1 ( [ -- ] -- ) XV ! ;" XE-LINE
   s" : K2 ( [ -- renders ] -- ) execute ;" XE-LINE
   s" : JN ( bool -- ) ['] EVC swap if ['] K1 else ['] K2 then execute ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" does more than the type that keeps it states" STR:CONTAINS? TTRUE
   s" a word compile, keeps states no facts" T-LABEL
   SB-RESET
   s" : V ( -- ) parse-name drop ;" XE-LINE  s" : C ( -- ) ['] V compile, ;" XE-LINE
   SB$ s" or keep a word without `parses`" XE-FACT-REJECTED
   s" a typed cell whose type states the facts keeps the quotation" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE XR [ -- renders ]" XE-LINE  s" : S2 ( -- ) ['] EVC XR ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a defer whose effect states the facts keeps the quotation" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" defer DR ( -- renders )" XE-LINE  s" : IR ( -- ) ['] EVC is DR ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a parameter the callee only runs takes any quotation" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" : A ( [ -- ] -- ) execute ;" XE-LINE  s" : R ( -- ) ['] EVC A ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" an unsigned word that returns a throwing quotation loads" T-LABEL
   SB-RESET
   s" : T ( n -- n ) drop 7 throw ;" XE-LINE  s" : MK [: T ;] ;" XE-LINE
   SB$ XE-FACT-ACCEPTED ;

\ The effect of a word that picks one of two forall inputs and returns it.
: XE-PICK-SIG ( -- )
   s" ( read-view<p,p,u8> forall<q,[ read-view<q,q,u8> -- read-view<q,q,u8> ]>" SB-APPEND
   s"  forall<q,[ read-view<q,q,u8> -- read-view<q,q,u8> ]> n" SB-APPEND
   s"  -- read-view<p,p,u8> [ read-view<p,p,u8> -- read-view<p,p,u8> ] )" SB-APPEND ;

\ A join keeps its sides' blocks apart: a quotation that reads a local, joined with a
\ parameter, loads while the word only drops or runs what the join gives; a hand to the
\ join reaches the side that keeps it.
: XE-JOIN-APART ( -- )
   s" a reader a callee joins with a parameter is dropped or run, in either order" T-LABEL
   SB-RESET
   s" : P2 ( [ -- ] [ -- ] n -- [ -- ] ) 0 > IF drop ELSE nip THEN ;" XE-LINE
   s" : W1 ( [ -- ] n -- ) {: c x:n :} [: x drop ;] c 0 P2 drop ;" XE-LINE
   s" : W2 ( [ -- ] n -- ) {: c x:n :} c [: x drop ;] 0 P2 drop ;" XE-LINE
   s" : W3 ( [ -- ] n -- ) {: c x:n :} [: x drop ;] c 0 P2 execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a reader a branch joins with a parameter is dropped or run" T-LABEL
   SB-RESET
   s" : W1 ( [ -- ] n -- ) {: c x:n :} x 0 > IF [: x drop ;] ELSE c THEN drop ;" XE-LINE
   s" : W2 ( [ -- ] n -- ) {: c x:n :} x 0 > IF [: x drop ;] ELSE c THEN execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a branch join of type variables keeps its inputs' blocks apart: a reader only run loads" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XV [ -- ]  TYPED-VARIABLE XF bool" XE-LINE
   s" : RUN1 ( [ -- ] -- ) execute ;" XE-LINE
   s" : W XF @ IF rot THEN RUN1 RUN1 XV ! ;" XE-LINE
   s" : T ( n -- ) {: x:n :} [: ;] [: ;] [: x drop ;] W ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" the same join stores a reader rot may move to the stored input" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XV [ -- ]  TYPED-VARIABLE XF bool" XE-LINE
   s" : RUN1 ( [ -- ] -- ) execute ;" XE-LINE
   s" : W XF @ IF rot THEN RUN1 RUN1 XV ! ;" XE-LINE
   s" : T ( n -- ) {: x:n :} [: x drop ;] [: ;] [: ;] W ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" a back edge or a call meeting type variables keeps its inputs' blocks apart: a reader only run loads" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XV [ -- ]  : RUN1 ( [ -- ] -- ) execute ;" XE-LINE
   s" : SAME2 ( a a -- a a ) ;  : SAME1 ( a a -- a ) drop ;" XE-LINE
   s" : W1 3 0 DO swap LOOP RUN1 RUN1 ;  : W2 SAME2 RUN1 RUN1 ;  : W3 2dup SAME1 drop RUN1 RUN1 ;" XE-LINE
   s" : T1 ( [ -- ] n -- ) {: own x :} [: x . ;] own W1 own XV ! ;" XE-LINE
   s" : T2 ( [ -- ] n -- ) {: own x :} [: x . ;] own W2 own XV ! ;" XE-LINE
   s" : T3 ( [ -- ] n -- ) {: own x :} [: x . ;] own W3 own XV ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" each stores a reader that may stand at the stored cell" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XV [ -- ]  : RUN1 ( [ -- ] -- ) execute ;" XE-LINE
   s" : W 3 0 DO swap LOOP XV ! RUN1 ;" XE-LINE
   s" : T ( n -- ) {: x:n :} [: x . ;] [: ;] W ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   SB-RESET
   s" TYPED-VARIABLE XV [ -- ]  : RUN1 ( [ -- ] -- ) execute ;  : SAME2 ( a a -- a a ) ;" XE-LINE
   s" : W SAME2 XV ! RUN1 ;" XE-LINE
   s" : T ( n -- ) {: x:n :} [: x . ;] [: ;] W ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   SB-RESET
   s" TYPED-VARIABLE XV [ -- ]  : SAME1 ( a a -- a ) drop ;" XE-LINE
   s" : W 2dup SAME1 XV ! drop drop ;" XE-LINE
   s" : T ( n -- ) {: x:n :} [: x . ;] [: ;] W ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" a reader a callee joins with a forall parameter is dropped or run" T-LABEL
   SB-RESET  s" require src/lib/c2-memory.f" XE-LINE
   s" : HOLDQ ( read-view<p,p,u8> [ read-view<p,p,u8> -- read-view<p,p,u8> ] -- read-view<p,p,u8> [ read-view<p,p,u8> -- read-view<p,p,u8> ] ) ;" XE-LINE
   s" : PICK2 " SB-APPEND  XE-PICK-SIG  s"  0 > IF drop HOLDQ ELSE nip HOLDQ THEN ;" XE-LINE
   s" : W1 " SB-APPEND  XE-PICK-SIG
   s"  {: cb c2 x:n :} x 0 > IF [: x drop ;] c2 0 PICK2 drop [: ;] ELSE cb c2 x PICK2 THEN ;" XE-LINE
   s" : W2 " SB-APPEND  XE-PICK-SIG
   s"  {: cb c2 x:n :} x 0 > IF [: x drop ;] c2 0 PICK2 execute [: ;] ELSE cb c2 x PICK2 THEN ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" readers of different blocks joined and run" T-LABEL
   SB-RESET
   s" : P2 ( [ -- ] [ -- ] n -- [ -- ] ) 0 > IF drop ELSE nip THEN ;" XE-LINE
   s" : W1 ( n n -- ) {: x:n y:n :} x 0 > IF 5 {: y:n :} [: x drop ;] [: y drop ;] 0 P2 execute THEN ;" XE-LINE
   s" : W2 ( n n -- ) {: x:n y:n :} x 1 > IF [: x drop ;] ELSE [: y drop ;] THEN execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a reader handed to a join whose second side keeps its input" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XJ [ [ -- ] -- ]" XE-LINE
   s" : RUNH ( [ [ -- ] -- ] -- ) [: ;] swap execute ;" XE-LINE
   s" : W ( bool -- ) 5 {: f:bool x:n :} f IF [: RUNH ;] ELSE [: XJ ! ;] THEN [: drop x drop ;] swap execute ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED ;

\ What a pass carries may stand at the loop's start: the start's keepers judge it, its runs
\ charge the word, and what the start's input is handed goes on to the edge's.
: XE-LOOP-FACTS ( -- )
   s" a loop keeps no carried quotation that does more than its start's" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] begin dup XV ! drop [: create , ;] over 0 > until 2drop ;" XE-LINE
   SB$ s" E-LOOP-CARRIED" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" does more than the one the loop started with" STR:CONTAINS? TTRUE
   REJECTION:BUFFER$ s" cand.f:2:69" STR:CONTAINS? TTRUE
   REJECTION:BUFFER$ s" whose type states `creates`" STR:CONTAINS? TTRUE
   s" a loop that runs the quotation it carries does what that one does" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- ]" XE-LINE
   s" : L ( n -- ) [: drop ;] begin 5 over execute drop [: create , ;] over 0 > until 2drop ;" XE-LINE
   s" : W ( -- ) ['] L XV ! ;" XE-LINE
   SB$ s" :3:21" XE-FACT-REJECTED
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
   REJECTION:BUFFER$ s" cand.f:3:46" STR:CONTAINS? TTRUE
   s" a loop carries on the return stack a quotation that returns one that may throw" T-LABEL
   SB-RESET  s" variable BUF  variable BUF2  variable FL" XE-LINE
   s" : L ( n -- ) [: [: dup @ drop ;] FL @ if 5 throw then ;] >r 0 ?do r@ execute BUF swap catch drop @ . r> drop [: [: drop BUF2 5 throw ;] FL @ if 5 throw then ;] >r loop r> drop ;" XE-LINE
   SB$ s" E-STALE-READ" XE-FACT-REJECTED
   s" a loop carries a callback through a word with a declared output" T-LABEL
   SB-RESET  s" variable TOTAL" XE-LINE
   s" : VISIT ( n [ n -- ] -- [ n -- ] ) tuck execute ;" XE-LINE
   s" : SUM ( n -- ) 0 TOTAL !  [: TOTAL +! ;] swap 0 ?do i swap VISIT loop drop ;" XE-LINE
   s" 5 SUM TOTAL @ ." XE-LINE
   \ A child runs this program: the case reads what it prints.
   SB$ XE-RUN  XE-EXITED @ TTRUE  XE-RC @ 0 T=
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
   REJECTION:BUFFER$ s" cand.f:2:81" STR:CONTAINS? TTRUE
   s" a loop whose start's type states the definition's facts carries a quotation that recurses" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XV [ n -- parses creates ]" XE-LINE
   s" : GT: ( n -- ) create 0 , XV @ begin dup XV ! drop [: recurse ;] over 0 > until 2drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" `leave` takes out a quotation that does more than the loop's start's" T-LABEL
   SB-RESET
   s" : L ( n -- ) [: drop ;] swap 0 ?do i 3 = if drop [: create , ;] leave then loop drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a loop hands what its start's input is handed to the carried quotation's input" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE K1 [ -- ]" XE-LINE  s" TYPED-VARIABLE K2 [ -- renders ]" XE-LINE
   s" : T1 ( [ -- ] -- ) K1 ! ;" XE-LINE  s" : T2 ( [ -- renders ] -- ) K2 ! ;" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE  s" defer RW ( -- renders )" XE-LINE
   s" : R ( -- ) [: T2 ;] begin FL @ while drop [: T1 ;] repeat ['] RW swap execute ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" does more than the type that keeps it states" STR:CONTAINS? TTRUE
   REJECTION:BUFFER$ s" cand.f:7:71" STR:CONTAINS? TTRUE
   s" a loop's carried quotation takes no more than its head is handed" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE K1 [ -- ]" XE-LINE  s" TYPED-VARIABLE K2 [ -- renders ]" XE-LINE
   s" : T1 ( [ -- ] -- ) K1 ! ;" XE-LINE  s" : T2 ( [ -- renders ] -- ) K2 ! ;" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : R ( -- ) [: T2 ;] begin FL @ while drop [: T1 ;] repeat [: ;] swap execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a loop whose start is kept before it carries a quotation that does more" T-LABEL
   SB-RESET  s" TYPED-VARIABLE KP [ -- parses ]  TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z1 ( -- ) [: ;] dup K0 ! 3 0 do drop [: parse-name drop ;] loop KP ! ;" XE-LINE
   s" : Z2 ( n -- ) [: ;] dup K0 ! swap 0 ?do drop [: parse-name drop ;] loop KP ! ;" XE-LINE
   s" : Z3 ( n -- ) [: ;] dup K0 ! swap begin swap drop [: parse-name drop ;] swap 1- dup 0= until" XE-LINE
   s"    drop KP ! ;" XE-LINE
   s" : Z4 ( n -- ) [: ;] dup K0 ! swap begin dup 0 > while swap drop [: parse-name drop ;] swap 1-" XE-LINE
   s"    repeat drop KP ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a pass keeps no carried quotation that does more than the start kept before the loop" T-LABEL
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( -- ) [: ;] dup K0 ! 3 0 do dup K0 ! drop [: parse-name drop ;] loop drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( n -- ) [: ;] dup K0 ! swap 0 ?do dup K0 ! drop [: parse-name drop ;] loop drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( n -- ) [: ;] dup K0 ! swap begin swap dup K0 ! drop [: parse-name drop ;] swap 1-" XE-LINE
   s"    dup 0= until 2drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( n -- ) [: ;] dup K0 ! swap begin dup 0 > while swap dup K0 ! drop [: parse-name drop ;]" XE-LINE
   s"    swap 1- repeat 2drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
   s" a loop's back edge leaves a carried reader's block apart from its start's" T-LABEL
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( n -- ) {: x:n :} [: ;] dup 3 0 do drop [: x drop ;] loop drop K0 ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( n -- ) {: x:n :} [: ;] dup 3 0 do drop [: x drop ;] loop K0 ! drop ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" what a pass hands its head reaches the input of the quotation it carries" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XJ [ -- ]" XE-LINE
   s" : Z ( n -- ) {: x:n :} [: drop ;] 3 0 do [: x drop ;] over execute drop [: XJ ! ;] loop drop ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" cand.f:2:84" STR:CONTAINS? TTRUE
   SB-RESET  s" TYPED-VARIABLE XJ [ -- ]" XE-LINE
   s" : Z ( n -- ) {: x:n :} [: drop ;] begin [: x drop ;] over execute drop [: XJ ! ;] x 0 > until drop ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" cand.f:2:89" STR:CONTAINS? TTRUE
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( -- ) [: drop ;] 3 0 do [: parse-name drop ;] over execute drop [: K0 ! ;] loop drop ;" XE-LINE
   SB$ s" the type the loop started with hands this quotation a quotation its input type does not allow" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" cand.f:2:81" STR:CONTAINS? TTRUE
   s" a pass hands its head a reader the carried quotation drops or runs" T-LABEL
   SB-RESET
   s" : Z ( n -- ) {: x:n :} [: drop ;] 3 0 do [: x drop ;] over execute drop [: drop ;] loop drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   SB-RESET  s" : RUN0 ( [ -- ] -- ) execute ;" XE-LINE
   s" : Z ( n -- ) {: x:n :} [: drop ;] 3 0 do [: x drop ;] over execute drop [: RUN0 ;] loop drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" do and until leave with what the last pass carries, ?do and while may leave with the start" T-LABEL
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]  TYPED-VARIABLE FL bool  defer RW ( -- renders )" XE-LINE
   s" : Z1 ( -- ) 5 {: x:n :} [: x drop ;] 2 0 do drop K0 @ loop K0 ! ;" XE-LINE
   s" : Z2 ( -- ) 5 {: x:n :} [: x drop ;] begin drop K0 @ FL @ until K0 ! ;" XE-LINE
   s" : Z3 ( -- ) [: RW ;] 2 0 do drop K0 @ loop K0 ! ;" XE-LINE
   s" : Z4 ( -- ) 5 {: x:n :} [: x drop ;] 2 0 do drop K0 @ FL @ if leave then loop K0 ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( n -- ) 5 {: n x:n :} [: x drop ;] n 0 ?do drop K0 @ loop K0 ! ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]  TYPED-VARIABLE FL bool" XE-LINE
   s" : Z ( -- ) 5 {: x:n :} [: x drop ;] begin FL @ while drop K0 @ repeat K0 ! ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( -- ) 5 {: x:n :} [: x drop ;] 2 0 do i 0 = if leave then drop K0 @ loop K0 ! ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" a start kept before the loop keeps no reader a later pass carries" T-LABEL
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]  TYPED-VARIABLE FL bool" XE-LINE
   s" STRUCTURE qfrec<a> DERIVE addr FIELD v a ;STRUCTURE  TYPED-VARIABLE K0F qfrec<[ -- ]>" XE-LINE
   s" : Z1 ( -- ) 5 {: x:n :} [: ;] dup K0 ! 2 0 do drop [: x drop ;] loop drop ;" XE-LINE
   s" : Z2 ( -- ) 5 {: x:n :} [: ;] dup K0 ! begin drop [: x drop ;] FL @ until drop ;" XE-LINE
   s" : Z3 ( -- ) 5 {: x:n :} K0 @ dup K0F QFREC:V ! 2 0 do drop [: x drop ;] dup execute loop execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( -- ) 5 {: x:n :} [: ;] dup K0 ! 2 0 do drop [: x drop ;] dup K0 ! loop drop ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( -- ) 5 {: x:n :} [: ;] dup K0 ! 2 0 do dup K0 ! drop [: x drop ;] loop drop ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED ;

\ T in line calls F at pos with one `a` that parses or holds a quotation that
\ does; kv declares KV. `a` widens to it, so `[: KV ! ;]` no longer fits.
: XE-WIDEN-CALL ( str str str -- ) {: line:str kv:str pos:str :}
   SB-RESET
   kv XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : F ( a [ a -- ] a -- ) {: x f y :} FL @ if x else y then f execute ;" XE-LINE
   line XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   REJECTION:BUFFER$ pos STR:CONTAINS? TTRUE ;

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
   s" a literal's second run through a local leaves what its first returned" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : T ( -- ) [: ;] [: dup drop ;] {: f :} f execute [: parse-name drop ;] f execute drop KV ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a run binds what another quotation shares with the one it runs" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : TWO ( [ a -- a ] -- [ a -- a ] [ a -- a ] ) dup ;" XE-LINE
   s" : T ( -- ) [: dup drop ;] TWO [: ;] swap execute swap [: parse-name drop ;] swap execute drop KV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a run binds what a local's declared type names" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : T ( a -- a ) drop [: ;] [: dup drop ;] {: f:a :} f execute [: parse-name drop ;] f execute drop KV ! f ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a second run of a literal leaves the first run's result" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE FL bool" XE-LINE
   s" : T ( -- ) [: dup drop ;] {: f :} [: ;] f execute begin dup KV ! drop" XE-LINE
   s"    [: parse-name drop ;] f execute drop [: parse-name drop ;] FL @ until drop ;" XE-LINE
   SB$ s" does more than the one the loop started with" XE-FACT-REJECTED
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
   REJECTION:BUFFER$ s" cand.f:3:44" STR:CONTAINS? TTRUE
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

\ A hand to a value reaches every quotation the value may be; a keeper's hand is a flow into the kept
\ quotation's input, not a bound on it. Each join case runs in both argument orders.
: XE-W-LINES ( str -- )
   SB-RESET
   s" defer RW ( -- renders )" XE-LINE
   s" : T1 ( [ -- ] -- ) drop ;" XE-LINE
   s" : T2 ( [ -- renders ] -- ) drop ;" XE-LINE
   s" : RUNRW ( [ [ -- renders ] -- ] -- ) [: RW ;] swap execute ;" XE-LINE
   s" : W ( a [ a -- ] a -- ) 2drop drop ;" XE-LINE
   XE-LINE ;
: XE-E-LINES ( str -- )
   SB-RESET
   s" : T1 ( [ -- ] -- ) drop ;" XE-LINE
   s" : T2 ( [ -- renders ] -- ) drop ;" XE-LINE
   s" : PICK2 ( a a -- a ) drop ;" XE-LINE
   XE-LINE ;
: XE-C-LINES ( str -- )
   SB-RESET
   s" defer RW ( -- renders )" XE-LINE
   s" TYPED-VARIABLE K [ -- ]" XE-LINE
   s" TYPED-VARIABLE X [ [ -- renders ] -- [ -- renders ] ]" XE-LINE
   s" : PICK2 ( a a -- a ) drop ;" XE-LINE
   XE-LINE ;
: XE-CLASS-FACTS ( -- )
   s" a callable met with quotations of fewer facts may still run one that renders" T-LABEL
   s" : R ( -- ) [: T1 ;] [: RUNRW ;] [: T2 ;] W ;" XE-W-LINES  SB$ XE-FACT-ACCEPTED
   s" : R ( -- ) [: T2 ;] [: RUNRW ;] [: T1 ;] W ;" XE-W-LINES  SB$ XE-FACT-ACCEPTED
   s" a quotation a joined literal returns is kept by the cell it is stored in" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : S ( bool -- ) [: ;] swap if [: dup KV ! ;] else [: KV ! [: parse-name drop ;] ;] then execute KV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : S ( bool -- ) [: ;] swap if [: KV ! [: parse-name drop ;] ;] else [: dup KV ! ;] then execute KV ! ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a join of literals handed to words of different facts ends" T-LABEL
   s" : R ( -- ) [: dup T1 ;] [: dup T2 ;] PICK2 drop ;" XE-E-LINES  SB$ XE-FACT-ACCEPTED
   s" : R ( -- ) [: dup T2 ;] [: dup T1 ;] PICK2 drop ;" XE-E-LINES  SB$ XE-FACT-ACCEPTED
   s" a joined literal that returns its input loads in either order" T-LABEL
   s" defer RW ( -- renders ) : R ( -- ) [: dup T1 ;] [: drop [: ;] ;] PICK2 [: RW ;] swap execute drop ;" XE-E-LINES
   SB$ XE-FACT-ACCEPTED
   s" defer RW ( -- renders ) : R ( -- ) [: drop [: ;] ;] [: dup T1 ;] PICK2 [: RW ;] swap execute drop ;" XE-E-LINES
   SB$ XE-FACT-ACCEPTED
   s" a kept callable that may return its input passes on the facts it is handed" T-LABEL
   s" : R ( -- ) [: ;] [: drop [: ;] ;] PICK2 dup X ! [: RW ;] swap execute K ! ;" XE-C-LINES
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" : R ( -- ) [: drop [: ;] ;] [: ;] PICK2 dup X ! [: RW ;] swap execute K ! ;" XE-C-LINES
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a parameter two cells keep is judged by its own input type, not by what the first hands" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]" XE-LINE
   s" TYPED-VARIABLE X1 [ [ -- renders ] -- ]" XE-LINE
   s" : U ( [ [ -- renders ] -- ] -- ) dup X0 ! X1 ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" an unsigned word's input two cells keep is bounded by both, not by the first" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]" XE-LINE
   s" TYPED-VARIABLE X1 [ [ -- renders ] -- ]" XE-LINE
   s" : U dup X0 ! X1 ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a literal two cells keep is judged by the input its body allows, not by what the first hands" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]" XE-LINE
   s" TYPED-VARIABLE X1 [ [ -- renders ] -- ]" XE-LINE
   s" : V ( -- ) [: drop ;] dup X0 ! X1 ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a literal handed to RECURSE and then kept is judged by the input its body allows" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X1 [ [ -- renders ] -- ]" XE-LINE
   s" : U ( [ [ -- ] -- ] -- ) drop [: drop ;] dup RECURSE X1 ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a quotation two cells keep through a parameter does no more than each states" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]" XE-LINE
   s" TYPED-VARIABLE X1 [ [ -- renders ] -- ]" XE-LINE
   s" : WR ( [ -- renders ] -- ) execute ;" XE-LINE
   s" : U ( [ [ -- renders ] -- ] -- ) dup X0 ! X1 ! ;" XE-LINE
   s" : Z ( -- ) [: WR ;] U ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" : Z ( -- ) [: WR ;] U ;" STR:CONTAINS? TTRUE
   s" an unsigned word handing a callee that runs it a quotation on its own return rows loads" T-LABEL
   SB-RESET
   s" : STOW ( [ -- | U -- U ] | U -- [ -- | U -- U ] | U ) ;" XE-LINE
   s" : RUNQ ( [ -- ] -- ) execute ;  : T2 STOW RUNQ ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" an input handed to a call above a literal keeps its own type" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KR [ -- renders ]" XE-LINE
   s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" defer RW ( -- renders ) : PICK2 ( a a -- a ) drop ; : U dup [: RW ;] swap PICK2 drop K0 ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a call's result still carries the input handed to it" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KR [ -- renders ]" XE-LINE
   s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" defer RW ( -- renders ) : PICK2 ( a a -- a ) drop ; : U [: ;] swap PICK2 K0 ! ; : Z ( -- ) [: RW ;] U ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" a hand to a fetched quotation is bounded by the input type of the cell it came from" T-LABEL
   SB-RESET
   s" defer RW ( -- renders )" XE-LINE
   s" TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]" XE-LINE
   s" : PICK2 ( a a -- a ) drop ;" XE-LINE
   s" : S ( -- ) [: K0 ! ;] X0 ! ;  : W over X0 ! swap PICK2 ;" XE-LINE
   s" : Z ( -- ) [: drop ;] X0 @ W [: RW ;] swap execute ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" : Z ( -- ) [: drop ;] X0 @ W [: RW ;] swap execute ;" STR:CONTAINS? TTRUE
   s" a runner handing a factless quotation to an input stating renders is kept by a cell stating it" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE Y1 [ [ [ -- renders ] -- ] -- ]" XE-LINE
   s" : RUN0 ( [ [ -- ] -- ] -- ) [: ;] swap execute ;" XE-LINE
   s" : V ( -- ) [: RUN0 ;] Y1 ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a RECURSE that keeps a literal leaves its own input's input type the bound" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]" XE-LINE
   s" : U ( [ [ -- ] -- ] -- ) dup X0 ! [: drop ;] RECURSE ['] EVC swap execute ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" ['] EVC swap execute ;" STR:CONTAINS? TTRUE
   s" a hand to an inferred word's result reaches the argument it may return" T-LABEL
   SB-RESET
   s" defer RW ( -- renders )  TYPED-VARIABLE X0 [ [ -- ] -- ]  TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : PICK2 ( a a -- a ) drop ;  : W0 ( [ -- ] -- ) execute ;" XE-LINE
   s" : U dup X0 ! [: W0 ;] PICK2 ;  : Z ( -- ) [: K0 ! ;] U [: RW ;] swap execute ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   s" an inferred word's result runs what it is handed; the argument it may return does not" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KR [ -- renders ]  TYPED-VARIABLE XR [ [ -- renders ] -- ]" XE-LINE
   s" : T2E ( [ -- renders ] -- ) execute ;  : PICK2 ( a a -- a ) drop ;" XE-LINE
   s" : U dup XR ! [: T2E ;] PICK2 ;  : Z ( -- ) [: KR ! ;] U drop ;" XE-LINE
   SB$ XE-FACT-ACCEPTED ;

: XE-RUN-LINE ( -- ) s" : RUN ( [ -- ] -- ) execute ;" XE-LINE ;

\ H, which states no signature, keeps its input in KP and returns it.
: XE-KEEP-RETURN-LINES ( -- )
   SB-RESET
   s" TYPED-VARIABLE KP [ -- parses ]  TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : H dup KP ! ;" XE-LINE ;

\ H, the line h, keeps its input in X0, whose type hands it no facts, and runs it
\ with KR's.
: XE-KEEP-LINES ( str -- ) {: h:str :}
   SB-RESET
   s" TYPED-VARIABLE K0 [ -- ]  TYPED-VARIABLE X0 [ [ -- ] -- ]" XE-LINE
   s" TYPED-VARIABLE KR [ -- renders ]" XE-LINE
   h XE-LINE ;
: XE-KEEP-RUN-LINES ( -- ) s" : H dup X0 ! KR @ swap execute ;" XE-KEEP-LINES ;
\ Z hands H a quotation that keeps what it is handed in K0.
: XE-KEEP-RUN-REJECTED ( str -- )
   XE-KEEP-LINES  s" : Z ( -- ) [: K0 ! ;] H ;" XE-LINE
   SB$ s" hands it a quotation its input type does not allow" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" : Z ( -- ) [: K0 ! ;] H ;" STR:CONTAINS? TTRUE ;

\ A kept quotation does what each quotation its slot hands it and it only runs
\ does, so the slot's type states those facts too; installing it charges nobody.
: XE-RUN-FACTS ( -- )
   s" a defer keeps a runner only if its effect states what the runner runs" T-LABEL
   SB-RESET  XE-RUN-LINE  s" defer DX ( [ -- renders ] -- )" XE-LINE
   s" : INST ( -- ) [: RUN ;] is DX ;" XE-LINE
   SB$ s" state `renders`" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" = note: it may run the `[ -- renders ]` the type that keeps it hands it" STR:CONTAINS? TTRUE
   s" a defer keeps a ticked runner only if its effect states what it runs" T-LABEL
   SB-RESET  XE-RUN-LINE  s" defer DX ( [ -- renders ] -- )" XE-LINE
   s" : INST ( -- ) ['] RUN is DX ;" XE-LINE
   SB$ s" state `renders`" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" = found: [ [ -- ] -- renders ]" STR:CONTAINS? TTRUE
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
   s" a runner of an input stating renders, bare or boxed, handed none, renders nothing, itself or a copy" T-LABEL
   SB-RESET  s" TYPED-VARIABLE KT [ [ -- ] -- ]" XE-LINE
   s" : RUNR ( [ -- renders ] -- ) execute ;" XE-LINE
   s" : W ( a -- [ a a -- ] ) drop [: 2drop ;] ;  : TKA ( a [ a a -- ] -- a ) drop ;" XE-LINE
   s" : Z1 ( -- ) [: RUNR ;] KT ! ;  : Z2 ( -- ) ['] RUNR KT ! ;" XE-LINE
   s" : Z3 ( -- ) [: RUNR ;] dup W TKA KT ! ;" XE-LINE
   s" TYPED-VARIABLE K0 [ -- ]  : Z4 ( -- ) [: ;] [: RUNR ;] execute ;  : Z5 ( -- ) ['] Z4 K0 ! ;" XE-LINE
   s" defer RW ( -- renders )  : IDR ( [ -- renders ] -- [ -- renders ] ) ;  : PASS ( a -- a ) ;" XE-LINE
   s" TYPED-VARIABLE KQR [ [ -- ] -- [ -- renders ] ]" XE-LINE
   s" : O3 ( -- ) [: IDR ;] dup PASS [: ;] swap execute execute KQR ! ;" XE-LINE
   s" : O4 ( -- ) [: IDR ;] dup KQR ! PASS [: ;] swap execute execute ;" XE-LINE
   s" : O5 ( -- ) [: IDR ;] dup [: ;] swap execute execute KQR ! ;" XE-LINE
   s" STRUCTURE qbox<a> FIELD v a ;STRUCTURE  TYPED-VARIABLE KB [ qbox<[ -- ]> -- ]" XE-LINE
   s" : RUNB ( qbox<[ -- renders ]> -- ) QBOX:UNMAKE execute ;  : B1 ( -- ) [: RUNB ;] KB ! ;" XE-LINE
   s" : B2 ( -- ) [: ;] QBOX:MAKE [: RUNB ;] execute ;  : B3 ( -- ) ['] B2 K0 ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a runner kept or run, ticked or a literal, once or twice, is charged only what each copy is handed" T-LABEL
   SB-RESET  s" TYPED-VARIABLE KT [ [ -- ] -- ]  defer RW ( -- renders )  : PASS ( a -- a ) ;" XE-LINE
   s" : RUNR ( [ -- renders ] -- ) execute ;" XE-LINE
   s" : Z1 ( -- ) ['] RUNR dup KT ! ['] RW swap execute ;" XE-LINE
   s" : Z2 ( -- ) [: RUNR ;] dup KT ! ['] RW swap execute ;" XE-LINE
   s" : Z3 ( -- ) ['] RUNR dup ['] RW swap execute KT ! ;" XE-LINE
   s" : Z4 ( -- ) ['] RUNR dup PASS KT ! ['] RW swap PASS execute ;" XE-LINE
   s" : Z5 ( bool -- ) ['] RUNR swap if KT ! else ['] RW swap execute then ;" XE-LINE
   s" TYPED-VARIABLE KR [ [ -- renders ] -- renders ]  TYPED-VARIABLE KP [ [ -- ] -- parses ]" XE-LINE
   s" : Z6 ( -- ) [: RUNR ;] PASS dup KT ! KR ! ;  : Z7 ( -- ) [: RUNR ;] dup PASS KT ! KR ! ;" XE-LINE
   s" : Z8 ( -- ) [: RUNR ;] PASS dup KR ! KT ! ;  : Z9 ( -- ) [: RUNR ;] PASS dup KP ! dup KT ! KR ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" what a copy is handed when run still charges the body that runs it" T-LABEL
   SB-RESET  s" TYPED-VARIABLE KT [ [ -- ] -- ]  defer RW ( -- renders )  TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : RUNR ( [ -- renders ] -- ) execute ;" XE-LINE
   s" : Z ( -- ) [: ['] RUNR dup KT ! ['] RW swap execute ;] K0 ! ;" XE-LINE
   SB$ s" state `renders`" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" : Z ( -- ) [: ['] RUNR dup KT ! ['] RW swap execute ;] K0 ! ;" STR:CONTAINS? TTRUE
   s" a quotation type inside a quotation type keeps what it is handed" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : W2R ( [ [ -- ] -- ] [ -- ] -- ) swap execute ;" XE-LINE
   s" : C7 ( -- ) [: KV ! ;] [: EVC ;] W2R ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" : C7 ( -- ) [: KV ! ;] [: EVC ;] W2R ;" STR:CONTAINS? TTRUE
   s" a literal a cell keeps is handed what its own body takes, in any order" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XK [ [ -- ] -- ]" XE-LINE
   s" : Z1 ( -- ) 5 {: x:n :} [: drop ;] dup XK ! [: x drop ;] swap execute ;" XE-LINE
   s" : Z2 ( -- ) 5 {: x:n :} [: drop ;] dup [: x drop ;] swap execute XK ! ;" XE-LINE
   s" : Z3 ( bool -- ) 5 {: f x:n :} [: drop ;] f if XK ! else [: x drop ;] swap execute then ;" XE-LINE
   s" : Z4 ( bool -- ) 5 {: f x:n :} [: drop ;] f 0= if [: x drop ;] swap execute else XK ! then ;" XE-LINE
   s" : Z5 ( -- ) 5 {: x:n :} [: drop ;] dup XK ! dup XK ! [: x drop ;] swap execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a quotation whose own body may keep its input is not handed a reader, stored or not" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XK [ [ -- ] -- ]" XE-LINE
   s" : Z ( -- ) 5 {: x:n :} XK @ [: x drop ;] swap execute ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   SB-RESET  s" TYPED-VARIABLE XK [ [ -- ] -- ]" XE-LINE
   s" : W ( [ [ -- ] -- ] -- ) 5 {: c x:n :} c XK ! [: x drop ;] c execute ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   SB-RESET  s" TYPED-VARIABLE XK [ [ -- ] -- ]  TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( -- ) 5 {: x:n :} [: K0 ! ;] dup [: x drop ;] swap execute XK ! ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   SB-RESET  s" TYPED-VARIABLE XK [ [ -- ] -- ]" XE-LINE
   s" : Z ( bool -- ) 5 {: f x:n :} [: XK @ execute ;] f if XK ! else [: x drop ;] swap execute then ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   SB-RESET  s" TYPED-VARIABLE XK [ [ -- ] -- ]" XE-LINE
   s" : Z ( bool -- ) 5 {: f x:n :} [: XK @ execute ;] f 0= if [: x drop ;] swap execute else XK ! then ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   SB-RESET  s" TYPED-VARIABLE XK [ [ -- ] -- ]" XE-LINE
   s" : Z ( -- ) 5 {: x:n :} [: drop ;] dup XK ! drop XK @ [: x drop ;] swap execute ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" a quotation kept twice is charged at each keeping" T-LABEL
   SB-RESET  XE-RUN-LINE
   s" TYPED-VARIABLE SV [ [ -- renders ] -- renders ]" XE-LINE
   s" TYPED-VARIABLE XN [ [ -- renders ] -- ]" XE-LINE
   s" : S ( -- ) [: RUN ;] dup SV ! XN ! ;" XE-LINE
   SB$ s" state `renders`" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" : S ( -- ) [: RUN ;] dup SV ! XN ! ;" STR:CONTAINS? TTRUE
   s" a keeping that hands its quotation more than its input type allows names that input" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE SV [ [ -- renders ] -- renders ]" XE-LINE
   s" : MKK2 ( -- [ [ -- ] -- ] ) [: KV ! ;] ;" XE-LINE
   s" : ST2 ( -- ) MKK2 SV ! ;" XE-LINE
   SB$ s" hands it a quotation its input type does not allow" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" : ST2 ( -- ) MKK2 SV ! ;" STR:CONTAINS? TTRUE
   REJECTION:BUFFER$ s" state `renders` in the input `[ -- ]` of the quotation's type" STR:CONTAINS? TTRUE
   s" a parameter kept with more than its input type allows is rejected in its own word" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" TYPED-VARIABLE SV [ [ -- renders ] -- renders ]" XE-LINE
   s" : ST3 ( [ [ -- ] -- ] -- ) SV ! ;" XE-LINE
   SB$ s" hands it a quotation its input type does not allow" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" : ST3 ( [ [ -- ] -- ] -- ) SV ! ;" STR:CONTAINS? TTRUE
   s" a quotation that stores through the pointer it is handed does more than that pointer's type states" T-LABEL
   SB-RESET
   s" : PN ( -- ) parse-name drop ;" XE-LINE
   s" : W ( [ ^[ -- ] -- ] -- ) drop ;" XE-LINE
   s" : Z ( -- ) [: ['] PN swap ! ;] W ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" : Z ( -- ) [: ['] PN swap ! ;] W ;" STR:CONTAINS? TTRUE
   s" a signed word is saved with the facts its signature states" T-LABEL
   SB-RESET  XE-RUN-LINE
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : K2 ( bool [ -- ] -- ) dup KV ! swap if drop [: EVC ;] then RUN ;" XE-LINE
   s" : C ( -- ) false ['] EVC K2 ;" XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" : C ( -- ) false ['] EVC K2 ;" STR:CONTAINS? TTRUE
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
   REJECTION:BUFFER$ s" : S1 ( -- ) DQ SV ! ;" STR:CONTAINS? TTRUE
   s" a quotation run where it is made hands on the facts of what it passes on" T-LABEL
   SB-RESET  XE-RUN-LINE
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : GO ( -- ) ['] EVC [: dup RUN ;] execute KV ! ;" XE-LINE
   SB$ s" E-MISMATCH" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" : GO ( -- ) ['] EVC [: dup RUN ;] execute KV ! ;" STR:CONTAINS? TTRUE
   s" the note names only a handed quotation with a fact the keeping type lacks" T-LABEL
   SB-RESET
   s" : RUN2 ( [ -- ] [ -- ] -- ) execute execute ;" XE-LINE
   s" TYPED-VARIABLE SB [ [ -- parses ] [ -- renders ] -- parses ]" XE-LINE
   s" : B ( -- ) [: RUN2 ;] SB ! ;" XE-LINE
   SB$ s" it may run the `[ -- renders ]`" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" it may run the `[ -- parses ]`" STR:CONTAINS? TFALSE
   s" the note names the hand the keeping type states, not what reaches the run" T-LABEL
   SB-RESET  s" defer RW ( -- renders )  defer RP ( -- parses )" XE-LINE
   s" TYPED-VARIABLE YB [ [ [ -- renders parses ] -- parses ] -- renders ]" XE-LINE
   s" : RUNX ( [ [ -- renders parses ] -- renders ] -- ) [: RW RP ;] swap execute ;" XE-LINE
   s" : Z ( -- ) [: RUNX ;] YB ! ;" XE-LINE
   SB$ s" it may run the `[ [ -- renders parses ] -- parses ]` the type that keeps it hands it"
   XE-FACT-REJECTED
   s" the note names a declared input's hand, not the literal's copy of it" T-LABEL
   SB-RESET  s" TYPED-VARIABLE XB [ [ -- ] -- renders parses ]  TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" TYPED-VARIABLE YPR [ [ [ -- parses ] -- renders ] -- ]" XE-LINE
   s" : H ( [ [ [ -- parses ] -- renders ] -- ] n -- ) 0= if YPR ! else" XE-LINE
   s"    drop [: dup XB ! K0 @ swap execute ;] 0 RECURSE then ;" XE-LINE
   SB$ s" it may run the `[ [ -- parses ] -- renders ]` the type that keeps it hands it"
   XE-FACT-REJECTED
   s" a quotation passed one its input type does not state, kept by no type, names the passing" T-LABEL
   SB-RESET
   S\" : EVC ( -- ) s\" 1 drop\" evaluate-closed ;" XE-LINE
   s" TYPED-VARIABLE KV [ -- ]" XE-LINE
   s" : W ( [ [ -- renders ] -- ] -- ) ['] EVC swap execute ;" XE-LINE
   s" : C ( -- ) [: KV ! ;] W ;" XE-LINE
   SB$ s" the type this quotation is passed as hands it" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" pass it as a type whose input states no `renders`" STR:CONTAINS? TTRUE
   s" a word that keeps its input and runs it hands its caller's quotation what the run hands" T-LABEL
   s" : H dup X0 ! KR @ swap execute ;" XE-KEEP-RUN-REJECTED
   s" a word that runs its input from the return stack hands it what the run hands" T-LABEL
   s" : H dup X0 ! >r KR @ r> execute ;" XE-KEEP-RUN-REJECTED
   s" a word that runs its input from a local through the return stack hands it what the run hands" T-LABEL
   s" : H {: q :} q >r q X0 ! KR @ r> execute ;" XE-KEEP-RUN-REJECTED
   s" a word that hands its kept input to a runner that keeps it hands it what the run hands" T-LABEL
   s" : RUN2 dup X0 ! execute ;  : H dup X0 ! KR @ swap RUN2 ;" XE-KEEP-RUN-REJECTED
   s" a word that keeps its input and passes it through a chooser hands it what the run hands" T-LABEL
   s" : SEL ( a a -- a ) drop ;  : H dup X0 ! [: drop ;] SEL KR @ swap execute ;" XE-KEEP-RUN-REJECTED
   s" a word that keeps its input and runs it in a literal hands it what the run hands" T-LABEL
   s" : H dup X0 ! KR @ swap [: dup X0 ! execute ;] execute ;" XE-KEEP-RUN-REJECTED
   s" a word that runs its input in a literal that keeps it hands it what the run hands" T-LABEL
   s" : H KR @ swap [: dup X0 ! execute ;] execute ;" XE-KEEP-RUN-REJECTED
   s" a word that runs its input from a local a literal reads hands it what the run hands" T-LABEL
   s" : H {: q :} q X0 ! KR @ [: q execute ;] execute ;" XE-KEEP-RUN-REJECTED
   s" a word that catches its input in a literal that keeps it hands it what the run hands" T-LABEL
   s" : H KR @ swap [: dup X0 ! catch drop ;] execute ;" XE-KEEP-RUN-REJECTED
   s" a literal that keeps its input across the return stack and runs it hands it what the run hands" T-LABEL
   s" : H KR @ swap [: swap >r dup X0 ! r> swap execute ;] execute ;" XE-KEEP-RUN-REJECTED
   s" a word that runs its input three calls down hands it what the run hands" T-LABEL
   s" : R1 dup X0 ! execute ;  : R2 R1 ;  : R3 dup X0 ! R2 ;  : H KR @ swap R3 ;" XE-KEEP-RUN-REJECTED
   s" a word whose helper keeps its input and returns it hands it what the run hands" T-LABEL
   s" : PICKQ dup X0 ! ;  : H PICKQ KR @ swap execute ;" XE-KEEP-RUN-REJECTED
   s" a word that runs its input through a ticked runner hands it what the run hands" T-LABEL
   s" : RUN1 dup X0 ! execute ;  : H KR @ swap ['] RUN1 execute ;" XE-KEEP-RUN-REJECTED
   s" two literals of one shape, each run on its own quotation, keep only what each is handed" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE XP [ -- parses ]  TYPED-VARIABLE KT [ -- ]" XE-LINE
   s" : T ( -- ) [: parse-name drop ;] [: dup XP ! ;] execute drop  [: ;] [: dup XP ! ;] execute execute ;" XE-LINE
   s" : U ( -- ) ['] T KT ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a word that keeps its input and runs it loads alone" T-LABEL
   XE-KEEP-RUN-LINES  SB$ XE-FACT-ACCEPTED
   s" a word that keeps its input and runs it takes a quotation that keeps nothing" T-LABEL
   XE-KEEP-RUN-LINES  s" : Z ( -- ) [: drop ;] H ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a literal kept and run on a parsing quotation parses only where it runs" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]" XE-LINE
   s" : Z ( -- ) [: parse-name drop ;] [: ( [ -- ] -- ) execute ;] dup X0 ! execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a literal kept and run on a parsing quotation it keeps is rejected" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]  TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : Z ( -- ) [: parse-name drop ;] [: ( [ -- ] -- ) K0 ! ;] dup X0 ! execute ;" XE-LINE
   SB$ s" :2:68" XE-FACT-REJECTED
   s" a word whose literal runs its input and is kept parses only where it runs" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]" XE-LINE
   s" : H6 ( [ -- ] -- ) [: ( [ -- ] -- ) execute ;] dup >r execute r> X0 ! ;" XE-LINE
   s" : Z ( -- ) [: parse-name drop ;] H6 ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a word whose literal keeps its input and is kept takes no parsing quotation" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]  TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : H6 ( [ -- ] -- ) [: ( [ -- ] -- ) K0 ! ;] dup >r execute r> X0 ! ;" XE-LINE
   s" : Z ( -- ) [: parse-name drop ;] H6 ;" XE-LINE
   SB$ s" :3:34" XE-FACT-REJECTED
   s" an unsigned word whose literal runs its input and is kept by a callback parses only where it runs" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]" XE-LINE
   s" : RUNG ( a [ a -- ] -- ) execute ;" XE-LINE
   s" : H {: p g :} [: ( [ -- ] -- ) execute ;] {: q :} p q execute q g RUNG ;" XE-LINE
   s" : Z ( -- ) [: parse-name drop ;] [: X0 ! ;] H ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" an unsigned word whose literal keeps its input and is kept by a callback takes no parsing quotation" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- ] -- ]  TYPED-VARIABLE K0 [ -- ]" XE-LINE
   s" : RUNG ( a [ a -- ] -- ) execute ;" XE-LINE
   s" : H {: p g :} [: ( [ -- ] -- ) K0 ! ;] {: q :} p q execute q g RUNG ;" XE-LINE
   s" : Z ( -- ) [: parse-name drop ;] [: X0 ! ;] H ;" XE-LINE
   SB$ s" :4:45" XE-FACT-REJECTED
   s" an unsigned word that keeps its input and returns it returns what it was handed" T-LABEL
   XE-KEEP-RETURN-LINES  s" : Z ( -- ) [: parse-name drop ;] H KP ! ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" what an unsigned word returns of its input is judged where the caller keeps it" T-LABEL
   XE-KEEP-RETURN-LINES  s" : Z ( -- ) [: parse-name drop ;] H K0 ! ;" XE-LINE
   SB$ s" :3:39" XE-FACT-REJECTED
   s" a word whose literal is kept by a keeper that allows it before it runs loads" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- parses ] -- parses ]" XE-LINE
   s" : H8 ( [ -- ] -- ) [: ( [ -- ] -- ) execute ;] dup X0 ! execute ;" XE-LINE
   s" : Z ( -- ) [: parse-name drop ;] H8 ;" XE-LINE
   SB$ XE-FACT-ACCEPTED ;

\ D, the line d, takes a quotation and a count; W hands it one that does nothing, and K
\ keeps W where no fact is stated, on line 5.
: XE-OWN-LINES ( str -- ) {: d:str :}
   SB-RESET  s" TYPED-VARIABLE KZ [ -- ]  STRUCTURE qbox<a> FIELD v a ;STRUCTURE" XE-LINE
   s" : PN ( -- ) parse-name drop ;" XE-LINE
   d XE-LINE  s" : W ( -- ) [: ;] 1 D ;" XE-LINE  s" : K ( -- ) ['] W KZ ! ;" XE-LINE ;
: XE-OWN-PARSES ( str -- ) XE-OWN-LINES  SB$ s" :5:21" XE-FACT-REJECTED ;
: XE-OWN-PLAIN ( str -- ) XE-OWN-LINES  SB$ XE-FACT-ACCEPTED ;

\ A word that runs its caller's quotation or one of its own in its place does what its own
\ does, whatever its input states and whether or not it states one.
: XE-OWN-REPLACED ( -- )
   s" a loop that puts the word's own parsing quotation for its input parses" T-LABEL
   s" : D ( [ -- parses ] n -- ) 0 ?do drop [: PN ;] loop execute ;" XE-OWN-PARSES
   s" : D ( [ -- ] n -- ) 0 ?do drop [: PN ;] loop execute ;" XE-OWN-PARSES
   s" : D ( [ -- ] n -- ) begin dup 0 > while 1- nip [: PN ;] swap repeat drop execute ;" XE-OWN-PARSES
   s" : D 0 ?do drop [: PN ;] loop execute ;" XE-OWN-PARSES
   s" a loop that puts the word's own plain quotation for its input does not parse" T-LABEL
   s" : D ( [ -- parses ] n -- ) 0 ?do drop [: ;] loop execute ;" XE-OWN-PLAIN
   s" : D 0 ?do drop [: ;] loop execute ;" XE-OWN-PLAIN
   s" a branch that puts the word's own parsing quotation for an input of no stated type parses" T-LABEL
   s" : D 0= if drop [: PN ;] then execute ;" XE-OWN-PARSES
   s" : D 0= if [: PN ;] nip then execute ;" XE-OWN-PARSES
   s" a loop's own quotation that parses by a later RECURSE parses" T-LABEL
   s" : D ( [ -- ] n -- ) 0= IF execute ELSE drop [: ;] 1 0 ?do drop [: [: PN ;] 0 recurse ;] loop execute THEN ;" XE-OWN-PARSES
   s" : D ( [ -- ] n -- ) 0= IF execute ELSE drop [: ;] 2 0 ?do dup execute drop [: [: PN ;] 0 recurse ;] loop drop THEN ;" XE-OWN-PARSES
   s" what a loop leaves is kept only where its type states what a later RECURSE runs" T-LABEL
   s" : D ( [ -- ] n -- ) 0= IF execute ELSE drop [: ;] 1 0 ?do drop [: [: PN ;] 0 recurse ;] loop KZ ! THEN ;" XE-OWN-LINES
   SB$ s" :3:97" XE-FACT-REJECTED ;

\ Storage a signature states keeps only what it states, whatever word stores there: SPUT and
\ NPUT have no checked body.
: XE-STATED-STORE ( str -- ) {: h:str :}
   SB-RESET  s" STRUCTURE pslot<a> FIELD at n ;STRUCTURE" XE-LINE
   s" defer SPUT ( a pslot<a> -- )  defer NPUT ( a ^a -- )  : IDV ( a -- a ) ;" XE-LINE
   h XE-LINE ;
: XE-STATED-STORAGE ( -- )
   s" a pointer a word takes holds only what its stated type does" T-LABEL
   s" : H ( ^[ -- ] -- ) IDV [: parse-name drop ;] swap ! ;" XE-STATED-STORE
   SB$ s" :3:51" XE-FACT-REJECTED
   s" : H ( ^[ -- ] -- ) [: parse-name drop ;] swap NPUT ;" XE-STATED-STORE
   SB$ s" :3:47" XE-FACT-REJECTED
   s" : H ( ^[ -- parses ] -- ) [: parse-name drop ;] swap NPUT ;" XE-STATED-STORE
   SB$ XE-FACT-ACCEPTED
   s" a family argument no member holds is storage" T-LABEL
   s" : H ( pslot<[ -- ]> -- ) [: parse-name drop ;] swap SPUT ;" XE-STATED-STORE
   SB$ s" :3:53" XE-FACT-REJECTED
   s" : H ( pslot<[ -- parses ]> -- ) [: parse-name drop ;] swap SPUT ;" XE-STATED-STORE
   SB$ XE-FACT-ACCEPTED ;

\ H, the line h, is a helper whose quotations have no stated type; Z, the line z, hands it some.
: XE-HELPER ( str str -- ) {: h:str z:str :}
   SB-RESET  s" TYPED-VARIABLE FL bool  TYPED-VARIABLE K0 [ -- ]  TYPED-VARIABLE KP [ -- parses ]" XE-LINE
   s" STRUCTURE pb<a> FIELD x ^a ;STRUCTURE  TYPED-VARIABLE PKP pb<[ -- parses ]>" XE-LINE
   s" : PICK ( a a -- a ) drop ;  : DROP2 ( a a -- ) 2drop ;  : MKS ( ^a -- pb<a> ) PB:MAKE ;" XE-LINE
   s" : ASS ( pb<a> -- pb<a> ) ;  : ASG ( [ -- a ] -- [ -- a ] ) ;  : ASC ( [ a -- ] -- [ a -- ] ) ;" XE-LINE
   h XE-LINE  z XE-LINE ;
: XE-HELPER-REJECTED ( str str -- ) XE-HELPER  SB$ s" E-MISMATCH" XE-FACT-REJECTED ;
: XE-HELPER-LOADS ( str str -- ) XE-HELPER  SB$ XE-FACT-ACCEPTED ;

\ A helper whose quotations' type a later word gives answers as if it had been known from
\ the start: each value keeps its own facts, whichever use comes first.
: XE-LATE-TYPES ( -- )
   s" : Z ( -- ) [: ;] [: parse-name drop ;] H ;" {: z:str :}
   s" a branch's value keeps the facts of an input another use gives its type" T-LABEL
   s" : H {: b c :} b c FL @ if drop else nip then {: r :} c KP ! r K0 ! ;" z XE-HELPER-REJECTED
   s" : H {: b c :} b c FL @ if drop else nip then {: r :} r K0 ! c KP ! ;" z XE-HELPER-REJECTED
   s" a generic word's result keeps them too" T-LABEL
   s" : H {: b c :} b c DROP2 b c PICK {: r :} c KP ! r K0 ! ;" z XE-HELPER-REJECTED
   s" : H {: b c :} b c DROP2 b c PICK {: r :} r K0 ! c KP ! ;" z XE-HELPER-REJECTED
   s" a generic word's result leaves the inputs it met as they were" T-LABEL
   s" : H over PICK swap K0 ! ;" s" : Z ( -- ) [: ;] KP @ H drop ;" XE-HELPER-LOADS
   s" a record of a pointer keeps the facts its pointee's type states" T-LABEL
   s" : H ASS {: b :} b PKP ! ;" s" : Z ( -- ) K0 MKS H ;" XE-HELPER-REJECTED
   s" : H ASS {: b :} b PKP ! ;" s" : Z ( -- ) KP MKS H ;" XE-HELPER-LOADS
   s" two quotations that meet keep the facts of what each returns" T-LABEL
   s" : Z ( -- ) [: [: parse-name drop ;] ;] [: [: ;] ;] H ;" {: zg:str :}
   s" : H ASG swap ASG swap {: b c :} c b DROP2 c execute K0 ! ;" zg XE-HELPER-LOADS
   s" : H ASG swap ASG swap {: b c :} c execute K0 ! c b DROP2 ;" zg XE-HELPER-LOADS
   s" : H ASG swap ASG swap {: b c :} b c PICK execute K0 ! ;" zg XE-HELPER-REJECTED
   s" a generic word over two opaque records of a parsing quotation loads" T-LABEL
   SB-RESET  s" package OP" XE-LINE  s" STRUCTURE eat<a> OPAQUE FIELD f [ a -- ] ;STRUCTURE" XE-LINE
   s" : PICK ( a a -- a ) drop ;" XE-LINE
   s" : Z ( eat<[ -- parses ]> eat<[ -- parses ]> -- ) PICK drop ;" XE-LINE  s" ;package" XE-LINE
   SB$ XE-FACT-ACCEPTED ;

\ Each run hands its quotation what the quotation's own type states, whatever an
\ earlier run was handed.
: XE-RUN-AGAIN ( -- )
   s" a record's quotation run twice on a parsing input its type states loads" T-LABEL
   SB-RESET  s" STRUCTURE qbox<a> FIELD v a ;STRUCTURE" XE-LINE
   s" : H ( [ -- parses ] qbox<[ [ -- parses ] -- ]> -- ) 2dup QBOX:UNMAKE execute QBOX:UNMAKE execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a quotation a generic word returns, run twice on a parsing input its type states, loads" T-LABEL
   SB-RESET  s" : ID ( a -- a ) ;" XE-LINE
   s" : H ( [ -- parses ] [ [ -- parses ] -- ] -- ) 2dup ID execute ID execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" an input run through a generic word's result charges the caller with what it hands" T-LABEL
   SB-RESET  s" defer D0 ( -- )  defer RW ( -- renders )  : ID ( a -- a ) ;" XE-LINE
   s" : CB ( [ -- renders ] -- ) ID execute ;  : U ( -- ) [: ;] CB ;  : SET ( -- ) ['] U is D0 ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" : V ( -- ) [: RW ;] CB ;  : PUT ( -- ) ['] V is D0 ;" XE-LINE
   SB$ s" :3:46" XE-FACT-REJECTED
   s" a record's quotation run after another on an input only the first's type states is rejected" T-LABEL
   SB-RESET  s" STRUCTURE qbox<a> FIELD v a ;STRUCTURE" XE-LINE
   s" : H ( [ -- parses ] qbox<[ [ -- parses ] -- ]> qbox<[ [ -- ] -- ]> -- ) {: p a b :} p a QBOX:UNMAKE execute p b QBOX:UNMAKE execute ;" XE-LINE
   SB$ s" :2:125" XE-FACT-REJECTED
   s" an opaque record's quotation run on a parsing input its argument does not state is rejected" T-LABEL
   SB-RESET  s" package OP" XE-LINE
   s" STRUCTURE eat<a> OPAQUE FIELD f [ a -- ] ;STRUCTURE  TYPED-VARIABLE KE eat<[ -- ]>" XE-LINE
   s" : H ( -- ) KE @ EAT-UNMAKE [: parse-name drop ;] swap execute ;" XE-LINE
   s" ;package" XE-LINE
   SB$ s" :3:55" XE-FACT-REJECTED ;

\ H, the line h, is given quotations; W, the line w, calls or keeps it.
: XE-RECORD ( str str -- ) {: h:str w:str :}
   SB-RESET  s" TYPED-VARIABLE K0 [ -- ]  TYPED-VARIABLE KP [ -- parses ]  TYPED-VARIABLE KC [ [ -- [ -- parses ] ] -- ]" XE-LINE
   s" : GET ( [ -- a ] -- a ) execute ;  : RUNQ ( [ -- ] -- ) execute ;  : MAPA ( a [ a -- a ] -- a ) execute ;" XE-LINE
   s" STRUCTURE qbox<a> FIELD v a ;STRUCTURE  TYPED-VARIABLE KB qbox<[ -- parses ]>" XE-LINE  h XE-LINE  w XE-LINE ;

\ A word's record says what the word runs: what its input returns as well as its input.
: XE-RECORD-RUNS ( -- )
   s" : Z ( -- ) [: [: parse-name drop ;] ;] H ;  : W ( -- ) ['] Z K0 ! ;" {: w:str :}
   s" a word that runs what its input returns charges its caller" T-LABEL
   s" : H GET RUNQ ;" w XE-RECORD  SB$ s" :5:65" XE-FACT-REJECTED
   s" a word whose literal runs what an input returns charges its caller" T-LABEL
   s" : H {: g :} [: g GET RUNQ ;] execute ;" w XE-RECORD  SB$ s" :5:65" XE-FACT-REJECTED
   s" a word that keeps what its input returns in a type that states it loads" T-LABEL
   s" : H GET KP ! ;" w XE-RECORD  SB$ XE-FACT-ACCEPTED
   s" a tick of a word that runs what its input returns does what that does" T-LABEL
   s" : H GET RUNQ ;" s" : W ( -- ) ['] H KC ! ;" XE-RECORD  SB$ s" :5:21" XE-FACT-REJECTED
   s" a literal a word returns does what the literal's input returns" T-LABEL
   s" : H [: GET RUNQ ;] ;" s" : W ( -- ) H KC ! ;" XE-RECORD  SB$ s" :5:17" XE-FACT-REJECTED
   s" a word that leaves a stored record twice loads" T-LABEL
   s" : H KB @ dup ;" s" : W ( -- ) H 2drop ;" XE-RECORD  SB$ XE-FACT-ACCEPTED
   s" a quotation returned for another takes no fact its maker's input states" T-LABEL
   s" : W ( -- ) [: ;] [: KP ! [: ;] ;] MAPA K0 ! ;" s" " XE-RECORD  SB$ XE-FACT-ACCEPTED
   s" a quotation a callable value may return keeps its facts" T-LABEL
   s" : W ( -- ) [: parse-name drop ;] [: ;] MAPA K0 ! ;" s" " XE-RECORD  SB$ s" :4:48" XE-FACT-REJECTED
   s" what a word ticked at the prompt runs is judged at a later step" T-LABEL
   s" : H GET RUNQ ;" s" ' H KC !" XE-RECORD  SB$ s" :5:8" XE-FACT-REJECTED
   s" : H [: ;] swap MAPA ;  : A [: drop [: parse-name drop ;] ;] ;" {: h:str :}
   s" a quotation made at the prompt keeps its facts through later steps" T-LABEL
   h s" A ' H execute K0 !" XE-RECORD  SB$ s" :5:18" XE-FACT-REJECTED
   s" a quotation made at the prompt is kept in a type that states its facts" T-LABEL
   h s" A ' H execute KP !" XE-RECORD  SB$ XE-FACT-ACCEPTED
   s" a box of a copied value is moved beside the copy in either argument order" T-LABEL
   s" : T ( a n -- ) 2drop ;  : H dup QBOX:MAKE swap T ;" s" : U ( n a -- ) 2drop ;  : W dup QBOX:MAKE U ;" XE-RECORD
   SB$ XE-FACT-ACCEPTED ;

\ The line w stores a parsing word through a member that pre, a quotation type and post declare:
\ rejected at place at for `[ -- ]`, accepted for `[ -- parses ]`.
: XE-MEMBER-STORE ( str str str str -- ) {: pre:str post:str w:str at:str :}
   SB-RESET  s" : PN ( -- ) parse-name drop ;  STRUCTURE rf<a> FIELD p ^a ;STRUCTURE" XE-LINE
   pre SB-APPEND  s" [ -- ]" SB-APPEND  post XE-LINE  w XE-LINE  SB$ at XE-FACT-REJECTED
   SB-RESET  s" : PN ( -- ) parse-name drop ;  STRUCTURE rf<a> FIELD p ^a ;STRUCTURE" XE-LINE
   pre SB-APPEND  s" [ -- parses ]" SB-APPEND  post XE-LINE  w XE-LINE  SB$ XE-FACT-ACCEPTED ;

: XE-MEMBER-STORES ( -- )
   s" a field keeps only the facts its type states" T-LABEL
   s" STRUCTURE ops DERIVE addr FIELD run " s"  ;STRUCTURE"
      s" : W ( ^ops -- ) ['] PN swap OPS:RUN ! ;" s" :3:37" XE-MEMBER-STORE
   s" a field of a pointer keeps only the facts its type states" T-LABEL
   s" STRUCTURE ops FIELD run ^" s"  ;STRUCTURE"
      s" : W ( ops -- ) OPS:UNMAKE ['] PN swap ! ;" s" :3:39" XE-MEMBER-STORE
   s" a variant's pointer keeps only the facts its type states" T-LABEL
   s" SUMTYPE sp VARIANT ref ^" s"  ;VARIANT VARIANT none ;VARIANT ;SUMTYPE"
      s" : W ( sp -- ) match sp ref of ['] PN swap ! endof none of endof ;match ;" s" :3:43" XE-MEMBER-STORE
   s" a record in a field keeps only the facts its argument states" T-LABEL
   s" STRUCTURE ops DERIVE addr FIELD run rf<" s" > ;STRUCTURE"
      s" : W ( ^ops -- ) ['] PN swap OPS:RUN @ RF:UNMAKE ! ;" s" :3:49" XE-MEMBER-STORE ;

\ R, the line r, takes a count and two quotations; Z hands it a parsing one, which
\ the line moves through RECURSE to the input KV keeps.
: XE-REC-KV ( str -- ) {: r:str :}
   SB-RESET  s" TYPED-VARIABLE KV [ -- ]" XE-LINE  r XE-LINE
   s" : Z ( -- ) 1 [: parse-name drop ;] [: ;] R ;" XE-LINE ;

\ D, the line d, hands itself a parsing literal through `recurse` and keeps its input
\ in KP; K keeps W, which runs D, in KZ.
: XE-REC-SELF ( str -- ) {: d:str :}
   SB-RESET  s" TYPED-VARIABLE KP [ -- parses ]  TYPED-VARIABLE KZ [ -- ]" XE-LINE  d XE-LINE
   s" : W ( -- ) [: ;] 1 D ;  : K ( -- ) ['] W KZ ! ;" XE-LINE ;

\ P, the line p, hands itself a parsing literal through `recurse` and in its other arm
\ runs and keeps a literal that runs its input, in X0 of type cell.
: XE-REC-RUNKEEP ( str str -- ) {: cell:str p:str :}
   SB-RESET  s" TYPED-VARIABLE X0 " SB-APPEND  cell XE-LINE  p XE-LINE ;

\ D, the line d, takes two boxes, qbox or the enum qopt, and a count; W, the line w, hands it
\ a parsing quotation's box, which D moves through RECURSE to the box KV keeps.
: XE-REC-BOX ( str str -- ) {: d:str w:str :}
   SB-RESET  s" TYPED-VARIABLE KV [ -- ]  STRUCTURE qbox<a> FIELD v a ;STRUCTURE" XE-LINE
   s" ENUM qopt<a> VARIANT has FIELD v a ;VARIANT VARIANT gone ;VARIANT ;ENUM" XE-LINE
   d XE-LINE  w XE-LINE ;

\ D, the line d, hands itself a parsing literal's box and runs what its own box holds; K
\ keeps W, which runs D, in KZ.
: XE-REC-BOX-RUN ( str -- ) {: d:str :}
   SB-RESET  s" TYPED-VARIABLE KZ [ -- ]  STRUCTURE qbox<a> FIELD v a ;STRUCTURE" XE-LINE  d XE-LINE
   s" : W ( -- ) [: ;] QBOX:MAKE 1 D ;  : K ( -- ) ['] W KZ ! ;" XE-LINE ;

\ D, the line d, keeps its input and runs it nowhere; K keeps W, which hands D a parsing
\ literal, in KZ.
: XE-REC-KEEP ( str -- ) {: d:str :}
   SB-RESET  s" TYPED-VARIABLE KP [ -- parses ]  TYPED-VARIABLE KZ [ -- ]" XE-LINE  d XE-LINE
   s" : W ( -- ) 1 [: parse-name drop ;] D ;  : K ( -- ) ['] W KZ ! ;" XE-LINE ;

\ D, the line d, runs what its box holds; W hands it q, boxed by the line box, and K keeps
\ W in KZ.
: XE-BOX-RUN ( str str str -- ) {: d:str q:str box:str :}
   SB-RESET  s" TYPED-VARIABLE KZ [ -- ]  STRUCTURE qbox<a> FIELD v a ;STRUCTURE" XE-LINE
   s" ENUM qopt<a> VARIANT has FIELD v a ;VARIANT VARIANT gone ;VARIANT ;ENUM" XE-LINE
   d XE-LINE  s" : W ( -- ) " SB-APPEND  q SB-APPEND  box XE-LINE
   s" : K ( -- ) ['] W KZ ! ;" XE-LINE ;

\ W parses only where the quotation it boxes does.
: XE-BOX-PAID ( str str -- ) {: d:str box:str :}
   d s" [: ;]" box XE-BOX-RUN  SB$ XE-FACT-ACCEPTED
   d s" [: parse-name drop ;]" box XE-BOX-RUN  SB$ s" :5:21" XE-FACT-REJECTED ;

\ The stated facts of a quotation inside an input are its callers' to pay.
: XE-BOX-INPUTS ( -- )
   s" : D ( qbox<[ -- parses ]> -- ) QBOX:UNMAKE execute ;" {: d:str :}
   s" a run of a record input's quotation is its caller's to pay" T-LABEL
   d s"  QBOX:MAKE D ;" XE-BOX-PAID
   s" a run of an enum input's quotation is its caller's to pay" T-LABEL
   s" : D ( qopt<[ -- parses ]> -- ) MATCH qopt has OF execute ENDOF gone OF ENDOF ;MATCH ;"
      s"  construct qopt has D ;" XE-BOX-PAID
   s" a run of a record input handed on is its first caller's to pay" T-LABEL
   s" : R ( qbox<[ -- parses ]> -- ) QBOX:UNMAKE execute ;  : S ( qbox<[ -- parses ]> -- ) R ;  : D ( qbox<[ -- parses ]> -- ) S ;"
      s"  QBOX:MAKE D ;" XE-BOX-PAID
   s" a run of a record input behind RECURSE is its caller's to pay" T-LABEL
   s" : D ( qbox<[ -- parses ]> n -- ) {: p a :} a 0 > IF p a 1- RECURSE ELSE p QBOX:UNMAKE execute THEN ;"
      s"  QBOX:MAKE 1 D ;" XE-BOX-PAID
   s" a run of an enum input behind RECURSE is its caller's to pay" T-LABEL
   s" : D ( qopt<[ -- parses ]> n -- ) {: p a :} a 0 > IF p a 1- RECURSE ELSE p MATCH qopt has OF execute ENDOF gone OF ENDOF ;MATCH THEN ;"
      s"  construct qopt has 1 D ;" XE-BOX-PAID
   s" a run of a record input handed on behind RECURSE is its caller's to pay" T-LABEL
   s" : R ( qbox<[ -- parses ]> -- ) QBOX:UNMAKE execute ;  : D ( qbox<[ -- parses ]> n -- ) {: p a :} a 0 > IF p a 1- RECURSE ELSE p R THEN ;"
      s"  QBOX:MAKE 1 D ;" XE-BOX-PAID
   s" a parsing quotation's box that may be an empty one's is paid for" T-LABEL
   d s"  QBOX:MAKE depth 1 > IF drop [: ;] QBOX:MAKE THEN D ;" XE-BOX-PAID
   s" a word that runs its own literal beside its box parses only where the literal does" T-LABEL
   s" : D ( qbox<[ -- parses ]> n -- ) 0= IF drop [: ;] QBOX:MAKE THEN QBOX:UNMAKE execute ;"
      s"  QBOX:MAKE 1 D ;" XE-BOX-PAID
   s" : D ( qbox<[ -- parses ]> n -- ) 0= IF drop [: parse-name drop ;] QBOX:MAKE THEN QBOX:UNMAKE execute ;"
      s" [: ;]" s"  QBOX:MAKE 1 D ;" XE-BOX-RUN
   SB$ s" :5:21" XE-FACT-REJECTED
   s" a word that keeps what its input's quotation field returns is judged where it keeps it" T-LABEL
   SB-RESET  s" TYPED-VARIABLE KZ [ -- ]  STRUCTURE gen<a> FIELD g [ -- a ] ;STRUCTURE" XE-LINE
   s" : D ( gen<[ -- parses ]> -- ) GEN:UNMAKE execute KZ ! ;" XE-LINE
   SB$ s" :2:53" XE-FACT-REJECTED ;

\ A quotation inside a RECURSE's input is judged as one that is the input.
: XE-RECURSE-BOXES ( -- )
   s" : W ( -- ) [: parse-name drop ;] QBOX:MAKE [: ;] QBOX:MAKE 1 D ;" {: w:str :}
   s" a parsing quotation in a record moved through RECURSE to a kept input is rejected" T-LABEL
   s" : D ( qbox<[ -- ]> qbox<[ -- ]> n -- ) {: p q a :} a 0= IF q QBOX:UNMAKE KV ! ELSE p p 0 RECURSE THEN ;" w XE-REC-BOX
   SB$ s" :4:62" XE-FACT-REJECTED
   s" a parsing quotation in a record moved through RECURSE to an input kept later is rejected" T-LABEL
   s" : D ( qbox<[ -- ]> qbox<[ -- ]> n -- ) {: p q a :} a 0= 0= IF p p 0 RECURSE ELSE q QBOX:UNMAKE KV ! THEN ;" w XE-REC-BOX
   SB$ s" :4:62" XE-FACT-REJECTED
   s" a parsing quotation in an enum moved through RECURSE to a kept input is rejected" T-LABEL
   s" : D ( qopt<[ -- ]> qopt<[ -- ]> n -- ) {: p q a :} a 0= IF q MATCH qopt has OF KV ! ENDOF gone OF ENDOF ;MATCH ELSE p p 0 RECURSE THEN ;"
   s" : W ( -- ) [: parse-name drop ;] construct qopt has [: ;] construct qopt has 1 D ;" XE-REC-BOX
   SB$ s" :4:80" XE-FACT-REJECTED
   s" a word that hands itself a parsing literal in a record and runs it parses" T-LABEL
   s" : D ( qbox<[ -- ]> n -- ) 0= IF QBOX:UNMAKE execute ELSE drop [: parse-name drop ;] QBOX:MAKE 0 RECURSE THEN ;"
      XE-REC-BOX-RUN
   SB$ s" :3:55" XE-FACT-REJECTED
   s" a word that hands itself a parsing literal in a record first and runs it parses" T-LABEL
   s" : D ( qbox<[ -- ]> n -- ) 0= 0= IF drop [: parse-name drop ;] QBOX:MAKE 0 RECURSE ELSE QBOX:UNMAKE execute THEN ;"
      XE-REC-BOX-RUN
   SB$ s" :3:55" XE-FACT-REJECTED ;

\ A RECURSE runs its input only where the body does.
: XE-RECURSE-KEEPS ( -- )
   s" a word that keeps its input, then hands it to RECURSE, does not run it" T-LABEL
   s" : D ( n [ -- parses ] -- ) {: a p :} p KP ! a 0 > IF a 1- p RECURSE THEN ;" XE-REC-KEEP
   SB$ XE-FACT-ACCEPTED
   s" a word that hands its input to RECURSE, then keeps it, does not run it" T-LABEL
   s" : D ( n [ -- parses ] -- ) {: a p :} a 0 > IF a 1- p RECURSE THEN p KP ! ;" XE-REC-KEEP
   SB$ XE-FACT-ACCEPTED
   s" a word that keeps its input or hands itself a parsing literal does not parse" T-LABEL
   s" : D ( [ -- parses ] n -- ) 0= IF KP ! ELSE drop [: parse-name drop ;] 0 recurse THEN ;" XE-REC-SELF
   SB$ XE-FACT-ACCEPTED
   s" a word that hands itself a parsing literal or keeps its input does not parse" T-LABEL
   s" : D ( [ -- parses ] n -- ) 0= 0= IF drop [: parse-name drop ;] 0 recurse ELSE KP ! THEN ;" XE-REC-SELF
   SB$ XE-FACT-ACCEPTED
   s" a word whose kept literal recurses to keep a parsing literal does not parse" T-LABEL
   s" : D ( [ -- parses ] n -- ) 0= IF KP ! ELSE drop [: [: parse-name drop ;] 0 recurse ;] KZ ! THEN ;" XE-REC-SELF
   SB$ XE-FACT-ACCEPTED ;

\ H, the line h, recurses; Z, the line z, may hand it a quotation that reads Z's local.
: XE-REC-LOCAL ( str str -- ) {: h:str z:str :}
   SB-RESET  s" TYPED-VARIABLE KZ [ -- ]" XE-LINE  h XE-LINE  z XE-LINE ;

\ What a RECURSE is handed says nothing of what the body keeps; what the body keeps
\ holds for each hand, whichever comes first.
: XE-RECURSE-BLOCKS ( -- )
   s" a word that runs its input or hands itself a kept parsing quotation parses" T-LABEL
   s" : D ( [ -- ] n -- ) 0= IF execute ELSE drop KP @ 0 recurse THEN ;" XE-REC-SELF
   SB$ s" :3:45" XE-FACT-REJECTED
   s" a word that hands itself a kept parsing quotation or runs its input parses" T-LABEL
   s" : D ( [ -- ] n -- ) 0= 0= IF drop KP @ 0 recurse ELSE execute THEN ;" XE-REC-SELF
   SB$ s" :3:45" XE-FACT-REJECTED
   s" a word that keeps its input rejects a kept parsing quotation it hands itself" T-LABEL
   s" : D ( [ -- ] n -- ) 0= IF KZ ! ELSE drop KP @ 0 recurse THEN ;" XE-REC-SELF
   SB$ s" :2:49" XE-FACT-REJECTED
   s" a word that keeps its input later rejects a kept parsing quotation it hands itself" T-LABEL
   s" : D ( [ -- ] n -- ) 0= 0= IF drop KP @ 0 recurse ELSE KZ ! THEN ;" XE-REC-SELF
   SB$ s" :2:42" XE-FACT-REJECTED
   s" an input kept, then handed to one the body runs, leaves that one run" T-LABEL
   s" : H ( [ -- ] [ -- ] n -- ) {: p q a :} a 0= IF q execute ELSE a 1 = IF p KZ ! [: ;] p 0 recurse ELSE p [: parse-name drop ;] 0 recurse THEN THEN ;"
   s" " XE-REC-LOCAL
   SB$ XE-FACT-ACCEPTED
   s" an input handed to one the body runs, then kept, leaves that one run" T-LABEL
   s" : H ( [ -- ] [ -- ] n -- ) {: p q a :} a 0= IF q execute ELSE a 1 = IF [: ;] p 0 recurse p KZ ! ELSE p [: parse-name drop ;] 0 recurse THEN THEN ;"
   s" " XE-REC-LOCAL
   SB$ XE-FACT-ACCEPTED
   s" : Z ( n -- ) {: v :} [: v drop ;] [: ;] [: ;] 2 H ;" {: z:str :}
   s" a quotation two RECURSEs move to a kept input reads no local" T-LABEL
   s" : H ( [ -- ] [ -- ] [ -- ] n -- ) {: p q r a :} a 0= IF r KZ ! ELSE [: ;] p q a 1- recurse THEN ;" z XE-REC-LOCAL
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" a quotation two RECURSEs move to an input kept later reads no local" T-LABEL
   s" : H ( [ -- ] [ -- ] [ -- ] n -- ) {: p q r a :} a 0= 0= IF [: ;] p q a 1- recurse ELSE r KZ ! THEN ;" z XE-REC-LOCAL
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" a quotation a RECURSE moves to a returned input reads no local its result outlives" T-LABEL
   s" : H ( [ -- ] [ -- ] n -- [ -- ] ) {: p q a :} a 0= 0= IF p p 0 recurse KZ ! THEN q ;"
   s" : Z ( n -- ) {: v :} [: v drop ;] [: ;] 1 H drop ;" XE-REC-LOCAL
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" a quotation a back edge brings to a RECURSE whose input is kept later reads no local" T-LABEL
   s" : H ( [ -- ] n -- ) {: p a :} a 0= 0= IF [: ;] begin dup 0 recurse drop [: a drop ;] a 1 = until drop ELSE p KZ ! THEN ;"
   s" " XE-REC-LOCAL
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" a quotation a back edge brings to a RECURSE that runs it may read a local" T-LABEL
   s" : H ( [ -- ] n -- ) {: p a :} a 0= IF p execute ELSE [: ;] begin dup 0 recurse drop [: a drop ;] a 1 = until drop THEN ;"
   s" " XE-REC-LOCAL
   SB$ XE-FACT-ACCEPTED ;

\ W hands itself a literal at a forall input in its recursive arm, body.
: XE-REC-FORALL ( str -- ) {: body:str :}
   SB-RESET  s" require src/lib/c2-memory.f" XE-LINE
   s" : HOLDQ ( read-view<p,l,u8> [ read-view<p,l,u8> -- read-view<p,l,u8> ] -- read-view<p,l,u8> [ read-view<p,l,u8> -- read-view<p,l,u8> ] ) ;" XE-LINE
   s" : W ( read-view<p,l,u8> forall<q,[ read-view<p,q,u8> -- read-view<p,q,u8> ]> n -- read-view<p,l,u8> [ read-view<p,l,u8> -- read-view<p,l,u8> ] )" XE-LINE
   s"    {: x:n :} x 0 > IF drop " SB-APPEND  body SB-APPEND  s"  ELSE HOLDQ THEN ;" XE-LINE ;

\ A literal at a RECURSE's forall input is judged as the same call to the finished word is.
: XE-RECURSE-FORALL ( -- )
   s" a RECURSE whose forall input reads a local and whose output is run loads" T-LABEL
   s" [: x drop ;] 0 RECURSE execute [: ;]" XE-REC-FORALL  SB$ XE-FACT-ACCEPTED
   s" a RECURSE output that outlives the quotation its forall input is written in is rejected" T-LABEL
   s" [: [: x . cr ;] 0 RECURSE ;] execute execute [: ;]" XE-REC-FORALL
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" a RECURSE output a loop holds past the block of the local its forall input reads is rejected" T-LABEL
   s" [: ;] swap 3 0 DO i {: y:n :} [: y . cr ;] 0 RECURSE i 0= IF rot drop swap ELSE drop THEN LOOP swap execute [: ;]"
   XE-REC-FORALL  SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" a RECURSE output returned with a forall input that reads a local is rejected" T-LABEL
   s" [: x drop ;] 0 RECURSE" XE-REC-FORALL  SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED ;

\ D's recursive arm, arm, starts with a literal that parses by the RECURSE in it; at places
\ the rejection in line 4.
: XE-REC-PLACE ( str str -- ) {: arm:str at:str :}
   SB-RESET  s" TYPED-VARIABLE KZ [ -- ]  TYPED-VARIABLE KP [ -- parses ]  TYPED-VARIABLE FL bool" XE-LINE
   s" : PN ( -- ) parse-name drop ;" XE-LINE
   s" : IDV ( a -- a ) ;  : KEEPQ ( [ -- ] -- ) KZ ! ;" XE-LINE
   s" : D ( [ -- ] n -- ) 0= IF execute ELSE drop " SB-APPEND  arm SB-APPEND  s"  THEN ;" XE-LINE
   SB$ at XE-FACT-REJECTED ;

\ The rejection names the word that keeps the quotation, whatever else takes it.
: XE-RECURSE-PLACES ( -- )
   s" a quotation that parses by a later RECURSE is rejected where it is kept" T-LABEL
   s" [: [: PN ;] 0 recurse ;] dup KZ ! execute" s" :4:77" XE-REC-PLACE
   s" [: [: PN ;] 0 recurse ;] dup KEEPQ KP !" s" :4:74" XE-REC-PLACE
   s" [: [: PN ;] 0 recurse ;] dup KZ ! IDV drop" s" :4:77" XE-REC-PLACE
   s" [: [: PN ;] 0 recurse ;] IDV KZ !" s" :4:77" XE-REC-PLACE
   s" FL @ IF [: [: PN ;] 0 recurse ;] ELSE [: ;] THEN dup KZ ! KP !" s" :4:101" XE-REC-PLACE ;

\ What a RECURSE in a literal turns out to run is charged to whatever ran the literal.
: XE-RECURSE-LITERALS ( -- )
   s" a word that runs a literal that recurses on a parsing quotation parses" T-LABEL
   s" : D ( [ -- ] n -- ) 0= IF execute ELSE drop [: [: parse-name drop ;] 0 recurse ;] execute THEN ;" XE-REC-SELF
   SB$ s" :3:45" XE-FACT-REJECTED
   s" a word that catches a literal that recurses on a parsing quotation parses" T-LABEL
   s" : D ( [ -- ] n -- ) 0= 0= IF drop [: [: parse-name drop ;] 0 recurse ;] catch drop ELSE execute THEN ;" XE-REC-SELF
   SB$ s" :3:45" XE-FACT-REJECTED
   s" a kept literal that runs one that recurses on a parsing quotation is rejected" T-LABEL
   s" : D ( [ -- ] n -- ) 0= IF execute ELSE drop [: [: [: parse-name drop ;] 0 recurse ;] execute ;] KZ ! THEN ;" XE-REC-SELF
   SB$ s" :2:100" XE-FACT-REJECTED
   s" a word that runs a literal that recurses on a parsing quotation in a record parses" T-LABEL
   s" : D ( qbox<[ -- ]> n -- ) 0= IF QBOX:UNMAKE execute ELSE drop [: [: parse-name drop ;] QBOX:MAKE 0 recurse ;] execute THEN ;"
      XE-REC-BOX-RUN
   SB$ s" :3:55" XE-FACT-REJECTED ;

\ A RECURSE instance is a call of the finished word: what it is handed is judged by
\ what the whole body does with the input, whichever arm comes first.
: XE-RECURSE-HANDS ( -- )
   s" a parsing quotation moved through RECURSE to a kept input is rejected" T-LABEL
   s" : R ( n [ -- ] [ -- ] -- ) {: a p q :} a 0 > if a 1- [: ;] p RECURSE else q KV ! then ;" XE-REC-KV
   SB$ s" :3:42" XE-FACT-REJECTED
   s" a parsing quotation moved through RECURSE to an input kept first is rejected" T-LABEL
   s" : R ( n [ -- ] [ -- ] -- ) {: a p q :} a 0 > 0= if q KV ! else a 1- [: ;] p RECURSE then ;" XE-REC-KV
   SB$ s" :3:42" XE-FACT-REJECTED
   s" a word that hands itself a parsing literal through `recurse` and runs it parses" T-LABEL
   s" : D ( [ -- parses ] n -- ) 0= IF dup KP ! execute ELSE drop [: parse-name drop ;] 0 recurse THEN ;" XE-REC-SELF
   SB$ s" :3:45" XE-FACT-REJECTED
   s" a word that hands itself a parsing literal through `recurse` first and runs it parses" T-LABEL
   s" : D ( [ -- parses ] n -- ) 0= 0= IF drop [: parse-name drop ;] 0 recurse ELSE dup KP ! execute THEN ;" XE-REC-SELF
   SB$ s" :3:45" XE-FACT-REJECTED
   s" a parsing literal handed through `recurse` to a later run then keep parses only where it runs" T-LABEL
   s" [ [ -- ] -- ]"
   s" : P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 recurse ELSE [: ( [ -- ] -- ) execute ;] dup >r execute r> X0 ! THEN ;"
      XE-REC-RUNKEEP
   SB$ XE-FACT-ACCEPTED
   s" a parsing literal handed through `recurse` to a later keep then run parses only where it runs" T-LABEL
   s" [ [ -- ] -- ]"
   s" : P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 recurse ELSE [: ( [ -- ] -- ) execute ;] dup X0 ! execute THEN ;"
      XE-REC-RUNKEEP
   SB$ XE-FACT-ACCEPTED
   s" a parsing literal handed through `recurse` to a later keep then run of a literal that keeps it is rejected" T-LABEL
   s" [ [ -- ] -- ]  TYPED-VARIABLE K0 [ -- ]"
   s" : P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 recurse ELSE [: ( [ -- ] -- ) K0 ! ;] dup X0 ! execute THEN ;"
      XE-REC-RUNKEEP
   SB$ s" :2:56" XE-FACT-REJECTED
   s" a parsing literal handed through `recurse` to an earlier run then keep parses only where it runs" T-LABEL
   s" [ [ -- ] -- ]"
   s" : P ( [ -- ] n -- ) 0= IF [: ( [ -- ] -- ) execute ;] dup >r execute r> X0 ! ELSE drop [: parse-name drop ;] 0 recurse THEN ;"
      XE-REC-RUNKEEP
   SB$ XE-FACT-ACCEPTED
   s" a parsing literal handed through `recurse` to an earlier run then keep of a literal that keeps it is rejected" T-LABEL
   s" [ [ -- ] -- ]  TYPED-VARIABLE K0 [ -- ]"
   s" : P ( [ -- ] n -- ) 0= IF [: ( [ -- ] -- ) K0 ! ;] dup >r execute r> X0 ! ELSE drop [: parse-name drop ;] 0 recurse THEN ;"
      XE-REC-RUNKEEP
   SB$ s" :2:109" XE-FACT-REJECTED
   s" a parsing literal handed through `recurse` to an earlier keep then run parses only where it runs" T-LABEL
   s" [ [ -- ] -- ]"
   s" : P ( [ -- ] n -- ) 0= IF [: ( [ -- ] -- ) execute ;] dup X0 ! execute ELSE drop [: parse-name drop ;] 0 recurse THEN ;"
      XE-REC-RUNKEEP
   SB$ XE-FACT-ACCEPTED
   s" a parsing literal handed through `recurse` to an earlier keep then run of a literal that keeps it is rejected" T-LABEL
   s" [ [ -- ] -- ]  TYPED-VARIABLE K0 [ -- ]"
   s" : P ( [ -- ] n -- ) 0= IF [: ( [ -- ] -- ) K0 ! ;] dup X0 ! execute ELSE drop [: parse-name drop ;] 0 recurse THEN ;"
      XE-REC-RUNKEEP
   SB$ s" :2:103" XE-FACT-REJECTED
   s" a parsing literal handed through `recurse` to a literal that keeps it is rejected" T-LABEL
   s" [ [ -- ] -- ]  TYPED-VARIABLE K0 [ -- ]"
   s" : P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 recurse ELSE [: ( [ -- ] -- ) K0 ! ;] dup >r execute r> X0 ! THEN ;"
      XE-REC-RUNKEEP
   SB$ s" :2:56" XE-FACT-REJECTED ;

false [if] \ off until dot habu-judge-an-own-241d2213, then called by XE-MAIN
\ A hand to an input the body keeps later is judged by that keeper, whichever comes first.
: XE-LATER-KEEPERS ( -- )
   s" a word whose literal runs its input before a keeper that allows it is kept loads" T-LABEL
   SB-RESET
   s" TYPED-VARIABLE X0 [ [ -- parses ] -- parses ]" XE-LINE
   s" : H7 ( [ -- ] -- ) [: ( [ -- ] -- ) execute ;] dup >r execute r> X0 ! ;" XE-LINE
   s" : Z ( -- ) [: parse-name drop ;] H7 ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" `recurse` hands its input a literal that a later arm's keeper allows" T-LABEL
   SB-RESET  s" defer RW ( -- renders )  TYPED-VARIABLE KR [ -- renders ]" XE-LINE
   s" : D ( [ -- ] n -- ) 0= IF drop [: RW ;] 1 recurse ELSE KR ! THEN ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" `recurse` hands its input a literal that an earlier arm's keeper allows" T-LABEL
   SB-RESET  s" defer RW ( -- renders )  TYPED-VARIABLE KR [ -- renders ]" XE-LINE
   s" : D ( [ -- ] n -- ) 0= IF KR ! ELSE drop [: RW ;] 0 recurse THEN ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a parsing literal handed through `recurse` to a later run then keep that allows it loads" T-LABEL
   s" [ [ -- parses ] -- parses ]"
   s" : P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 recurse ELSE [: ( [ -- ] -- ) execute ;] dup >r execute r> X0 ! THEN ;"
      XE-REC-RUNKEEP
   SB$ XE-FACT-ACCEPTED
   s" a parsing literal handed through `recurse` to a later keep then run that allows it loads" T-LABEL
   s" [ [ -- parses ] -- parses ]"
   s" : P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 recurse ELSE [: ( [ -- ] -- ) execute ;] dup X0 ! execute THEN ;"
      XE-REC-RUNKEEP
   SB$ XE-FACT-ACCEPTED
   s" a parsing literal handed through `recurse` to an earlier run then keep that allows it loads" T-LABEL
   s" [ [ -- parses ] -- parses ]"
   s" : P ( [ -- ] n -- ) 0= IF [: ( [ -- ] -- ) execute ;] dup >r execute r> X0 ! ELSE drop [: parse-name drop ;] 0 recurse THEN ;"
      XE-REC-RUNKEEP
   SB$ XE-FACT-ACCEPTED
   s" a parsing literal handed through `recurse` to an earlier keep then run that allows it loads" T-LABEL
   s" [ [ -- parses ] -- parses ]"
   s" : P ( [ -- ] n -- ) 0= IF [: ( [ -- ] -- ) execute ;] dup X0 ! execute ELSE drop [: parse-name drop ;] 0 recurse THEN ;"
      XE-REC-RUNKEEP
   SB$ XE-FACT-ACCEPTED ;
[then]

\ A word with no body keeps only the block of a quotation handed as a plain variable: runs
\ around the hand-off may read locals, and a view of a scoped region passes.
: XE-HELD-RUNS ( -- )
   s" a quotation handed to a defer's plain input then runs on one that reads a local" T-LABEL
   SB-RESET  s" defer SINK ( a -- )" XE-LINE
   s" : T ( n -- ) {: v :} [: v drop ;]  [: dup drop ;] dup SINK execute  execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a quotation run on one that reads a local then handed to a defer's plain input" T-LABEL
   SB-RESET  s" defer SINK ( a -- )" XE-LINE
   s" : T ( n -- ) {: v :} [: v drop ;]  [: dup drop ;] swap over execute swap SINK  execute ;" XE-LINE
   SB$ XE-FACT-ACCEPTED
   s" a literal's body that hands its input to a defer's plain input keeps that input's block" T-LABEL
   SB-RESET  s" defer SINK ( a -- )" XE-LINE
   s" : T ( n -- ) {: v :} [: v drop ;]  [: dup SINK ;] execute  execute ;" XE-LINE
   SB$ s" E-LOCAL-ESCAPE" XE-FACT-REJECTED
   s" a view of a scoped region handed to a bodyless word" T-LABEL
   SB-RESET  s" require src/lib/c2-memory.f" XE-LINE
   s" TRUSTED: TK ( mut-view<p,l,a,u8> -- mut-view<p,l,a,u8> ) ;" XE-LINE
   s" : T ( mut-view<p,p,a,u8> -- mut-view<p,p,a,u8> ) TK ;" XE-LINE
   SB$ XE-FACT-ACCEPTED ;

\ Line runs under the cell line; the rejection names the `!` that keeps the
\ quotation and the facts the cell's type lacks.
: XE-RECURSE-KEPT ( str str str -- ) {: cell:str line:str at:str :}
   SB-RESET  cell XE-LINE  line XE-LINE
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   REJECTION:BUFFER$ at STR:CONTAINS? TTRUE
   REJECTION:BUFFER$ s" state `parses creates` in the type that keeps it" STR:CONTAINS? TTRUE ;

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
   REJECTION:BUFFER$ s" :3:44" STR:CONTAINS? TTRUE
   s" : WP ( ^[ n -- parses creates ] -- ) drop ;"
   s" : GT: ( n -- ) create 0 , [: recurse ;] NP WP drop ;" XE-RECURSE-PTR
   SB$ XE-FACT-ACCEPTED
   s" a pointer that shares its type with one to a quotation that recurses fits by the same facts" T-LABEL
   s" : SAME ( ^a ^a -- ) 2drop ;  TYPED-VARIABLE XV [ n -- ]"
   s" : GT: ( n -- ) create 0 , XV [: recurse ;] NP SAME drop ;" XE-RECURSE-PTR
   SB$ s" state `parses creates` in the type that keeps it" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" :3:47" STR:CONTAINS? TTRUE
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
   REJECTION:BUFFER$ s" :3:44" STR:CONTAINS? TTRUE
   REJECTION:BUFFER$ s" drop `renders` from the type that keeps it, or keep a word that also has `renders`" STR:CONTAINS? TTRUE
   s" a declared output that states a fact the definition lacks is the definition's" T-LABEL
   SB-RESET  s" defer NP ( a -- ^a )" XE-LINE
   s" : GT: ( n -- ^[ n -- renders ] ) create , [: recurse drop ;] NP ;" XE-LINE
   SB$ s" GT: declares a type that states `renders`, which this quotation does not have, but not `parses creates`, which it has"
      XE-FACT-REJECTED
   REJECTION:BUFFER$ s" state `parses creates` in place of `renders` in the type GT: declares" STR:CONTAINS? TTRUE
   s" a declared output rejected for a fact the definition lacks infers the quotation's own facts" T-LABEL
   SB-RESET  s" defer NP ( a -- ^a )" XE-LINE
   s" : GT: ( n -- ^[ n -- renders parses creates ] ) create , [: recurse drop ;] NP ;" XE-LINE
   SB$ s" = inferred: n -- ^[ A n -- A parses creates ]" XE-FACT-REJECTED
   s" a declared output rejected for facts it does not state infers the quotation's own facts" T-LABEL
   SB-RESET  s" defer NP ( a -- ^a )" XE-LINE
   s" : GT: ( n -- ^[ n -- ] ) create , [: recurse drop ;] NP ;" XE-LINE
   SB$ s" = inferred: n -- ^[ A n -- A parses creates ]" XE-FACT-REJECTED
   s" pointers to quotations that meet at a join hold what either does" T-LABEL
   s" TYPED-VARIABLE FL bool"
   s" : GT: ( n -- ) create 0 , drop FL @ if [: create 0 , recurse ;] NP else [: drop ;] NP then drop ;" XE-RECURSE-PTR
   SB$ XE-FACT-ACCEPTED
   s" TYPED-VARIABLE FL bool  TYPED-VARIABLE KN [ n -- ]"
   s" : GT: ( n -- ) create 0 , drop FL @ if [: create 0 , recurse ;] NP else [: drop ;] NP then @ KN ! ;" XE-RECURSE-PTR
   SB$ s" does more than the type that keeps it states" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" :3:97" STR:CONTAINS? TTRUE
   s" pointers to quotations that meet at a back edge name no type that keeps them" T-LABEL
   s" TYPED-VARIABLE FL bool"
   s" : GT: ( n -- ) create 0 , drop [: drop ;] NP begin drop [: create 0 , recurse ;] NP FL @ until drop ;" XE-RECURSE-PTR
   SB$ s" `until` takes [ n -- ]; the stack holds [ n -- parses creates ]" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" :3:90" STR:CONTAINS? TTRUE
   s" where an `exit` meets the end, each is judged against the declared type" T-LABEL
   s" TYPED-VARIABLE FL bool  defer R0 ( -- renders )"
   s" : GT: ( n -- ^[ n -- parses creates ] ) create 0 , drop FL @ if [: recurse drop ;] NP exit then [: R0 create 0 , create 0 , drop ;] NP ;"
      XE-RECURSE-PTR
   SB$ s" = found: ^[ n -- renders parses creates ]" XE-FACT-REJECTED
   REJECTION:BUFFER$ s" :3:133" STR:CONTAINS? TTRUE ;

\ The program states MAIN as the entry, as an app build does, and clears it at its
\ end; a rejected program stops first, so each case clears it after.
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
   REJECTION:BUFFER$ s" help: keep only quotations that do not run `MAIN` here, or call `MAIN` outside them"
      STR:CONTAINS? TTRUE
   s" " CHECK:ENTRY!
   s" pointers to quotations that one call's type makes the same agree on running the entry" T-LABEL
   s" : SAMEP ( ^a ^a -- ) 2drop ;  : W ( -- ) [: ;] NP [: MAIN ;] NP SAMEP ;" XE-ENTRY-PROG
   SB$ s" the quotation this one must match may run the entry `MAIN`, which this one does not"
      XE-FACT-REJECTED
   s" " CHECK:ENTRY! ;

: XE-PREPARE ( -- )
   FS:CLEANUP-RESET
   s" habu-xe" FS:MKTEMP-DIR XE-ROOT-BUF XE-ROOT-U XE-COPY!

   XE-ROOT FS:CLEANUP-TREE+
   XE-ROOT s" cand.f" XE-CHILD-BUF FS:JOIN-PATH XE-CHILD-U ! ;

: XE-CLEANUP ( -- )
   FS:CLEANUP-RUN
   XE-ROOT FS:EXISTS? TFALSE ;

public
\ Called after ;package, as XE-LOAD needs.
: XE-MAIN ( -- )
   T-RESET
   XE-PREPARE
   XE-VALUES
   XE-USING
   XE-USING-REJECTED
   XE-FACT-WORDS
   XE-DEFER-FACTS
   XE-KEPT-FACTS
   XE-JOIN-APART
   XE-LOOP-FACTS
   XE-JOIN-FACTS
   XE-CLASS-FACTS
   XE-RUN-FACTS
   XE-OWN-REPLACED
   XE-STATED-STORAGE
   XE-LATE-TYPES
   XE-RUN-AGAIN
   XE-RECORD-RUNS
   XE-MEMBER-STORES
   XE-RECURSE-HANDS
   XE-RECURSE-BOXES
   XE-BOX-INPUTS
   XE-RECURSE-KEEPS
   XE-RECURSE-BLOCKS
   XE-RECURSE-FORALL
   XE-RECURSE-PLACES
   XE-RECURSE-LITERALS
   XE-HELD-RUNS
   XE-RECURSE-FACTS
   XE-ENTRY-FACTS
   XE-CLEANUP
   T-REPORT
   s" xt-effect: ok" type cr ;

;package

XT-EFFECT-TEST:XE-MAIN
