\ load-reject-diag-test.f - a rejecting `bin/hb --load` must identify itself: a
\ checked load rejection exits 70 with a named diagnostic on stderr; an
\ unmodeled immediate in a TRUSTED: body is rejected by the checker's preflight
\ as it is read, before any compiler sees it. Covers the direct --load,
\ require-chain and checked-body legs on generated fixtures; the child engine is
\ HABU_UNDER_TEST when set, else the running engine. A file `?TARGET` stops is
\ rejected in REJECTION's form: prose, or one JSON line in JSON mode.
\ A rejected definition prints its one diagnostic and nothing else.
\ A bare word a global and a used package both define is rejected in that form.
\ A SOURCE-ROOT word's uncaught throw on a path prints the record it carries.
require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require tools/gate-json-assert-core.f
require src/lib/argv.f
require src/lib/test/ending.f
require src/lib/engine-candidate.f
require src/compiler/target/model.f
require src/lib/time.f

package LOAD-REJECT-TEST

3 constant TEST-OUT-U
5 constant TEST-ERR-U

DYNAMIC-BUFFER OUT-BYTES u8
DYNAMIC-BUFFER ERR-BYTES u8
create EMPTY 1 allot
create BASE PATH-CAP allot
create UNDEF-P PATH-CAP allot
create BODY-P PATH-CAP allot
create OUTER-P PATH-CAP allot
create FRAG-P PATH-CAP allot
create SIDE-P PATH-CAP allot
create INC-P PATH-CAP allot
create REQ-P PATH-CAP allot
create CALLER-P PATH-CAP allot
create MISS-P PATH-CAP allot
create REBOUND-P PATH-CAP allot
create TOP-INC-P PATH-CAP allot
create TOP-REQ-P PATH-CAP allot
create RUNTIME-P PATH-CAP allot
create MODELED-P PATH-CAP allot
create TRUSTED-P PATH-CAP allot
create BPS-P PATH-CAP allot
create BPF-P PATH-CAP allot
create RES-P PATH-CAP allot
create RTYPE-P PATH-CAP allot
create RNEST-P PATH-CAP allot
create RCATCH-P PATH-CAP allot
create CF-P PATH-CAP allot
create TARGET-P PATH-CAP allot
create TARGET-JSON-P PATH-CAP allot
create TARGET-DEF-P PATH-CAP allot
create ONCE-P PATH-CAP allot
create ONCE-UNDEF-P PATH-CAP allot
create CAPTURE-P PATH-CAP allot
create ONCE-JSON-P PATH-CAP allot
create SHADOW-P PATH-CAP allot
create MARK-P PATH-CAP allot

variable BASE-U
variable UNDEF-U
variable BODY-U
variable OUTER-U
variable FRAG-U
variable SIDE-U
variable INC-U
variable REQ-U
variable CALLER-U
variable MISS-U
variable REBOUND-U
variable TOP-INC-U
variable TOP-REQ-U
variable RUNTIME-U
variable MODELED-U
variable TRUSTED-U
variable BPS-U
variable BPF-U
variable RES-U
variable RTYPE-U
variable RNEST-U
variable RCATCH-U
variable CF-U
variable TARGET-U
variable TARGET-JSON-U
variable TARGET-DEF-U
variable ONCE-U
variable ONCE-UNDEF-U
variable CAPTURE-U
variable ONCE-JSON-U
variable SHADOW-U
variable MARK-U
variable OUT-U
variable ERR-U
variable EXITED
variable RC

: BASE$ ( -- str )
   BASE BASE-U @ >str ;

: UNDEF$ ( -- str )
   UNDEF-P UNDEF-U @ >str ;

: BODY$ ( -- str )
   BODY-P BODY-U @ >str ;

: OUTER$ ( -- str )
   OUTER-P OUTER-U @ >str ;

: FRAG$ ( -- str )
   FRAG-P FRAG-U @ >str ;

: SIDE$ ( -- str )
   SIDE-P SIDE-U @ >str ;

: INC$ ( -- str )
   INC-P INC-U @ >str ;

: REQ$ ( -- str )
   REQ-P REQ-U @ >str ;

: CALLER$ ( -- str )
   CALLER-P CALLER-U @ >str ;

: MISS$ ( -- str )
   MISS-P MISS-U @ >str ;

: REBOUND$ ( -- str )
   REBOUND-P REBOUND-U @ >str ;

: TOP-INC$ ( -- str )
   TOP-INC-P TOP-INC-U @ >str ;

: TOP-REQ$ ( -- str )
   TOP-REQ-P TOP-REQ-U @ >str ;

: RUNTIME$ ( -- str )
   RUNTIME-P RUNTIME-U @ >str ;

: MODELED$ ( -- str )
   MODELED-P MODELED-U @ >str ;

: TRUSTED$ ( -- str )
   TRUSTED-P TRUSTED-U @ >str ;

: BPS$ ( -- str )
   BPS-P BPS-U @ >str ;

: BPF$ ( -- str )
   BPF-P BPF-U @ >str ;

: RES$ ( -- str )
   RES-P RES-U @ >str ;

: RTYPE$ ( -- str )
   RTYPE-P RTYPE-U @ >str ;

: RNEST$ ( -- str )
   RNEST-P RNEST-U @ >str ;

: RCATCH$ ( -- str )
   RCATCH-P RCATCH-U @ >str ;

: CF$ ( -- str )
   CF-P CF-U @ >str ;

: TARGET$ ( -- str )
   TARGET-P TARGET-U @ >str ;

: TARGET-JSON$ ( -- str )
   TARGET-JSON-P TARGET-JSON-U @ >str ;

: TARGET-DEF$ ( -- str )
   TARGET-DEF-P TARGET-DEF-U @ >str ;

: ONCE$ ( -- str )
   ONCE-P ONCE-U @ >str ;

: ONCE-UNDEF$ ( -- str )
   ONCE-UNDEF-P ONCE-UNDEF-U @ >str ;

: CAPTURE$ ( -- str )
   CAPTURE-P CAPTURE-U @ >str ;

: ONCE-JSON$ ( -- str )
   ONCE-JSON-P ONCE-JSON-U @ >str ;

: SHADOW$ ( -- str )
   SHADOW-P SHADOW-U @ >str ;

: MARK$ ( -- str )
   MARK-P MARK-U @ >str ;

: FRAG-FIXTURE! ( str str str str -- )
   {: pre:str frag:str post:str path:str :}
   SB-RESET
   pre SB-APPEND
   frag SB-APPEND
   post SB-APPEND
   path SB$ FS:WRITE-ALL ;

: PATH! ( str ^u8 ^n -- )
   {: name:str dst:^ lenp:^ :}
   BASE$ name dst FS:JOIN-PATH lenp ! ;

: ROOT! ( -- )
   FS:CLEANUP-RESET
   s" habu-load-reject-diag" FS:MKTEMP-DIR {: s:str :}
   s STR:DATA BASE s STR:LEN BYTE-COPY
   s STR:LEN BASE-U !
   BASE$ FS:CLEANUP-TREE+ ;

: PATHS! ( -- )
   s" undef.f" UNDEF-P UNDEF-U PATH!
   s" body.f" BODY-P BODY-U PATH!
   s" outer.f" OUTER-P OUTER-U PATH!
   s" frag.f" FRAG-P FRAG-U PATH!
   s" side.f" SIDE-P SIDE-U PATH!
   s" imm-include.f" INC-P INC-U PATH!
   s" imm-require.f" REQ-P REQ-U PATH!
   s" imm-caller.f" CALLER-P CALLER-U PATH!
   s" imm-missing.f" MISS-P MISS-U PATH!
   s" imm-rebound.f" REBOUND-P REBOUND-U PATH!
   s" top-include.f" TOP-INC-P TOP-INC-U PATH!
   s" top-require.f" TOP-REQ-P TOP-REQ-U PATH!
   s" runtime.f" RUNTIME-P RUNTIME-U PATH!
   s" modeled.f" MODELED-P MODELED-U PATH!
   s" trusted.f" TRUSTED-P TRUSTED-U PATH!
   s" byte-ptr-store.f" BPS-P BPS-U PATH!
   s" byte-ptr-fetch.f" BPF-P BPF-U PATH!
   s" control-flow.f" CF-P CF-U PATH!
   s" residue.f" RES-P RES-U PATH!
   s" residue-type.f" RTYPE-P RTYPE-U PATH!
   s" residue-nest.f" RNEST-P RNEST-U PATH!
   s" residue-caught.f" RCATCH-P RCATCH-U PATH!
   s" target.f" TARGET-P TARGET-U PATH!
   s" target-json.f" TARGET-JSON-P TARGET-JSON-U PATH!
   s" target-def.f" TARGET-DEF-P TARGET-DEF-U PATH!
   s" once.f" ONCE-P ONCE-U PATH!
   s" once-undef.f" ONCE-UNDEF-P ONCE-UNDEF-U PATH!
   s" capture.f" CAPTURE-P CAPTURE-U PATH!
   s" once-json.f" ONCE-JSON-P ONCE-JSON-U PATH!
   s" shadow.f" SHADOW-P SHADOW-U PATH!
   s" mark.f" MARK-P MARK-U PATH! ;

: REJECT-FIXTURES! ( -- )
   UNDEF$ s" : LRD-X ( -- ) LRD-NO-SUCH-WORD-XYZ ;" FS:WRITE-ALL
   BODY$ s" : LRD-Y ( n -- n ) drop ;" FS:WRITE-ALL
   \ The byte pointer comes from a declared cell: a raw `variable` hands out no
   \ address (E-RAW-CELL-PTR), which would reject the fixture one definition
   \ before the token these cases pin.
   BPS$ s" TYPED-VARIABLE LRD-P ^u8 : LRD-BASE ( -- ^u8 ) LRD-P @ ; : LRD-BPS ( -- ) 0 LRD-BASE ! ;" FS:WRITE-ALL
   BPF$ s" TYPED-VARIABLE LRD-Q ^u8 : LRD-QBASE ( -- ^u8 ) LRD-Q @ ; : LRD-BPF ( -- n ) LRD-QBASE @ ;" FS:WRITE-ALL
   TARGET$ s" false ?TARGET" FS:WRITE-ALL
   TARGET-JSON$ S\" true REJECTION:JSON!\nfalse ?TARGET" FS:WRITE-ALL
   TARGET-DEF$ S\" : LRD-T ( -- ) false ?TARGET ;\nLRD-T" FS:WRITE-ALL
   ONCE$ s" : F ( n -- n ) drop ;" FS:WRITE-ALL
   ONCE-UNDEF$ s" : H ( -- ) FOO ;" FS:WRITE-ALL
   CAPTURE$ S\" REJECTION:CAPTURE\nCP-NOPE" FS:WRITE-ALL
   ONCE-JSON$ S\" true REJECTION:JSON!\n: F ( n -- n ) drop ;" FS:WRITE-ALL
   SHADOW$ S\" : LRD-SHADOW ( -- ) ;\npackage LRD-SH\npublic\n: LRD-SHADOW ( -- ) ;\n;package\nusing LRD-SH\nLRD-SHADOW\n"
   FS:WRITE-ALL
   \ A loaded file is a closed program, so the fragment shows it ran by
   \ printing: it can take no cell from its loader and leave none.
   FRAG$ s" 74 ." FS:WRITE-ALL
   SIDE$ S\" [ s\" LRD-FRAGMENT-EXECUTED\" type ]" FS:WRITE-ALL
   SB-RESET
   s" include " SB-APPEND
   UNDEF$ SB-APPEND
   OUTER$ SB$ FS:WRITE-ALL ;

: IMM-FIXTURES! ( -- )
   s" true REJECTION:JSON! : LRD-IMM-I ( -- ) 73 include "
   SIDE$ s"  . ;" INC$ FRAG-FIXTURE!
   s" true REJECTION:JSON! : LRD-IMM-R ( -- ) 73 require "
   SIDE$ s"  . ;" REQ$ FRAG-FIXTURE!
   CALLER$ S" : RAW-IMM ( -- ) parse-name drop ; immediate
true REJECTION:JSON!
: LRD-IMM-S ( mystery:foo -- n ) RAW-IMM 73 ;
" FS:WRITE-ALL
   MISS$ s" : LRD-IMM-M ( -- ) include lrd-missing.f ;" FS:WRITE-ALL
   REBOUND$ S" true REJECTION:JSON!
undefine include
: include ( -- ) parse-name drop ; immediate
: LRD-IMM-X ( -- ) include ;
" FS:WRITE-ALL ;

: RUNTIME-DEF+ ( str str -- ) {: pre:str post:str :}
   pre SB-APPEND FRAG$ SB-APPEND post SB-APPEND ;

: RUNTIME-FIXTURE! ( -- )
   SB-RESET
   S\" : RUN-I ( -- ) s\" " S\" \" included ; " RUNTIME-DEF+
   S\" : RUN-R ( -- ) s\" " S\" \" required ; " RUNTIME-DEF+
   S\" : RUN-P ( -- ) s\" " S\" \" provided ; RUN-I RUN-R RUN-P" RUNTIME-DEF+
   RUNTIME$ SB$ FS:WRITE-ALL ;

: RESIDUE-FIXTURES! ( -- )
   RES$ s" 1 2" FS:WRITE-ALL
   RTYPE$ s\" NEWTYPE lrd-length\n0" FS:WRITE-ALL
   s" require " RES$ s" " RNEST$ FRAG-FIXTURE!
   S\" : LRD-T ( -- ) [: s\" " RES$ S\" \" required ;] catch . ; LRD-T"
      RCATCH$ FRAG-FIXTURE! ;

: POSITIVE-FIXTURES! ( -- )
   s" include " FRAG$ s" " TOP-INC$ FRAG-FIXTURE!
   s" require " FRAG$ s" " TOP-REQ$ FRAG-FIXTURE!
   RUNTIME-FIXTURE!
   MODELED$ S\" : PI ( -- ) ; immediate : PIM ( -- n ) PI 73 ; PIM ." FS:WRITE-ALL
   TRUSTED$ S\" true REJECTION:JSON! : LRD-TRUST-IMM ( -- ) parse-name drop ; immediate TRUSTED: LRD-TRUST-BODY ( -- n ) LRD-TRUST-IMM 73 ;" FS:WRITE-ALL ;

: FIXTURES! ( -- )
   REJECT-FIXTURES!
   IMM-FIXTURES!
   RESIDUE-FIXTURES!
   POSITIVE-FIXTURES! ;

: SETUP ( -- )
   ROOT!
   PATHS!
   FIXTURES! ;

: ERR$ ( -- str )
   0 ERR-BYTES ERR-U @ >str ;

: OUT$ ( -- str )
   0 OUT-BYTES OUT-U @ >str ;

\ The capture's sinks: room for n bytes of stdout or stderr, the bytes captured
\ so far kept.
: OUT-ROOM ( n -- ^u8 ) OUT-BYTES-RESERVE 0 OUT-BYTES ;
: ERR-ROOM ( n -- ^u8 ) ERR-BYTES-RESERVE 0 ERR-BYTES ;

: STORE! ( len len PROCESS:ending str -- )
   {: outu:len erru:len oc src:str :}
   outu LEN>N OUT-U !  erru LEN>N ERR-U !
   oc MATCH PROCESS:ending
     exited OF RC ! 0 0= EXITED ! ENDOF
     signaled OF RC ! 0 0= 0= EXITED ! ENDOF
     timeout OF src OUT$ ERR$ T-TIMED-OUT ENDOF
   ;MATCH ;

\ Runs the engine under test on the arguments built for PATH, with no
\ environment variables, its whole stdout and stderr captured.
: LAUNCH ( str -- ) {: path:str :}
   ENGINE-CANDIDATE:PATH$  EMPTY 0 >str  [: OUT-ROOM ;] [: ERR-ROOM ;]
   TIME:FOREVER  RUN-ARGV-ENV-STDIN-GROWING-BOTH-CAPTURE-OUTCOME
   path STORE! ;

: RUN ( str -- ) {: path:str :}
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+
   path PROC-ARGV+
   path LAUNCH ;

: CHECK-RUN ( str -- ) {: path:str :}
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+  s" tools/check.f" PROC-ARGV+
   s" --" PROC-ARGV+  path PROC-ARGV+
   path LAUNCH ;

: CHECK-ALL-RUN ( str -- ) {: path:str :}
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+  s" tools/check.f" PROC-ARGV+
   s" --" PROC-ARGV+  s" --all-errors" PROC-ARGV+
   path PROC-ARGV+
   path LAUNCH ;

: CHECK-ALL-VERIFY-RUN ( str -- ) {: path:str :}
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+  s" tools/check.f" PROC-ARGV+
   s" --" PROC-ARGV+  s" --all-errors" PROC-ARGV+
   s" --verify-only" PROC-ARGV+  path PROC-ARGV+
   path LAUNCH ;

\ Every rejecting load: NON-EMPTY stderr that names the failing token, EMPTY
\ stdout, exit-kind EXIT, rc 70 — the silent-exit-70 red/green discriminator.
: ASSERT-NAMED ( str -- ) {: name:str :}
   ERR-U @ 0 > TTRUE
   ERR$ name STR:CONTAINS? TTRUE
   OUT-U @ 0 T=
   EXITED @ TTRUE
   RC @ 70 T= ;

: ASSERT-OK ( -- )
   EXITED @ TTRUE
   RC @ 0 T=
   ERR-U @ 0 T= ;

: ASSERT-OK-OUT ( str -- )
   {: s:str :}
   ASSERT-OK
   OUT$ s STR:CONTAINS? TTRUE ;

\ stderr places the record at PATH's PLACE, `:line:column`.
: ASSERT-AT ( str str -- ) {: path:str place:str :}
   SB-RESET  s"  --> " SB-APPEND  path SB-APPEND  place SB-APPEND
   10 SB-APPEND-C
   ERR$ SB$ STR:CONTAINS? TTRUE ;

\ body.f is rejected with the record HEAD at PLACE.
: BODY-REJECT-AT ( str str -- ) {: head:str place:str :}
   head ASSERT-NAMED
   BODY$ place ASSERT-AT ;

: ASSERT-IMM-DIAG ( n n str str -- )
   {: line:n col:n token:str help:str :}
   ERR$ GJA-PARSE dup GJA-OBJ {: root:SPAN:span<u8> :}
   root s" code" GJA-REQ s" E-UNMODELED-IMMEDIATE" GJA-ASSERT-STR
   root s" line" line GJA-ASSERT-INT-FIELD
   root s" column" col GJA-ASSERT-INT-FIELD
   root s" token" GJA-REQ token GJA-ASSERT-STR
   root s" help" GJA-REQ help GJA-ASSERT-STR
   root GJA-RECORD-FORM ;

: TEST-STORE-SIGNALED ( -- )
   s" signaled outcome remains distinguishable from exit" T-LABEL
   TEST-OUT-U >LEN TEST-ERR-U >LEN PROCESS:SIGKILL PROCESS-ENDING:SIGNALED s" " STORE!
   EXITED @ TFALSE
   RC @ PROCESS:SIGKILL T=
   OUT-U @ TEST-OUT-U T=
   ERR-U @ TEST-ERR-U T= ;

\ The record names the undefined word and places it in undef.f, where it is
\ written.
: ASSERT-UNDEF ( -- )
   s" error[E-UNDEFINED]: cannot find word `LRD-NO-SUCH-WORD-XYZ`" ASSERT-NAMED
   UNDEF$ s" :1:16" ASSERT-AT ;

: TEST-UNDEF ( -- )
   s" direct --load reject names the undefined word and its line" T-LABEL
   UNDEF$ RUN
   ASSERT-UNDEF ;

: TEST-BODY ( -- )
   s" checked-body reject names word and token" T-LABEL
   BODY$ RUN
   s" error[E-MISMATCH]" s" :1:20" BODY-REJECT-AT
   ERR$ s" the stack is empty after this" STR:CONTAINS? TTRUE ;

\ Store/fetch target mismatch: `!`/`@` need
\ a cell-width `^a`; a `^u8` must name the pair, not just the token.
: TEST-BYTE-PTR-STORE ( -- )
   s" cell store into a byte pointer names expected/actual" T-LABEL
   BPS$ RUN
   s" error[E-MISMATCH]: `!` takes ^a" ASSERT-NAMED
   BPS$ s" :1:86" ASSERT-AT
   ERR$ S\" = expected: ^a\n" STR:CONTAINS? TTRUE
   ERR$ S\" = found: ^u8\n" STR:CONTAINS? TTRUE ;

\ Each control-flow case is a load of its own: a load stops at its first rejection.
\ Its record HEAD names the reason, placed at the token at PLACE.
: CF-RUN ( str str str -- )
   {: src:str head:str place:str :}
   CF$ src FS:WRITE-ALL
   CF$ RUN
   head ASSERT-NAMED
   CF$ place ASSERT-AT ;

\ A depth change names the start row, or the else arm's, as expected and the
\ changed row as found.
: CF-ROWS? ( -- )
   ERR$ S\" = expected: n\n  = found: n n\n" STR:CONTAINS? TTRUE ;

: TEST-CONTROL-FLOW ( -- )
   s" a loop body that changes depth names both rows" T-LABEL
   s" : LRD-LD ( n -- n ) 3 0 do dup loop ;"
      s" error[E-MISMATCH]: the loop body changes the stack's depth" s" :1:32" CF-RUN
   CF-ROWS?
   s" an i outside every loop says no loop is open" T-LABEL
   s" : LRD-IO ( -- ) i drop ;"
      s" error[E-NO-LOOP]: no loop is open here" s" :1:17" CF-RUN
   s" a j in a single loop says no outer loop is open" T-LABEL
   s" : LRD-JO ( -- ) 3 0 do j drop loop ;"
      s" error[E-NO-OUTER-LOOP]: no outer loop is open here" s" :1:24" CF-RUN
   s" a then with no if says it closes nothing" T-LABEL
   s" : LRD-TS ( -- ) then ;"
      s" error[E-CONTROL-ORPHAN]: this word closes nothing open here" s" :1:17" CF-RUN
   s" an if arm that changes depth names both rows" T-LABEL
   s" : LRD-IA ( n bool -- n ) if 1 then ;"
      s" error[E-MISMATCH]: the if arm changes the stack's depth" s" :1:31" CF-RUN
   CF-ROWS?
   s" if and else arms of different depths name both rows" T-LABEL
   s" : LRD-AD ( n bool -- n ) if 1 else then ;"
      s" error[E-MISMATCH]: the if and else arms leave different stack depths" s" :1:36" CF-RUN
   CF-ROWS?
   s" an exit inside a loop says it needs unloop" T-LABEL
   s" : LRD-EL ( -- ) 3 0 do exit loop ;"
      s" error[E-EXIT-IN-LOOP]: exit inside a loop needs unloop first" s" :1:24" CF-RUN
   s" a leave that changes depth names both rows" T-LABEL
   s" : LRD-LV ( n -- n ) 3 0 do 1 leave loop ;"
      s" error[E-MISMATCH]: the loop body changes the stack's depth" s" :1:30" CF-RUN
   CF-ROWS?
   s" a loop body that changes the return stack's depth says so" T-LABEL
   s" : LRD-RD ( -- ) 3 0 do 1 >r loop ;"
      s" error[E-LOOP-RETURN-DEPTH]: the loop body changes the return stack's depth" s" :1:29" CF-RUN
   s" a second else says the if already has one" T-LABEL
   s" : LRD-E2 ( bool -- ) if else else then ;"
      s" error[E-ELSE-TWICE]: this if already has an else" s" :1:30" CF-RUN
   s" an if open at ; says a structure is still open" T-LABEL
   s" : LRD-OP ( bool -- ) if ;"
      s" error[E-CONTROL-OPEN]: a control structure is still open at the end of the definition" s" :1:25" CF-RUN
   s" a +loop that meets an if inside its do says it closes nothing" T-LABEL
   s" : LRD-PI ( -- ) 3 0 do 0 0= if 1 +loop then ;"
      s" error[E-CONTROL-ORPHAN]: this word closes nothing open here" s" :1:34" CF-RUN ;

: TEST-BYTE-PTR-FETCH ( -- )
   s" cell fetch from a byte pointer names expected/actual" T-LABEL
   BPF$ RUN
   s" error[E-MISMATCH]: `@` takes ^a" ASSERT-NAMED
   BPF$ s" :1:88" ASSERT-AT
   ERR$ S\" = expected: ^a\n" STR:CONTAINS? TTRUE
   ERR$ S\" = found: ^u8\n" STR:CONTAINS? TTRUE ;

\ `!` through an undeclared cell binds its pointee before its value pair fails,
\ so expected and found name one pointee; the value is a fresh fenced letter.
: TEST-RAW-CELL-BINDS ( -- )
   s" a nominal value stored through an untyped cell shows the bound pointee" T-LABEL
   S\" variable LRD-RV : LRD-RX ( -- ) s\" hi\" LRD-RV ! ;"
      s" error[E-MISMATCH]: raw storage cell" s" :1:47" CF-RUN
   ERR$ S\" = expected: a ^b\n  = found: str ^b\n" STR:CONTAINS? TTRUE ;

\ The failing pair rewrites a slot an earlier pair bound; found shows that slot
\ as it stood when the failing pair began, so the free pointee stays free.
: TEST-FAILING-PAIR-BINDS ( -- )
   s" a failing pair's binds stay out of found" T-LABEL
   s" STRUCTURE pr<a,b> FIELD x a FIELD y b ;STRUCTURE defer LRD-MK ( ^a -- ^pr<^a,n> ^a ) defer LRD-F ( ^pr<^str,a> ^a -- ) : LRD-X ( -- ) NULL-PTR LRD-MK LRD-F ;"
      s" error[E-MISMATCH]: `LRD-F` takes" s" :1:151" CF-RUN
   ERR$ S\" = expected: ^pr<^str,a> ^a\n  = found: ^pr<^a,n> ^a\n" STR:CONTAINS? TTRUE ;

\ body.f holding the one line SRC is rejected with this whole record: MSG, the
\ token at column COL marked by MARK (its carets and label), then TAIL (notes
\ and help).
: PARAMETRIC-REJECT ( str str n str str -- )
   {: src:str msg:str col:n mark:str tail:str :}
   BODY$ src FS:WRITE-ALL
   BODY$ RUN
   s" E-NONPARAMETRIC-EFFECT" ASSERT-NAMED
   SB-RESET  s" error[E-NONPARAMETRIC-EFFECT]: " SB-APPEND  msg SB-APPEND
   S\" \n --> " SB-APPEND  BODY$ SB-APPEND  s" :1:" SB-APPEND  col FMT:SB-INT
   S\" \n  |\n1 | " SB-APPEND  src SB-APPEND  S\" \n  |" SB-APPEND
   col 0 ?do 32 SB-APPEND-C loop
   mark SB-APPEND  S\" \n  " SB-APPEND  tail SB-APPEND  S\" \n\n" SB-APPEND
   ERR$ SB$ STR:= TTRUE ;

: TEST-PARAMETRIC ( -- )
   s" generic output cannot forge a pointer through an integer" T-LABEL
   s" : LRD-MINT ( -- a ) 123 ; : LRD-PTR ( -- ^u8 ) LRD-MINT ;"
   s" declared type variable `a` is specialized to a concrete type; a declared effect must stay parametric over its quantifier"
   21 s" ^^^ makes `a` a concrete type here"
   S\" = declared: -- a\n  = inferred: -- n\n  = help: declare a concrete type in place of `a`, or keep the body generic over `a`"
   PARAMETRIC-REJECT
   s" numeric fetch requires a numeric pointee" T-LABEL
   s" : LRD-FETCH ( ^a -- n ) @ ;"
   s" declared type variable `a` is specialized to a concrete type; a declared effect must stay parametric over its quantifier"
   25 s" ^ makes `a` a concrete type here"
   S\" = declared: ^a -- n\n  = inferred: ^n -- n\n  = help: declare a concrete type in place of `a`, or keep the body generic over `a`"
   PARAMETRIC-REJECT
   s" quotation output cannot specialize a declared variable" T-LABEL
   s" : LRD-QUOT ( [ -- a ] -- n ) execute ;"
   s" declared type variable `a` is specialized to a concrete type; a declared effect must stay parametric over its quantifier"
   30 s" ^^^^^^^ makes `a` a concrete type here"
   S\" = declared: [ -- a ] -- n\n  = inferred: [ -- n ] -- n\n  = help: declare a concrete type in place of `a`, or keep the body generic over `a`"
   PARAMETRIC-REJECT
   s" family argument cannot specialize a declared variable" T-LABEL
   s" NEWTYPE lrd-box<a> CAST: LRD-CONCRETE ( n -- lrd-box<n> ) : LRD-PARAM ( n -- lrd-box<a> ) LRD-CONCRETE ;"
   s" declared type variable `a` is specialized to a concrete type; a declared effect must stay parametric over its quantifier"
   91 s" ^^^^^^^^^^^^ makes `a` a concrete type here"
   S\" = declared: n -- lrd-box<a>\n  = inferred: n -- lrd-box<n>\n  = help: declare a concrete type in place of `a`, or keep the body generic over `a`"
   PARAMETRIC-REJECT
   s" a declared qualified type is spelled as the inferred one" T-LABEL
   s" package LRD-PK public NEWTYPE lrd-cell n CAST: LRD-MK ( n -- lrd-cell ) ;package : LRD-QUAL ( LRD-PK:lrd-cell -- a ) drop 1 LRD-PK:LRD-MK ;"
   s" declared type variable `a` is specialized to family `lrd-pk:lrd-cell`; a declared effect must stay parametric over its quantifier"
   125 s" ^^^^^^^^^^^^^ makes `a` family `lrd-pk:lrd-cell` here"
   S\" = declared: lrd-pk:lrd-cell -- a\n  = inferred: lrd-pk:lrd-cell -- lrd-pk:lrd-cell\n  = help: declare family `lrd-pk:lrd-cell` in place of `a`, or keep the body generic over `a`"
   PARAMETRIC-REJECT
   s" a declared linear name and quotation print as written" T-LABEL
   s" DEFLINEAR LRD-LIN:tok package Lrd public NEWTYPE lrd-q n ;package : LRD-M ( LRD-LIN:tok [ R -- S ] Lrd:lrd-q -- LRD-LIN:tok a ) 2drop 1 ;"
   s" declared type variable `a` is specialized to a concrete type; a declared effect must stay parametric over its quantifier"
   135 s" ^ makes `a` a concrete type here"
   S\" = declared: LRD-LIN:tok [ R -- S ] lrd:lrd-q -- LRD-LIN:tok a\n  = inferred: LRD-LIN:tok [ R -- S ] lrd:lrd-q -- LRD-LIN:tok n\n  = help: declare a concrete type in place of `a`, or keep the body generic over `a`"
   PARAMETRIC-REJECT
   s" raw storage cannot restrict a declared generic input" T-LABEL
   s" create LRD-RAW 1 cells allot : LRD-RAW-PUT ( a -- ) LRD-RAW ! ;"
   s" declared type variable `a` is restricted by raw storage; its declared kind must stay unchanged"
   61 s" ^ restricts `a` here"
   S\" = declared: a --\n  = inferred: a --\n  = help: declare the type the raw storage holds in place of `a`, or keep the body generic over `a`"
   PARAMETRIC-REJECT
   s" raw storage cannot restrict a quotation output variable" T-LABEL
   s" create LRD-RAW 1 cells allot : LRD-RAW-QUOT ( [ -- a ] -- ) execute LRD-RAW ! ;"
   s" declared type variable `a` is restricted by raw storage; its declared kind must stay unchanged"
   77 s" ^ restricts `a` here"
   S\" = declared: [ -- a ] --\n  = inferred: [ -- a ] --\n  = help: declare the type the raw storage holds in place of `a`, or keep the body generic over `a`"
   PARAMETRIC-REJECT
   s" concrete storage and generic transport retain their declared effects" T-LABEL
   BODY$ s" create LRD-RAW 1 cells allot : LRD-RAW-N ( n -- ) LRD-RAW ! ; : LRD-ID ( a -- a ) ; : LRD-ROUNDTRIP ( n -- n ) LRD-ID dup LRD-RAW-N ; 41 LRD-ROUNDTRIP . cr" FS:WRITE-ALL
   BODY$ RUN s" 41" ASSERT-OK-OUT
   s" family arguments keep distinct declared variables" T-LABEL
   s" NEWTYPE lrd-pair<a,b> : LRD-ID ( lrd-pair<a,a> -- lrd-pair<a,a> ) ; : LRD-ALIAS ( lrd-pair<a,b> -- lrd-pair<a,b> ) LRD-ID ;"
   s" declared type variables `b` and `a` are unified; each declared quantifier must stay a distinct variable"
   116 s" ^^^^^^ unifies `b` and `a` here"
   S\" = declared: lrd-pair<a,b> -- lrd-pair<a,b>\n  = inferred: lrd-pair<a,a> -- lrd-pair<a,a>\n  = help: write one type variable for `b` and `a`, or keep the body from making them one type"
   PARAMETRIC-REJECT ;

\ An integer literal too big for a cell is rejected as a literal, named where
\ the body holds it, whichever loop reads the body.
: TEST-BIG-LITERAL ( -- )
   s" an integer literal too big for a cell is rejected as a literal" T-LABEL
   BODY$ s" TRUSTED: LRD-BIG ( -- n ) 99999999999999999999999 ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-LITERAL-RANGE]: the number `99999999999999999999999` is out of range" s" :1:27"
      BODY-REJECT-AT
   ERR$ s" = range: a cell holds `-9223372036854775808` to `9223372036854775807`" STR:CONTAINS? TTRUE ;

\ A float literal that rounds past the largest double is rejected as a literal
\ with a double's range.
: TEST-BIG-FLOAT ( -- )
   s" a float literal past the largest double is rejected as a literal" T-LABEL
   SB-RESET  s" : LRD-HUGE ( -- r ) 1" SB-APPEND
   309 0 ?do [char] 0 SB-APPEND-C loop  s" .0 ;" SB-APPEND
   BODY$ SB$ FS:WRITE-ALL
   BODY$ RUN
   s" error[E-LITERAL-RANGE]: the number `10" s" :1:21" BODY-REJECT-AT
   ERR$ s" 0.0` is out of range" STR:CONTAINS? TTRUE
   ERR$ s" ^ rounds past the largest double" STR:CONTAINS? TTRUE
   ERR$ s" = range: a number with a `.` holds a magnitude up to the largest double, about 1.7976931348623157 * 10^308" STR:CONTAINS? TTRUE ;

\ A `[char]` or `char` operand longer than one byte is rejected at the operand,
\ never read as its first byte.
: TEST-CHAR-OPERAND ( -- )
   s" a [char] operand of more than one byte is rejected" T-LABEL
   BODY$ S\" : LRD-QUOTE ( -- n ) [char] \\\" ;" FS:WRITE-ALL
   BODY$ RUN
   S\" error[E-CHAR-TOO-LONG]: the character `\\\"` is longer than one byte" s" :1:29"
      BODY-REJECT-AT
   ERR$ S\" = help: `char` and `[char]` take one byte: a quote is `char \"` or `[char] \"`, and a backslash `char \\` or `[char] \\`"
      STR:CONTAINS? TTRUE
   s" a TRUSTED: body's [char] operand of more than one byte is rejected" T-LABEL
   BODY$ S\" TRUSTED: LRD-TQ ( -- n ) [char] \\\" ;" FS:WRITE-ALL
   BODY$ RUN
   S\" error[E-CHAR-TOO-LONG]: the character `\\\"` is longer than one byte" s" :1:33"
      BODY-REJECT-AT
   s" a top-level char operand of more than one byte is rejected" T-LABEL
   BODY$ S\" char \\\" . cr" FS:WRITE-ALL
   BODY$ RUN
   S\" error[E-CHAR-TOO-LONG]: the character `\\\"` is longer than one byte" s" :1:6"
      BODY-REJECT-AT
   s" tools/check.f --all-errors keeps a long char operand and goes on" T-LABEL
   BODY$ S\" char \\\" . cr\nzz-lrd-undefined\n" FS:WRITE-ALL
   BODY$ CHECK-ALL-RUN
   S\" error[E-CHAR-TOO-LONG]: the character `\\\"` is longer than one byte" s" :1:6"
      BODY-REJECT-AT
   s" error[E-UNDEFINED]: cannot find word `zz-lrd-undefined`" s" :2:1"
      BODY-REJECT-AT ;

\ A rejected generic word keeps `t` under `^` storing any type, so a caller
\ binding it to a two-cell record is not rejected too. Only
\ `tools/check.f --all-errors` goes on to check the caller.
: TEST-REJECTED-STORED ( -- )
   s" a rejected word's caller binds its stored variable wide" T-LABEL
   BODY$ S\" package LRD-GQ\nSTRUCTURE lrd-tbl<t> OPAQUE DERIVE addr FIELD one n ;STRUCTURE\n: LRD-W ( ^lrd-tbl<t> -- ) 0 ;\nSTRUCTURE lrd-entry DERIVE addr FIELD a n FIELD b n ;STRUCTURE\n: LRD-U ( ^lrd-tbl<lrd-entry> -- ) LRD-W ;\n;package\n" FS:WRITE-ALL
   BODY$ CHECK-ALL-RUN
   s" error[E-MISMATCH]: LRD-W ends with ^lrd-tbl<t> n on the stack" s" :3:28"
      BODY-REJECT-AT
   ERR$ s" is one cell" STR:CONTAINS? TFALSE ;

\ A top-level `target` beside the program's own TARGET could mean either, and is rejected by name.
: TEST-SECTION-CLASH ( -- )
   s" a section word beside a word of its name is rejected" T-LABEL
   BODY$ S\" package LRD-CLASH\n: TARGET ( -- ) ;\ntarget\n;package\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-KEYWORD-WORD]: `target` is the section word, and a word of that name is in scope"
      s" :3:1" BODY-REJECT-AT ;

\ `keep-call` reserves no name: a program's KEEP-CALL is defined, called and
\ ticked, and only the bare keyword beside it is rejected. The keyword marks
\ the definition whose `;` it follows, a does> definer's included, so after a
\ data word, an export, a definer's product, an `undefine` of the definition,
\ or a caught evaluated definition's code, whether the definition is copied or
\ not, it is rejected at its token.
: TEST-KEEP-CALL ( -- )
   s" a word named KEEP-CALL is defined, called and ticked" T-LABEL
   BODY$ S\" : KEEP-CALL ( n -- n ) 1+ ;\n: LRD-KC-USE ( -- n ) 1 KEEP-CALL ;\n: LRD-KC-XT ( -- [ n -- n ] ) ['] KEEP-CALL ;\n' KEEP-CALL drop\n" FS:WRITE-ALL
   BODY$ RUN
   ASSERT-OK
   s" keep-call beside a word of its name is rejected" T-LABEL
   BODY$ S\" package LRD-KC\n: KEEP-CALL ( n -- n ) 1+ ;\n: LRD-K ( n -- n ) 1+ ;\nkeep-call\n;package\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-KEYWORD-WORD]: `keep-call` is the keyword that marks a definition, and a word of that name is in scope"
      s" :4:1" BODY-REJECT-AT
   s" keep-call after a variable is rejected" T-LABEL
   BODY$ S\" variable LRD-V keep-call\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-NO-DEFINITION]: `keep-call` must follow the `;` of the definition it marks"
      s" :1:16" BODY-REJECT-AT
   ERR$ s" no definition just closed" STR:CONTAINS? TTRUE
   s" keep-call after a caught evaluated definition's code is rejected" T-LABEL
   BODY$ S\" : LRD-TRY ( -- n ) [: s\" : LRD-GOODW ( -- n ) 1 2 + ; : LRD-BADW ( -- n ) 1 2 + 3 4 + * LRD-NOSUCHWORD ;\" evaluate-closed ;] catch ;\n: LRD-X ( n -- n ) 1+ ;\nLRD-TRY drop\nkeep-call\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-NO-DEFINITION]: `keep-call` must follow the `;` of the definition it marks"
      s" :4:1" BODY-REJECT-AT
   s" keep-call after code that follows a plain definition is rejected" T-LABEL
   BODY$ S\" : LRD-TRY ( -- n ) [: s\" : LRD-GOODW ( -- n ) 1 2 + ; : LRD-BADW ( -- n ) 1 2 + 3 4 + * LRD-NOSUCHWORD ;\" evaluate-closed ;] catch ;\n: LRD-P ( n -- n ) dup 0 ?do 1+ loop ;\nLRD-TRY drop\nkeep-call\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-NO-DEFINITION]: `keep-call` must follow the `;` of the definition it marks"
      s" :4:1" BODY-REJECT-AT
   s" keep-call after an export of a copied word is rejected" T-LABEL
   BODY$ S\" package LRD-KCE\nprivate\n: LRD-LEAF ( n -- n ) 1+ ;\npublic\nEXPORT LRD-LEAF keep-call\n: LRD-USE ( n -- n ) LRD-LEAF ;\n;package\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-NO-DEFINITION]: `keep-call` must follow the `;` of the definition it marks"
      s" :5:17" BODY-REJECT-AT
   s" keep-call after a does> definer is accepted and its products run" T-LABEL
   BODY$ S\" : LRD-DEF ( n -- ) create , does> ( -- n ) @ ;\nkeep-call\n5 LRD-DEF LRD-FIVE\n: LRD-USE5 ( -- n ) LRD-FIVE 1+ ;\nLRD-FIVE LRD-USE5 * . cr\n" FS:WRITE-ALL
   BODY$ RUN
   s" 30" ASSERT-OK-OUT
   s" keep-call after an undefine of the definition is rejected" T-LABEL
   BODY$ S\" : LRD-LEAF ( n -- n ) 1+ ;\nundefine LRD-LEAF keep-call\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-NO-DEFINITION]: `keep-call` must follow the `;` of the definition it marks"
      s" :2:19" BODY-REJECT-AT
   s" keep-call after a definer's product is rejected" T-LABEL
   BODY$ S\" : LRD-DEF ( n -- ) create , does> ( -- n ) @ ;\n5 LRD-DEF LRD-FIVE keep-call\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-NO-DEFINITION]: `keep-call` must follow the `;` of the definition it marks"
      s" :2:20" BODY-REJECT-AT ;

\ A construction wider than its family's widest variant, once the definition's
\ unify is done, is rejected at its own token, not at the definition's last.
: TEST-CONSTRUCT-WIDE-AT ( -- )
   s" a construction wider than its widest variant is rejected at its token" T-LABEL
   BODY$ S\" require src/lib/adt/result.f ENUM lrd-pair<a> VARIANT two FIELD x n FIELD y n ;VARIANT VARIANT one FIELD v a ;VARIANT ;ENUM : LRD-WIDE ( -- n ) [: s\" ab\" RESULT:OK construct lrd-pair one ;] drop 1 2 + ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-CONSTRUCT-WIDE]: the variant is wider than the declared widest variant"
      s" :1:184" BODY-REJECT-AT ;

\ A dead parsing word reads its text as live code does: a closer in it ends
\ nothing.
: TEST-DEAD-PARSE ( -- )
   s" a dead string holding ;] inside a quotation is rejected at its opener" T-LABEL
   BODY$ S\" : LRD-DEADQS ( -- [ -- n ] ) [: 1 exit s\" a ;] b\" drop ;] ;" FS:WRITE-ALL
   BODY$ RUN
   S\" error[E-DEAD-CODE]: `s\"` never runs" s" :1:40" BODY-REJECT-AT
   s" a dead [char] taking ;] inside a quotation is rejected at its opener" T-LABEL
   BODY$ s" : LRD-DEADQC ( -- [ -- n ] ) [: 1 exit [char] ;] nosuch ;] ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-DEAD-CODE]: `[char]` never runs" s" :1:40" BODY-REJECT-AT
   s" a dead [type] span holding then is rejected at its opener" T-LABEL
   BODY$ s" : LRD-DEADTY ( n -- n ) dup 0= if exit [type] box< then nosuch > then ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-DEAD-CODE]: `[type]` never runs" s" :1:40" BODY-REJECT-AT ;

\ A load drops a declared immediate's operands before the check; a candidate's
\ raw text keeps them, so a dead call skips them as a live one does.
: TEST-DEAD-PARSES ( -- )
   s" a dead parses: call skipping then in a candidate is rejected at the call" T-LABEL
   BODY$ S\" : LRD-PV ( -- ) parse-name drop parse-name drop ; immediate parses: LRD-PV 2\ns\" LRD-DEADPV ( n -- n ) dup 0= if exit LRD-PV then nosuch then\" CHECK-CANDIDATE! .\n" FS:WRITE-ALL
   BODY$ RUN
   ERR$ S\" error[E-DEAD-CODE]: `LRD-PV` never runs" STR:CONTAINS? TTRUE
   ERR$ s" <input>:1:38" STR:CONTAINS? TTRUE
   ERR$ s" E-UNDEFINED" STR:CONTAINS? TFALSE
   OUT$ s" 0" STR:CONTAINS? TTRUE
   s" a live parses: call skipping then in a candidate is accepted" T-LABEL
   BODY$ S\" : LRD-PV ( -- ) parse-name drop parse-name drop ; immediate parses: LRD-PV 2\ns\" LRD-LIVEPV ( n -- n ) dup 0= if LRD-PV then nosuch then\" CHECK-CANDIDATE! .\n" FS:WRITE-ALL
   BODY$ RUN
   s" -1" ASSERT-OK-OUT ;

\ Loads definition DEF where two used packages both publish FOO.
: LRD-AMBIG-RUN ( str -- ) {: def:str :}
   SB-RESET
   S\" package LRD-PA public : FOO ( n -- n ) ; ;package\npackage LRD-PB public : FOO ( n -- n ) ; ;package\nusing LRD-PA using LRD-PB\n" SB-APPEND
   def SB-APPEND  S\" \n;using ;using\n" SB-APPEND
   BODY$ SB$ FS:WRITE-ALL  BODY$ RUN ;

\ A dead form reads its operands as live code does: a closer there ends nothing.
: TEST-DEAD-FORM ( -- )
   s" a dead match reading then as its variant is rejected at its opener" T-LABEL
   BODY$ s" : LRD-DEADM7 ( n -- n ) dup 0= if exit match fam then of endof ;match then ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-DEAD-CODE]: `match` never runs" s" :1:40" BODY-REJECT-AT
   s" a dead construct reading then as its variant is rejected at its opener" T-LABEL
   BODY$ s" : LRD-DEADC7 ( n -- n ) dup 0= if exit construct fam then then ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-DEAD-CODE]: `construct` never runs" s" :1:40" BODY-REJECT-AT
   s" a dead match closed by ;match is rejected at its opener" T-LABEL
   BODY$ s" : LRD-DEADM3 ( n -- n ) exit match fam ;match ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-DEAD-CODE]: `match` never runs" s" :1:30" BODY-REJECT-AT
   s" a dead construct open at ; is rejected as its live twin is" T-LABEL
   BODY$ s" SUMTYPE lrd-rrc VARIANT none ;VARIANT VARIANT some n ;VARIANT ;SUMTYPE : LRD-RRT1 ( -- ) exit construct lrd-rrc ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-CONSTRUCT-UNTERMINATED]: bad construct: missing family or variant token" s" :1:113" BODY-REJECT-AT
   s" a dead match open at ; is rejected as its live twin is" T-LABEL
   BODY$ s" SUMTYPE lrd-rrc VARIANT none ;VARIANT VARIANT some n ;VARIANT ;SUMTYPE : LRD-RRT2 ( n -- ) exit match lrd-rrc some ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-MATCH-UNTERMINATED]: bad match: unterminated match" s" :1:116" BODY-REJECT-AT
   s" a dead locals group is rejected at its opener, not at a name it binds" T-LABEL
   BODY$ S\" package LRD-PA public : FOO ( n -- n ) ; ;package\npackage LRD-PB public : FOO ( n -- n ) ; ;package\nusing LRD-PA using LRD-PB\n: LRD-GO ( n -- n ) exit {: foo:n :} foo ;\n;using ;using\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-DEAD-CODE]: `{:` never runs" s" :4:26" BODY-REJECT-AT
   ERR$ s" E-USING-AMBIGUOUS" STR:CONTAINS? TFALSE
   s" a dead match reads every variant as a name, not a call" T-LABEL
   s" : LRD-GM ( n -- n ) exit match unv bar of 1 endof foo of 2 endof ;match ;" LRD-AMBIG-RUN
   s" error[E-DEAD-CODE]: `match` never runs" s" :4:26" BODY-REJECT-AT
   ERR$ s" E-USING-AMBIGUOUS" STR:CONTAINS? TFALSE
   s" a dead match's arm closes a match it opens before its own endof" T-LABEL
   s" : LRD-GN ( n -- n ) exit match unv bar of match unv bar of 1 endof foo of 2 endof ;match endof foo of 3 endof ;match ;" LRD-AMBIG-RUN
   s" error[E-DEAD-CODE]: `match` never runs" s" :4:26" BODY-REJECT-AT
   ERR$ s" E-USING-AMBIGUOUS" STR:CONTAINS? TFALSE
   s" a case in a dead match's arm owns its endof" T-LABEL
   s" : LRD-GC ( n -- n ) exit match unv bar of 1 case 1 of 2 endof 3 swap endcase endof foo of 4 endof ;match ;" LRD-AMBIG-RUN
   s" error[E-DEAD-CODE]: `match` never runs" s" :4:26" BODY-REJECT-AT
   ERR$ s" E-USING-AMBIGUOUS" STR:CONTAINS? TFALSE
   s" a live match on an unknown family is rejected at the family" T-LABEL
   s" : LRD-GM ( n -- n ) match unv bar of 1 endof foo of 2 endof ;match ;" LRD-AMBIG-RUN
   s" error[E-MATCH-UNKNOWN-FAMILY]: bad match: unknown type family" s" :4:27" BODY-REJECT-AT ;

\ T0, arm64's tier 0, rejects a TRUSTED: body the checker passed at a MATCH whose
\ scrutinee only the stack decides, or at a multi-cell value whose width it loses.
: TEST-T0-UNBOUND ( -- )
   s" T0 rejects a MATCH with no value proved under it" T-LABEL
   BODY$ s" SUMTYPE lrd-choice VARIANT empty ;VARIANT VARIANT scalar n ;VARIANT ;SUMTYPE TRUSTED: LRD-UNDER ( -- n ) MATCH lrd-choice empty OF 0 ENDOF scalar OF ENDOF ;MATCH ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-T0-MATCH]: the compiler has no family facts for `lrd-choice`"
      s" :1:112" BODY-REJECT-AT
   s" the checker refuses an undefined word before T0 meets the width it lost" T-LABEL
   BODY$ s" TRUSTED: LRD-UNDEF ( str -- n ) nosuchword ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-UNDEFINED]: cannot find word `nosuchword`"
      s" :1:33" BODY-REJECT-AT
   s" T0 rejects a width lost at a quotation's ;]" T-LABEL
   BODY$ s" TRUSTED: MKS ( -- str ) 0 0 ; TRUSTED: E1 ( -- [ -- ] ) [: MKS >r ;] ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-NELAB-BUNDLE]: the body of `E1` loses the width of a multi-cell value"
      s" :1:67" BODY-REJECT-AT
   s" T0 rejects a width lost after one lost inside a quotation" T-LABEL
   BODY$ s" SUMTYPE lrd-choice VARIANT empty ;VARIANT VARIANT scalar n ;VARIANT ;SUMTYPE TRUSTED: MKS ( -- str ) 0 0 ; TRUSTED: W6 ( -- n ) [: MKS @ ;] drop construct lrd-choice scalar 3 MATCH lrd-choice empty OF 0 ENDOF scalar OF ENDOF ;MATCH ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-NELAB-BUNDLE]: the body of `W6` loses the width of a multi-cell value"
      s" :1:182" BODY-REJECT-AT ;

\ SRC, a TRUSTED: body whose tokens hold one fault, is refused with HEAD at
\ PLACE, once, by the load and by tools/check.f --all-errors --verify-only.
: TRUSTED-REFUSED ( str str str -- ) {: src:str head:str place:str :}
   BODY$ src FS:WRITE-ALL
   BODY$ RUN
   head place BODY-REJECT-AT
   ERR$ s" error[" STR:COUNT-SUB 1 T=
   BODY$ CHECK-ALL-VERIFY-RUN
   head place BODY-REJECT-AT
   ERR$ s" error[" STR:COUNT-SUB 1 T= ;

\ The checker refuses a TRUSTED: body's tokens as it refuses a `:` body's, in
\ every mode, under its own codes; it judges no stack effect there.
: TEST-TRUSTED-TOKENS ( -- )
   s" a TRUSTED: body's decimal literal out of range is refused" T-LABEL
   s" TRUSTED: LRD-TR ( -- n ) 99999999999999999999999 ;"
   s" error[E-LITERAL-RANGE]: the number `99999999999999999999999` is out of range"
      s" :1:26" TRUSTED-REFUSED
   s" a TRUSTED: body's hex literal out of range is refused" T-LABEL
   s" TRUSTED: LRD-TH ( -- n ) $fffffffffffffffffffffff ;"
   s" error[E-LITERAL-RANGE]: the number `$fffffffffffffffffffffff` is out of range"
      s" :1:26" TRUSTED-REFUSED
   s" a TRUSTED: body's float literal out of range is refused" T-LABEL
   SB-RESET  s" TRUSTED: LRD-TF ( -- ) 1" SB-APPEND
   309 0 ?do [char] 0 SB-APPEND-C loop  s" .0 drop ;" SB-APPEND
   SB$ s" error[E-LITERAL-RANGE]: the number `10" s" :1:24" TRUSTED-REFUSED
   s" a TRUSTED: body's [char] operand of more than one byte is refused" T-LABEL
   S\" TRUSTED: LRD-TC ( -- n ) [char] \\\" ;"
   S\" error[E-CHAR-TOO-LONG]: the character `\\\"` is longer than one byte"
      s" :1:33" TRUSTED-REFUSED
   s" a TRUSTED: body's undefined word is refused" T-LABEL
   s" TRUSTED: LRD-TU ( -- ) lrd-no-such-word ;"
   s" error[E-UNDEFINED]: cannot find word `lrd-no-such-word`" s" :1:24" TRUSTED-REFUSED
   s" a TRUSTED: body's ' is refused" T-LABEL
   s" TRUSTED: LRD-TT ( -- xt ) ' dup ;"
   s" error[E-UNDEFINED]: `'` is a top-level parser, not a word" s" :1:27" TRUSTED-REFUSED
   s" a TRUSTED: body's ['] of an undefined word is refused" T-LABEL
   s" TRUSTED: LRD-TB ( -- xt ) ['] lrd-no-such-word ;"
   s" error[E-UNDEFINED]: cannot find word `lrd-no-such-word`" s" :1:31" TRUSTED-REFUSED
   s" a TRUSTED: body's postpone of an undefined word is refused" T-LABEL
   s" TRUSTED: LRD-TP ( -- ) postpone lrd-no-such-word ;"
   s" error[E-UNDEFINED]: cannot find word `lrd-no-such-word`" s" :1:33" TRUSTED-REFUSED
   s" a TRUSTED: body's IF left open is refused" T-LABEL
   s" TRUSTED: LRD-TI ( n -- ) IF ;"
   s" error[E-CONTROL-OPEN]: a control structure is still open at the end of the definition"
      s" :1:29" TRUSTED-REFUSED
   s" a TRUSTED: body's lone THEN is refused" T-LABEL
   s" TRUSTED: LRD-TN ( -- ) THEN ;"
   s" error[E-CONTROL-ORPHAN]: this word closes nothing open here" s" :1:24" TRUSTED-REFUSED
   s" a TRUSTED: body's open [: is refused" T-LABEL
   s" TRUSTED: LRD-TQ ( -- ) [: 1 ;"
   s" error[E-CONTROL-OPEN]: a control structure is still open at the end of the definition"
      s" :1:29" TRUSTED-REFUSED
   s" a TRUSTED: body's code after exit is refused" T-LABEL
   s" TRUSTED: LRD-TD ( -- n ) 1 exit dup ;"
   s" error[E-DEAD-CODE]: `dup` never runs" s" :1:33" TRUSTED-REFUSED
   s" a TRUSTED: body's dead string literal is refused at its opener" T-LABEL
   S\" TRUSTED: LRD-TS ( -- n ) 1 exit s\" ab\" drop ;"
   S\" error[E-DEAD-CODE]: `s\"` never runs" s" :1:33" TRUSTED-REFUSED
   s" a TRUSTED: body's MATCH variant with no OF is refused" T-LABEL
   s" SUMTYPE lrd-choice VARIANT empty ;VARIANT VARIANT scalar n ;VARIANT ;SUMTYPE TRUSTED: LRD-TO ( n -- n ) construct lrd-choice scalar MATCH lrd-choice scalar 10 + ENDOF ;MATCH ;"
   s" error[E-MATCH-MISSING-OF]: bad match: variant token must be followed by OF"
      s" :1:157" TRUSTED-REFUSED
   s" a TRUSTED: body's MATCH over an unknown family is refused" T-LABEL
   s" TRUSTED: LRD-TMF ( n -- n ) 5 swap MATCH lrd-nofam empty OF 1 ENDOF ;MATCH ;"
   s" error[E-MATCH-UNKNOWN-FAMILY]: bad match: unknown type family" s" :1:42" TRUSTED-REFUSED
   s" a TRUSTED: body's MATCH over an unknown variant is refused" T-LABEL
   s" SUMTYPE lrd-choice VARIANT empty ;VARIANT VARIANT scalar n ;VARIANT ;SUMTYPE TRUSTED: LRD-TMV ( lrd-choice -- n ) MATCH lrd-choice bogus OF 1 ENDOF scalar OF ENDOF ;MATCH ;"
   s" error[E-MATCH-UNKNOWN-VARIANT]: bad match: unknown variant" s" :1:132" TRUSTED-REFUSED
   s" a TRUSTED: body's construct of an unknown family is refused" T-LABEL
   s" TRUSTED: LRD-TCF ( -- n ) construct lrd-nofam scalar 1 ;"
   s" error[E-CONSTRUCT-UNKNOWN-FAMILY]: bad construct: family not declared in the active package"
      s" :1:37" TRUSTED-REFUSED
   s" a TRUSTED: body's construct of an unknown variant is refused" T-LABEL
   s" SUMTYPE lrd-choice VARIANT empty ;VARIANT VARIANT scalar n ;VARIANT ;SUMTYPE TRUSTED: LRD-TCV ( -- n ) construct lrd-choice bogus 1 ;"
   s" error[E-CONSTRUCT-UNKNOWN-VARIANT]: bad construct: unknown variant" s" :1:125" TRUSTED-REFUSED
   s" a TRUSTED: body's construct of one token is refused" T-LABEL
   s" SUMTYPE lrd-choice VARIANT empty ;VARIANT VARIANT scalar n ;VARIANT ;SUMTYPE TRUSTED: LRD-TC1 ( -- n ) construct lrd-choice ;"
   s" error[E-CONSTRUCT-UNTERMINATED]: bad construct: missing family or variant token"
      s" :1:125" TRUSTED-REFUSED
   s" a TRUSTED: body's unmodeled immediate is refused" T-LABEL
   s" : LRD-TIM ( -- ) parse-name drop ; immediate TRUSTED: LRD-TIB ( -- n ) LRD-TIM 73 ;"
   s" error[E-UNMODELED-IMMEDIATE]: `LRD-TIM` reads the source after it" s" :1:72" TRUSTED-REFUSED
   s" a TRUSTED: body's i outside a loop is refused" T-LABEL
   s" TRUSTED: LRD-TL ( -- n ) i ;"
   s" error[E-NO-LOOP]: no loop is open here" s" :1:26" TRUSTED-REFUSED
   s" a TRUSTED: body's dead quotation inside a quotation is refused at its opener" T-LABEL
   BODY$ s" TRUSTED: LRD-DEADQ ( -- [ -- n ] ) [: 1 exit [: 2 ;] ;] ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-DEAD-CODE]: `[:` never runs" s" :1:46" BODY-REJECT-AT
   s" a TRUSTED: body's dead string holding ;] in a quotation is refused at its opener" T-LABEL
   BODY$ S\" TRUSTED: LRD-DEADQS ( -- [ -- n ] ) [: 1 exit s\" a ;] b\" drop ;] ;" FS:WRITE-ALL
   BODY$ RUN
   S\" error[E-DEAD-CODE]: `s\"` never runs" s" :1:47" BODY-REJECT-AT
   s" a TRUSTED: body's first refusal in walk order is the one the load reports" T-LABEL
   BODY$ s" SUMTYPE lrd-choice VARIANT empty ;VARIANT VARIANT scalar n ;VARIANT ;SUMTYPE TRUSTED: LRD-NOOFU ( str -- n ) 5 construct lrd-choice scalar MATCH lrd-choice scalar 10 + ENDOF ;MATCH nosuchword ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-MATCH-MISSING-OF]: bad match: variant token must be followed by OF"
      s" :1:164" BODY-REJECT-AT
   s" a TRUSTED: body with a wrong stack effect still passes" T-LABEL
   BODY$ s" TRUSTED: LRD-TE ( -- n ) ;" FS:WRITE-ALL
   BODY$ RUN  ASSERT-OK
   BODY$ CHECK-ALL-VERIFY-RUN  ASSERT-OK ;

\ A rejected step in a TRUSTED: body lowers as the raw effect the scan splices,
\ so `2dup` over a two-cell view copies two cells.
: TEST-T0-RAW-SPLIT ( -- )
   s" T0 compiles a rejected TRUSTED: step as its raw effect" T-LABEL
   BODY$ s" require src/lib/c2-memory.f require src/lib/c2-bytes.f TRUSTED: LRD-SPLIT ( mut-view<x,y,z,u8> -- mut-view<x,y,z,u8> ^u8 n ) 2dup ; variable LRD-LEN variable LRD-LEN2 : LRD-ROOT ( mut-view<p,p,a,u8> -- mut-view<p,p,a,u8> ) LRD-SPLIT LRD-LEN ! drop C2-BYTES:MUT-LENGTH swap LRD-LEN2 ! ; : LRD-RUN ( -- ) C2-MEM:OWNER-SIZE [: LRD-ROOT ;] C2-MEM:WITH-MUT ; LRD-RUN LRD-LEN @ . LRD-LEN2 @ . cr" FS:WRITE-ALL
   BODY$ RUN S\" 8\n8\n" ASSERT-OK-OUT ;

\ A rejected `!` of a two-cell product in a TRUSTED: body splices its own typed
\ rows and keeps their width fact, so it stores both cells.
: TEST-T0-RAW-STORE ( -- )
   s" T0 compiles a rejected TRUSTED: store at its field width" T-LABEL
   BODY$ s" STRUCTURE lrd-pt FIELD x n FIELD y n ;STRUCTURE TYPED-VARIABLE LRD-PV lrd-pt TRUSTED: LRD-SET ( n n ^lrd-pt -- ) ! ; : LRD-STORE ( -- n ) 7 3 4 LRD-PV LRD-SET ; LRD-STORE . depth . cr" FS:WRITE-ALL
   BODY$ RUN S\" 7\n0\n" ASSERT-OK-OUT ;

\ A storage declaration whose definer cannot size its type is the checker's
\ rejection, named for the declared word in HEAD and placed at the unknown type.
: STORAGE-REJECT ( str str -- ) {: src:str head:str :}
   BODY$ src FS:WRITE-ALL
   BODY$ RUN
   head ASSERT-NAMED
   ERR$ s" ^ unknown type" STR:CONTAINS? TTRUE ;

: TEST-STORAGE ( -- )
   s" undefined storage types are named rejections" T-LABEL
   s" 4 TYPED-BUFFER LRD-STG-TB lrd-stg-none" 
      s" error[E-BAD-STORAGE]: the type of `LRD-STG-TB`" STORAGE-REJECT
   s" TYPED-VARIABLE LRD-STG-TV lrd-stg-none" 
      s" error[E-BAD-STORAGE]: the type of `LRD-STG-TV`" STORAGE-REJECT
   s" 4 LAYOUT-BUFFER LRD-STG-LB lrd-stg-none" 
      s" error[E-BAD-STORAGE]: the type of `LRD-STG-LB`" STORAGE-REJECT
   s" DYNAMIC-BUFFER LRD-STG-DB lrd-stg-none" 
      s" error[E-BAD-STORAGE]: the type of `LRD-STG-DB`" STORAGE-REJECT
   s" DEFER-LAYOUT-BUFFER LRD-STG-DL lrd-stg-none" 
      s" error[E-BAD-STORAGE]: the type of `LRD-STG-DL`" STORAGE-REJECT ;

\ SRC as the body exits RC, its stderr holding the record HEAD placed at PLACE.
: CODE-REJECT-AT ( str str str n -- )
   {: src:str head:str place:str rc:n :}
   BODY$ src FS:WRITE-ALL
   BODY$ RUN
   ERR$ head STR:CONTAINS? TTRUE
   BODY$ place ASSERT-AT
   OUT-U @ 0 T=
   EXITED @ TTRUE
   RC @ rc T= ;

\ A definer with no signature stops at the word being defined, or at `does>`
\ for a clause.
: TEST-MISSING-SIGNATURE ( -- )
   s" a definer's missing signature names its class, token and line" T-LABEL
   s" : LRD-MK ( n -- ) create , does> @ ;"
   s" error[E-MISSING-SIGNATURE]: `does>` has no closed `( -- )` signature"
      s" :1:28" 70 CODE-REJECT-AT
   s" defer LRD-D"
   s" error[E-MISSING-SIGNATURE]: `LRD-D` has no closed `( -- )` signature"
      s" :1:7" 70 CODE-REJECT-AT ;

\ Reopening a package the engine sealed stops at the package's name.
: TEST-SEALED-PACKAGE ( -- )
   s" a sealed package's reopening names its class, package and line" T-LABEL
   S\" package NDICT\n;package"
   s" error[E-SEALED-PACKAGE]: `NDICT` would change a sealed package"
      s" :1:9" 70 CODE-REJECT-AT ;

\ A definition into a package the engine sealed stops at its whole name.
: TEST-SEALED-DEFINE ( -- )
   s" a definition into a sealed package names its class, whole name and line" T-LABEL
   s" : NDICT:FOO ( -- ) ;"
   s" error[E-SEALED-PACKAGE]: `NDICT:FOO` would change a sealed package"
      s" :1:3" 70 CODE-REJECT-AT ;

\ A name a sealed package already holds is rejected as sealed, as the check
\ rejects it: the seal is asked before the duplicate.
: TEST-SEALED-DUPLICATE ( -- )
   s" a duplicate definition into a sealed package names the seal" T-LABEL
   S\" package SP\npublic\n: A ( -- ) ;\nseal-package\n;package\n: SP:A ( -- ) ;\n"
   s" error[E-SEALED-PACKAGE]: `SP:A` would change a sealed package"
      s" :6:3" 70 CODE-REJECT-AT
   s" a duplicate export into a sealed package names the seal" T-LABEL
   SB-RESET
   S\" package SP2\npublic\n: A ( -- ) ;\n" SB-APPEND
   S\" : MK ( n -- ) create , does> ( -- n ) @ ;\n;package\n" SB-APPEND
   S\" package SP\npublic\n: A ( -- ) ;\nseal-package\nEXPORT SP2:A\n" SB-APPEND
   S\" s\" ACCEPTED\" type cr\n;package\n" SB-APPEND
   SB$ s" error[E-SEALED-PACKAGE]: `SP2:A` would change a sealed package"
      s" :10:8" 70 CODE-REJECT-AT ;

\ A string `s"` copies out of the file, which its line 3 `evaluate`s, is not
\ the file's bytes, so its rejection is placed at that `evaluate`, with the
\ string in an evaluated note.
: ASSERT-EVALUATED ( str str -- )
   {: text:str label:str :}
   SB-RESET s" = evaluated: " SB-APPEND text SB-APPEND
   ERR$ SB$ STR:CONTAINS? TTRUE
   SB-RESET s" ^ " SB-APPEND label SB-APPEND
   ERR$ SB$ STR:CONTAINS? TTRUE ;

: TEST-EVALUATED-PLACE ( -- )
   s" an evaluated string's rejection is placed at its evaluate" T-LABEL
   BODY$ S\" \n\ns\" lrd-zz-undefined\" evaluate\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-UNDEFINED]: cannot find word `lrd-zz-undefined`" ASSERT-NAMED
   BODY$ s" :3:22" ASSERT-AT
   s" lrd-zz-undefined" s" not found" ASSERT-EVALUATED ;

\ A slice of the file's own bytes that the file `evaluate`s is file text, so a
\ rejection in it names the file's line of the rejected token, whichever writer
\ rejects it.
: TEST-EVALUATED-SLICE ( -- )
   s" an evaluated slice of the file is rejected at its line" T-LABEL
   BODY$ S\" \n\nparse-name lrd-zz-undefined evaluate\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-UNDEFINED]: cannot find word `lrd-zz-undefined`" s" :3:12"
      BODY-REJECT-AT
   s" the checker places a rejection in an evaluated slice on the same line" T-LABEL
   BODY$ S\" \n\n5 parse-name c@ evaluate drop\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-MISMATCH]: `c@` takes ^u8" s" :3:14" BODY-REJECT-AT
   s" the native compiler places a rejection in a slice past the evaluating line" T-LABEL
   BODY$ S\" \n\nparse-name x str> drop 29 + 27 evaluate\n: LRD-QQ ( -- )\n5 c@ drop ;\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-MISMATCH]: `c@` takes ^u8" s" :5:3" BODY-REJECT-AT
   s" the native compiler places a rejection at the closing ; of a slice" T-LABEL
   BODY$ S\" \n\nparse-name x str> drop 29 + 29 evaluate\nTRUSTED: LRD-SF ( -- ) 0 if\n;\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-CONTROL-OPEN]: a control structure is still open at the end of the definition"
      s" :5:1" BODY-REJECT-AT ;

\ body.f keeps a token of its line 2 and includes mark.f, which writes a
\ record at it: the record is placed in body.f, not in the text that loaded it.
: ASSERT-OUTER-PLACE ( -- )
   EXITED @ TTRUE
   RC @ 0 T=
   SB-RESET  s"  --> " SB-APPEND  BODY$ SB-APPEND  s" :2:12" SB-APPEND  10 SB-APPEND-C
   ERR$ SB$ STR:COUNT-SUB 2 T= ;

: TEST-OUTER-FILE-PLACE ( -- )
   MARK$ s" LRD-MARK" FS:WRITE-ALL
   SB-RESET
   S\" PTR-VARIABLE LRD-TOK-A  variable LRD-TOK-U\n" SB-APPEND
   S\" parse-name LRD-HERE str> LRD-TOK-U ! LRD-TOK-A !\n" SB-APPEND
   S\" : LRD-MARK ( -- )\n   s\" E-LRD-MARK\" REJECTION:OPEN\n" SB-APPEND
   S\"   s\" a kept record\" REJECTION:EMIT-STR\n" SB-APPEND
   S\"   LRD-TOK-A @ LRD-TOK-U @ >str REJECTION:AT\n" SB-APPEND
   S\"   s\" here\" REJECTION:EMIT-STR\n" SB-APPEND
   S\"   REJECTION:KEEP ;\nLRD-MARK\ninclude " SB-APPEND  MARK$ SB-APPEND  10 SB-APPEND-C
   BODY$ SB$ FS:WRITE-ALL
   s" a token of an outer file is placed in that file under --load" T-LABEL
   BODY$ RUN  ASSERT-OUTER-PLACE
   s" a token of an outer file is placed in that file under tools/check.f" T-LABEL
   BODY$ CHECK-RUN  ASSERT-OUTER-PLACE ;

\ A structure the checker finds open at a body's closing `;`, a plain body's or
\ a does> clause's, is placed at that `;` (column 1 of PLACE's line).
: ASSERT-CLOSE-LINE ( str -- ) {: place:str :}
   BODY$ RUN
   s" error[E-CONTROL-OPEN]: a control structure is still open at the end of the definition"
      place BODY-REJECT-AT ;

: TEST-OPEN-AT-CLOSE ( -- )
   s" an if open at a later line's ; is rejected on the line of the ;" T-LABEL
   BODY$ S\" : LRD-OI ( bool -- ) if\n\n;\n" FS:WRITE-ALL
   s" :3:1" ASSERT-CLOSE-LINE
   s" a does> clause leaving an if open is rejected on the line of its ;" T-LABEL
   BODY$ S\" : LRD-MKO ( n -- ) create ,\ndoes> ( -- )\n@ 0= if\n;\n" FS:WRITE-ALL
   s" :4:1" ASSERT-CLOSE-LINE ;

\ A load while a declaration is open is rejected at the declaration's opener.
: TEST-LOAD-IN-DECLARATION ( -- )
   s" an include inside an open FUNCTION: is rejected at the FUNCTION:" T-LABEL
   BODY$ S\" require src/lib/ffi-abi.f\nPROCESS-SYMBOLS\nFUNCTION: LRD-FN no_symbol ( -- )\ninclude lrd-none.f\n;FUNCTION\n"
   FS:WRITE-ALL
   BODY$ RUN
   s" error[E-UNCLOSED]: `FUNCTION:` is still open when `include` loads a file"
   s" :3:1" BODY-REJECT-AT ;

\ A stored signature the declaration rejects is placed on its rejected token's
\ line, not the name's.
: TEST-BAD-SIGNATURE-LINE ( -- )
   s" a rejected stored signature on a later line is rejected on that line" T-LABEL
   BODY$ S\" TRUSTED: LRD-BS\n  ( -- nosuch:fam )\n  1 ;\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-BAD-STORED-SIGNATURE]: the signature of `LRD-BS` cannot be recorded"
      s" :2:8" BODY-REJECT-AT ;

: TEST-REPLAY-TASK ( -- )
   s" a replay inside a definition while a task is live is rejected" T-LABEL
   BODY$ S\" require src/lib/task.f\nrequire src/lib/test/wait.f\nrequire src/habu/verify-source.f\nTASK:MIN-STACK TASK:TASK WORKER\nvariable READY\n: SPIN ( -- ) 1 READY atomic! begin TASK:PAUSE again ;\n: GO ( -- ) ['] SPIN WORKER TASK:ACTIVATE  READY 1 WORKER TEST-WAIT:FOR-CELL ;\n: RPL ( str -- ) EFFECT:EMPTY define-word [: s\" : RA ( -- ) ;\" VERIFY:SOURCE-BUF-IN-SCOPE ;] CHECK:SCOPED ;\nGO\ns\" LRD-OUTER\" RPL ;\n" FS:WRITE-ALL
   BODY$ RUN
   ERR$ s" error[E-VERIFY-WINDOW]: the checker's replay ran inside a definition while a task is live" STR:COUNT-SUB 1 T=
   BODY$ s" :10:15" ASSERT-AT
   OUT-U @ 0 T=
   EXITED @ TTRUE
   RC @ 70 T=
   s" a task started inside a replay of a definition is rejected and the definition completes" T-LABEL
   BODY$ S\" require src/lib/task.f\nrequire src/lib/test/wait.f\nrequire src/habu/verify-source.f\nTASK:MIN-STACK TASK:TASK WORKER\nvariable READY\n: SPIN ( -- ) 1 READY atomic! begin TASK:PAUSE again ;\n: GO ( -- ) ['] SPIN WORKER TASK:ACTIVATE  READY 1 WORKER TEST-WAIT:FOR-CELL ;\n: RPL ( -- ) [: GO s\" : RA ( -- ) ;\" VERIFY:SOURCE-BUF-IN-SCOPE ;] CHECK:SCOPED ;\n: EV ( str -- ) EFFECT:EMPTY EFFECT:N EFFECT:OUT define-word [: RPL ;] catch . ;\ns\" OUTER\" EV 81 ;\nOUTER . cr\n: AFTER ( -- n ) 82 ;\nAFTER . cr\n" FS:WRITE-ALL
   BODY$ RUN
   OUT$ s\" -3604\n81\n\n82\n\n" STR:= TTRUE
   ERR-U @ 0 T=
   EXITED @ TTRUE
   RC @ 0 T= ;

\ A verification renders and parses, so one kept as another verification's
\ action is rejected where it is kept.
: TEST-WINDOW-KEPT ( -- )
   s" a verification kept as another verification's action is rejected" T-LABEL
   BODY$ S\" require src/habu/verify-source.f\n: LRD-IN ( -- ) s\" : RB ( -- ) ;\" VERIFY:SOURCE-BUF-IN-SCOPE ;\n: LRD-NEST ( -- ) s\" : RA ( -- ) ;\" [: LRD-IN ;] VERIFY:SOURCE-BUF-THEN-IN-SCOPE ;\nLRD-NEST\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-MISMATCH]: this quotation does more than the type that keeps it states"
      s" :3:50" BODY-REJECT-AT
   ERR$ s" = found: str [ -- renders parses nominal ]" STR:CONTAINS? TTRUE ;

\ VERIFY:ON-CANDIDATE runs while a composition is open and states no facts, so
\ installing a composition in it is rejected at the `is`.
: TEST-COMPOSE-KEPT ( -- )
   s" a composition installed as the candidate hook is rejected" T-LABEL
   BODY$ S\" require src/habu/verify-source.f\n: LRD-AGAIN ( str str n n -- )\n   2drop drop drop  s\" \" s\" b.f\" s\" b\" VERIFY:SOURCE-COMPOSE-QUIET-IN-SCOPE ;\n: LRD-HOOK ( -- ) ['] LRD-AGAIN is VERIFY:ON-CANDIDATE ;\nLRD-HOOK\n2 VERIFY:CURSOR!\ns\" DU\" s\" lrd-a.f\" s\" lrd-a\" VERIFY:SOURCE-COMPOSE-QUIET-IN-SCOPE\n" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-MISMATCH]: this quotation does more than the type that keeps it states"
      s" :4:33" BODY-REJECT-AT
   ERR$ s" = found: [ str str n n -- renders parses nominal ]" STR:CONTAINS? TTRUE ;

\ A rejected `cast:` names its code, place, word and reason.
: TEST-CAST ( -- )
   s" a cast of one cell into three names its arity" T-LABEL
   BODY$ s" cast: LRD-WIDE ( n -- ^u8 n )" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-CAST-ARITY]: in `cast: LRD-WIDE`, the output is not one term over the stack below"
      s" :1:7" BODY-REJECT-AT ;

\ A checked body that calls a word acting on source or checker state is rejected
\ E-UNSAFE, naming the word and why, placed at the call, with evaluate-closed as
\ the help.
: TEST-UNSAFE ( -- )
   s" a checked body calling evaluate names E-UNSAFE and why" T-LABEL
   BODY$ s" : LRD-EV ( ^u8 n -- ) evaluate ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-UNSAFE]: `evaluate` reads source or changes the compiler's or checker's state, which no stack effect describes"
      s" :1:23" BODY-REJECT-AT
   ERR$ s" `evaluate-closed`" STR:CONTAINS? TTRUE ;

\ A top-level keyword in a checked body is named as a keyword, with writing it
\ at top level as the help.
: TEST-KEYWORD ( -- )
   s" a checked body using public names it a top-level keyword" T-LABEL
   BODY$ s" : LRD-KW ( -- ) public ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-UNDEFINED]: `public` is a top-level keyword, not a word"
      s" :1:17" BODY-REJECT-AT
   ERR$ s" outside any definition" STR:CONTAINS? TTRUE ;

\ A top-level parser in a checked body is named as a parser, with its bracket
\ form as the help.
: TEST-KEYWORD-CHAR ( -- )
   s" a checked body using char names it a top-level parser" T-LABEL
   BODY$ s" : LRD-KCH ( -- n ) char ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-UNDEFINED]: `char` is a top-level parser, not a word"
      s" :1:20" BODY-REJECT-AT
   ERR$ s" help: write `[char]` in a body" STR:CONTAINS? TTRUE ;

: TEST-KEYWORD-TICK ( -- )
   s" a checked body using ' names it a top-level parser" T-LABEL
   BODY$ s" : LRD-KT ( -- n ) ' ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-UNDEFINED]: `'` is a top-level parser, not a word"
      s" :1:19" BODY-REJECT-AT
   ERR$ s" help: write `[']` in a body" STR:CONTAINS? TTRUE ;

\ A `:}` with no `{:` open is told it closes no locals list.
: TEST-LOCALS-END ( -- )
   s" a checked body's stray :} closes no locals list" T-LABEL
   BODY$ s" : LRD-LE ( -- ) :} ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-UNDEFINED]: `:}` closes no locals list"
      s" :1:17" BODY-REJECT-AT
   ERR$ s" ^^ no `{:` open" STR:CONTAINS? TTRUE
   ERR$ s" help: a locals list begins with `{:` and this `:}` closes none: delete it, or write `{:` where the list begins"
      STR:CONTAINS? TTRUE ;

: ASSERT-CONSTANT-KEYWORD ( str -- ) {: at:str :}
   s" error[E-UNDEFINED]: `constant` is a top-level keyword, not a word"
      at BODY-REJECT-AT
   ERR$ s" outside any definition" STR:CONTAINS? TTRUE ;

\ A checked body's `constant` is named a keyword under either loader, whatever
\ inputs the body declares.
: TEST-KEYWORD-CONSTANT ( -- )
   s" a checked body using constant names it a top-level keyword" T-LABEL
   BODY$ s" : LRD-KC ( -- ) constant ;" FS:WRITE-ALL
   BODY$ RUN  s" :1:17" ASSERT-CONSTANT-KEYWORD
   s" tools/check.f names a body's constant a top-level keyword" T-LABEL
   BODY$ CHECK-RUN  s" :1:17" ASSERT-CONSTANT-KEYWORD
   s" a body whose input feeds constant names it a top-level keyword" T-LABEL
   BODY$ s" : LRD-KC ( n -- ) constant ;" FS:WRITE-ALL
   BODY$ RUN  s" :1:19" ASSERT-CONSTANT-KEYWORD ;

\ The record the constant's value gets in its place.
: ASSERT-TAKES ( str str -- ) {: type:str held:str :}
   SB-RESET  s" error[E-MISMATCH]: `LRD-CT` takes " SB-APPEND  type SB-APPEND
   s" ; the stack holds " SB-APPEND  held SB-APPEND
   SB$ s" :7:23" BODY-REJECT-AT ;

\ LRD-KQ is open in its public section, with LRD-KP's constant LRD-X exported.
: EXPORT-CONSTANT+ ( str -- ) {: value:str :}
   s" package LRD-KP public " SB-APPEND  value SB-APPEND
   S\"  constant LRD-X ;package\npackage LRD-KQ public EXPORT LRD-KP:LRD-X " SB-APPEND ;

: CONSTANT-BODY! ( str str -- ) {: type:str name:str :}
   SB-RESET  s" : LRD-CT ( " SB-APPEND  type SB-APPEND
   S\"  -- ) drop ;\n5 constant LRD-K\nLRD-K constant LRD-A\n5 >MS constant LRD-M\n" SB-APPEND
   s" 5" EXPORT-CONSTANT+
   S\" global LRD-X constant LRD-E ;package\n" SB-APPEND
   s" : LRD-CU ( -- ) " SB-APPEND  name SB-APPEND  S\"  LRD-CT ;\n" SB-APPEND
   BODY$ SB$ FS:WRITE-ALL ;

: ASSERT-CONSTANT-TYPE ( str str -- ) {: type:str name:str :}
   type name CONSTANT-BODY!
   BODY$ RUN  type s" n" ASSERT-TAKES
   BODY$ CHECK-ALL-VERIFY-RUN  type s" n" ASSERT-TAKES ;

\ A number constant and an alias of it are numbers where a role, a flag or a
\ pointer is taken, to the load and to the check.
: TEST-CONSTANT-TYPE ( -- )
   s" a number constant is no role, flag or pointer" T-LABEL
   s" ms" s" LRD-K" ASSERT-CONSTANT-TYPE
   s" bool" s" LRD-K" ASSERT-CONSTANT-TYPE
   s" ^u8" s" LRD-K" ASSERT-CONSTANT-TYPE
   s" an alias of a number constant is no role, flag or pointer" T-LABEL
   s" ms" s" LRD-A" ASSERT-CONSTANT-TYPE
   s" bool" s" LRD-A" ASSERT-CONSTANT-TYPE
   s" ^u8" s" LRD-A" ASSERT-CONSTANT-TYPE
   s" an alias of an exported number constant is no role" T-LABEL
   s" ms" s" LRD-E" ASSERT-CONSTANT-TYPE
   s" a constant of a role is that role" T-LABEL
   s" n" s" LRD-M" CONSTANT-BODY!
   BODY$ RUN  s" n" s" ms" ASSERT-TAKES ;

: EXPORT-COUNT-BODY! ( str -- ) {: value:str :}
   SB-RESET  S\" : LRD-XB ( -- n ) 16 ;\n" SB-APPEND
   value EXPORT-CONSTANT+
   S\" STRUCTURE lrd-kb BUFFER bytes LRD-X ;STRUCTURE ;package\n" SB-APPEND
   BODY$ SB$ FS:WRITE-ALL ;

: TEST-EXPORT-COUNT ( -- )
   s" an exported constant is a BUFFER's count" T-LABEL
   s" 16" EXPORT-COUNT-BODY!
   BODY$ RUN ASSERT-OK
   BODY$ CHECK-ALL-VERIFY-RUN ASSERT-OK
   s" an exported constant the run computes leaves a BUFFER's count to the run" T-LABEL
   s" LRD-XB" EXPORT-COUNT-BODY!
   BODY$ CHECK-ALL-VERIFY-RUN
   ERR$ s" error[" STR:CONTAINS? TFALSE
   ERR$ s" W-CHECK-DEFERRED" STR:CONTAINS? TTRUE ;

: TEST-REQUIRE-CHAIN ( -- )
   s" require-chain reject names the undefined word" T-LABEL
   OUTER$ RUN
   ASSERT-UNDEF ;

\ A file that leaves cells is rejected once, by one record naming the count,
\ placed at the token that pushed the bottom cell, in the innermost file. Paths
\ are matched by their file names: the temporary root may resolve through a
\ symbolic link.
: ASSERT-RESIDUE ( str str -- ) {: msg:str at:str :}
   EXITED @ TTRUE
   RC @ 70 T=
   OUT-U @ 0 T=
   ERR$ s" error[E-EVAL-RESIDUE]: " STR:STARTS-WITH? TTRUE
   ERR$ msg STR:CONTAINS? TTRUE
   ERR$ s" E-EVAL-RESIDUE" STR:COUNT-SUB 1 T=
   ERR$ at STR:CONTAINS? TTRUE
   ERR$ s" uncaught throw" STR:CONTAINS? TFALSE ;

: TEST-RESIDUE ( -- )
   s" residue names the cell count and the file" T-LABEL
   RES$ RUN
   s" this file leaves 2 cells" s" /residue.f:1:1" ASSERT-RESIDUE
   ERR$ s" = left: n n" STR:CONTAINS? TTRUE
   s" a declaration's leftover cell is residue too" T-LABEL
   RTYPE$ RUN
   s" this file leaves 1 cell " s" /residue-type.f:2:1" ASSERT-RESIDUE
   s" nested residue is named once, at the innermost file" T-LABEL
   RNEST$ RUN
   s" this file leaves 2 cells" s" /residue.f:1:1" ASSERT-RESIDUE
   ERR$ s" residue-nest.f" STR:CONTAINS? TFALSE
   s" caught residue prints its record and keeps its code" T-LABEL
   RCATCH$ RUN
   EXITED @ TTRUE
   RC @ 0 T=
   OUT$ S\" 70\n" STR:= TTRUE
   ERR$ s" error[E-EVAL-RESIDUE]: this file leaves 2 cells" STR:STARTS-WITH? TTRUE
   ERR$ s" /residue.f:1:1" STR:CONTAINS? TTRUE
   ERR$ s" E-EVAL-RESIDUE" STR:COUNT-SUB 1 T= ;

: ASSERT-REJECTED ( n -- )
   {: rc:n :}
   ERR$ SB$ T$=
   OUT-U @ 0 T=
   EXITED @ TTRUE
   RC @ rc T= ;

: ASSERT-TARGET ( -- )
   70 ASSERT-REJECTED ;

\ The name `--target` takes for the host, which the child engine runs on.
: HOST-NAME$ ( -- str )
   RTARGET:HOST-TARGET RTARGET:PROFILE@ RTARGET:PLATFORM-NAME ;

: TEST-TARGET ( -- )
   s" a ?TARGET stop prints the rejection form" T-LABEL
   TARGET$ RUN
   SB-RESET
   s" error[E-TARGET]: this file does not build for " SB-APPEND
   HOST-NAME$ SB-APPEND  10 SB-APPEND-C
   s"  --> " SB-APPEND  TARGET$ SB-APPEND  S\" :1:7\n  |\n" SB-APPEND
   S\" 1 | false ?TARGET\n" SB-APPEND
   S\"   |       ^^^^^^^ the target test fails here\n" SB-APPEND
   S\"   = help: build this file only for a target its test admits, or widen the test\n\n"
   SB-APPEND
   ASSERT-TARGET
   s" a ?TARGET stop prints one JSON line in JSON mode" T-LABEL
   TARGET-JSON$ RUN
   SB-RESET
   S\" {\"severity\":\"error\",\"code\":\"E-TARGET\",\"message\":\"this file does not build for "
   SB-APPEND  HOST-NAME$ SB-APPEND
   S\" \",\"file\":\"" SB-APPEND  TARGET-JSON$ SB-APPEND
   S\" \",\"line\":2,\"column\":7,\"byte_start\":27,\"byte_end\":34" SB-APPEND
   S\" ,\"token\":\"?TARGET\",\"source_line\":\"false ?TARGET\"" SB-APPEND
   S\" ,\"label\":\"the target test fails here\"" SB-APPEND
   S\" ,\"help\":\"build this file only for a target its test admits, or widen the test\"}\n"
   SB-APPEND
   ASSERT-TARGET
   s" a ?TARGET a definition calls has no place: its token is the caller" T-LABEL
   TARGET-DEF$ RUN
   SB-RESET
   s" error[E-TARGET]: this file does not build for " SB-APPEND
   HOST-NAME$ SB-APPEND  10 SB-APPEND-C
   S\"   = help: build this file only for a target its test admits, or widen the test\n\n"
   SB-APPEND
   ASSERT-TARGET ;

\ Each case is its own child: a --load stops at its first rejection.
: TEST-DEF-ONCE ( -- )
   s" a rejected definition prints its diagnostic once" T-LABEL
   ONCE$ RUN
   SB-RESET
   s" error[E-MISMATCH]: F ends with nothing on the stack;" SB-APPEND
   S\"  its signature promises n\n --> " SB-APPEND
   ONCE$ SB-APPEND  S\" :1:16\n  |\n1 | : F ( n -- n ) drop ;\n" SB-APPEND
   S\"   |                ^^^^ the stack is empty after this\n" SB-APPEND
   S\"   = expected: n\n  = found: (nothing)\n" SB-APPEND
   S\"   = declared: n -- n\n  = inferred: n --\n" SB-APPEND
   S\"   = help: leave n after `drop`, or declare ( n -- )\n\n" SB-APPEND
   70 ASSERT-REJECTED
   s" an undefined word prints one E-UNDEFINED" T-LABEL
   ONCE-UNDEF$ RUN
   SB-RESET
   S\" error[E-UNDEFINED]: cannot find word `FOO`\n --> " SB-APPEND
   ONCE-UNDEF$ SB-APPEND
   S\" :1:12\n  |\n1 | : H ( -- ) FOO ;\n" SB-APPEND
   S\"   |            ^^^ not found\n" SB-APPEND
   s"   = help: define `FOO` before this point," SB-APPEND
   S\"  or check its spelling\n\n" SB-APPEND
   70 ASSERT-REJECTED
   s" a rejected definition prints one JSON line" T-LABEL
   ONCE-JSON$ RUN
   SB-RESET
   S\" {\"severity\":\"error\",\"code\":\"E-MISMATCH\"" SB-APPEND
   S\" ,\"message\":\"F ends with nothing on the stack;" SB-APPEND
   S\"  its signature promises n\",\"file\":\"" SB-APPEND
   ONCE-JSON$ SB-APPEND
   S\" \",\"line\":2,\"column\":16,\"byte_start\":36" SB-APPEND
   S\" ,\"byte_end\":40,\"token\":\"drop\"" SB-APPEND
   S\" ,\"source_line\":\": F ( n -- n ) drop ;\"" SB-APPEND
   S\" ,\"label\":\"the stack is empty after this\"" SB-APPEND
   S\" ,\"notes\":{\"expected\":\"n\",\"found\":\"(nothing)\"" SB-APPEND
   S\" ,\"declared\":\"n -- n\",\"inferred\":\"n --\"}" SB-APPEND
   S\" ,\"help\":\"leave n after `drop`, or declare ( n -- )\"}\n" SB-APPEND
   70 ASSERT-REJECTED ;

\ A declared row the body keeps is named on both sides and in the quotation, a
\ quotation's own rows never, even held twice; the help's effect loads.
: TEST-INFERRED-ROWS ( -- )
   s" an inferred effect names the rows it shares" T-LABEL
   BODY$ s" : LRD-ROWS ( R [ R -- R ] -- R [ R -- R ] ) dup >r execute r> 1 ;"
   FS:WRITE-ALL
   BODY$ RUN
   s" error[E-MISMATCH]: LRD-ROWS ends with [ R -- R ] n" ASSERT-NAMED
   ERR$ S\" = inferred: R [ R -- R ] -- R [ R -- R ] n\n" STR:CONTAINS? TTRUE
   ERR$ s" or declare ( R [ R -- R ] -- R [ R -- R ] n )" STR:CONTAINS? TTRUE
   BODY$
   s" : LRD-ROWS ( R [ R -- R ] -- R [ R -- R ] n ) dup >r execute r> 1 ;"
   FS:WRITE-ALL
   BODY$ RUN ASSERT-OK ;

: TEST-CAPTURE-RELEASE ( -- )
   s" a rejection under a capture that ends the run is printed" T-LABEL
   CAPTURE$ RUN
   SB-RESET
   S\" error[E-UNDEFINED]: cannot find word `CP-NOPE`\n --> " SB-APPEND
   CAPTURE$ SB-APPEND
   S\" :2:1\n  |\n2 | CP-NOPE\n  | ^^^^^^^ not found\n" SB-APPEND
   s"   = help: define `CP-NOPE` before this point," SB-APPEND
   S\"  or check its spelling\n\n" SB-APPEND
   70 ASSERT-REJECTED ;

: TEST-CAPTURE-SEALED ( -- )
   s" a sealed package's rejection under a capture is printed" T-LABEL
   BODY$ S\" package LRD-SEALED\nseal-package\n;package\nREJECTION:CAPTURE\npackage LRD-SEALED\n1 . cr\n"
   FS:WRITE-ALL
   BODY$ RUN
   SB-RESET
   S\" error[E-SEALED-PACKAGE]: `LRD-SEALED` would change a sealed package\n --> " SB-APPEND
   BODY$ SB-APPEND
   S\" :5:9\n  |\n5 | package LRD-SEALED\n  |         ^^^^^^^^^^ sealed\n" SB-APPEND
   s"   = help: put this in a package of your own:" SB-APPEND
   S\"  a sealed package takes no new words\n\n" SB-APPEND
   70 ASSERT-REJECTED ;

\ An undefined name that is the definition's own gets the `recurse` help only
\ as a call: a tick of `recurse` gives no xt, and a `does>` clause has none.
: TEST-RECURSE-HELP ( -- )
   s" a call of the definition's own name is told to use recurse" T-LABEL
   BODY$ s" : LRD-FACT ( n -- n ) dup 1 > IF dup 1 - LRD-FACT * THEN ;" FS:WRITE-ALL
   BODY$ RUN
   SB-RESET
   S\" error[E-UNDEFINED]: cannot find word `LRD-FACT`\n --> " SB-APPEND
   BODY$ SB-APPEND
   S\" :1:42\n  |\n1 | : LRD-FACT ( n -- n ) dup 1 > IF dup 1 - LRD-FACT * THEN ;\n" SB-APPEND
   S\"   |                                          ^^^^^^^^ not found\n" SB-APPEND
   s"   = help: `LRD-FACT` is the word this definition defines:" SB-APPEND
   S\"  call it from its own body with `recurse`\n\n" SB-APPEND
   70 ASSERT-REJECTED
   s" a tick of the definition's own name is told to define it" T-LABEL
   BODY$ s" : LRD-TICK ( -- xt ) ['] LRD-TICK ;" FS:WRITE-ALL
   BODY$ RUN
   SB-RESET
   S\" error[E-UNDEFINED]: cannot find word `LRD-TICK`\n --> " SB-APPEND
   BODY$ SB-APPEND
   S\" :1:26\n  |\n1 | : LRD-TICK ( -- xt ) ['] LRD-TICK ;\n" SB-APPEND
   S\"   |                          ^^^^^^^^ not found\n" SB-APPEND
   s"   = help: define `LRD-TICK` before this point," SB-APPEND
   S\"  or check its spelling\n\n" SB-APPEND
   70 ASSERT-REJECTED
   s" a quotation's call of the definition's own name is told to use recurse" T-LABEL
   BODY$ s" : LRD-QUOT ( -- ) [: LRD-QUOT ;] drop ;" FS:WRITE-ALL
   BODY$ RUN
   SB-RESET
   S\" error[E-UNDEFINED]: cannot find word `LRD-QUOT`\n --> " SB-APPEND
   BODY$ SB-APPEND
   S\" :1:22\n  |\n1 | : LRD-QUOT ( -- ) [: LRD-QUOT ;] drop ;\n" SB-APPEND
   S\"   |                      ^^^^^^^^ not found\n" SB-APPEND
   s"   = help: `LRD-QUOT` is the word this definition defines:" SB-APPEND
   S\"  call it from its own body with `recurse`\n\n" SB-APPEND
   70 ASSERT-REJECTED
   s" a does> clause's call of the definition's own name is not told to use recurse" T-LABEL
   BODY$ s" : LRD-DOES ( n -- ) create , does> ( -- ) @ LRD-DOES ;" FS:WRITE-ALL
   BODY$ RUN
   SB-RESET
   S\" error[E-UNDEFINED]: cannot find word `LRD-DOES`\n --> " SB-APPEND
   BODY$ SB-APPEND
   S\" :1:45\n  |\n1 | : LRD-DOES ( n -- ) create , does> ( -- ) @ LRD-DOES ;\n" SB-APPEND
   S\"   |                                             ^^^^^^^^ not found\n" SB-APPEND
   s"   = help: `LRD-DOES` is the word this definition defines: move the recursion into" SB-APPEND
   S\"  a named word with a declared effect and call that word from the `does>` clause\n\n" SB-APPEND
   70 ASSERT-REJECTED ;

\ The top-level lrd-held on line 5, after LRD-HOLD's public lrd-held,
\ is told LRD-HOLD's qualified form, not `recurse`: no body is open.
: TEST-UNDEF-HOLDER ( -- )
   s" a top-level word a package holds is told its qualified form" T-LABEL
   BODY$ S\" package LRD-HOLD\npublic\n: lrd-held ( -- ) ;\n;package\nlrd-held\n"
   FS:WRITE-ALL
   BODY$ RUN
   SB-RESET
   s" error[E-UNDEFINED]: cannot find word `lrd-held`" SB-APPEND
   S\" \n --> " SB-APPEND  BODY$ SB-APPEND
   S\" :5:1\n  |\n5 | lrd-held\n  | ^^^^^^^^ not found\n" SB-APPEND
   s"   = help: `lrd-held` is public in `LRD-HOLD`: " SB-APPEND
   s" write `LRD-HOLD:lrd-held`, or call it inside " SB-APPEND
   S\" `using LRD-HOLD` … `;using`\n\n" SB-APPEND
   70 ASSERT-REJECTED ;

\ The part LRD-OWNER:LRD-HID hides package LRD-HID, which holds lrd-len.
: UNDEF-HIDDEN-EXPECT ( -- )
   SB-RESET
   s" error[E-UNDEFINED]: cannot find word `LRD-HID:lrd-len`" SB-APPEND
   S\" \n --> " SB-APPEND  BODY$ SB-APPEND
   S\" :8:18\n  |\n8 | : LRD-USE ( -- ) LRD-HID:lrd-len ;\n" SB-APPEND
   S\"   |                  ^^^^^^^^^^^^^^^ not found\n" SB-APPEND
   s"   = help: rename the part `LRD-OWNER:LRD-HID`, " SB-APPEND
   S\" which hides package `LRD-HID` here\n\n" SB-APPEND ;

: TEST-UNDEF-HIDDEN ( -- )
   s" a qualified word a part hides is told to rename the part" T-LABEL
   SB-RESET
   S\" package LRD-HID\npublic\n: lrd-len ( -- ) ;\n;package\n" SB-APPEND
   S\" package LRD-OWNER\npackage LRD-HID\n;package\n" SB-APPEND
   S\" : LRD-USE ( -- ) LRD-HID:lrd-len ;\n;package\n" SB-APPEND
   BODY$ SB$ FS:WRITE-ALL
   BODY$ RUN
   UNDEF-HIDDEN-EXPECT  70 ASSERT-REJECTED
   s" tools/check.f tells a qualified word a part hides to rename the part"
   T-LABEL
   BODY$ CHECK-RUN
   UNDEF-HIDDEN-EXPECT  70 ASSERT-REJECTED ;

\ The keyword starts line 1, which holds LINE.
: BODY-ONLY-EXPECT ( str str -- ) {: word:str line:str :}
   SB-RESET
   s" error[E-UNDEFINED]: `" SB-APPEND  word SB-APPEND
   s" ` works only inside a definition" SB-APPEND
   S\" \n --> " SB-APPEND  BODY$ SB-APPEND
   S\" :1:1\n  |\n1 | " SB-APPEND  line SB-APPEND
   S\" \n  | " SB-APPEND
   word STR:LEN 0 ?do [char] ^ SB-APPEND-C loop
   s"  outside a definition" SB-APPEND  10 SB-APPEND-C
   s"   = help: move `" SB-APPEND  word SB-APPEND
   S\" ` into a `:` … `;` body\n\n" SB-APPEND ;

: TEST-BODY-ONLY ( -- )
   s" a top-level if is told to move into a definition" T-LABEL
   BODY$ S\" if\n" FS:WRITE-ALL
   BODY$ RUN
   s" if" s" if" BODY-ONLY-EXPECT  70 ASSERT-REJECTED
   s" tools/check.f tells a top-level if to move into a definition" T-LABEL
   BODY$ CHECK-RUN
   s" if" s" if" BODY-ONLY-EXPECT  70 ASSERT-REJECTED
   s" an unclosed top-level {: is told to move into a definition" T-LABEL
   BODY$ S\" {: a\n" FS:WRITE-ALL
   BODY$ RUN
   s" {:" s" {: a" BODY-ONLY-EXPECT  70 ASSERT-REJECTED
   s" tools/check.f tells an unclosed top-level {: to move into a definition"
   T-LABEL
   BODY$ CHECK-RUN
   s" {:" s" {: a" BODY-ONLY-EXPECT  70 ASSERT-REJECTED
   s" a top-level {: require :} is told to move into a definition" T-LABEL
   BODY$ S\" {: require :}\n" FS:WRITE-ALL
   BODY$ RUN
   s" {:" s" {: require :}" BODY-ONLY-EXPECT  70 ASSERT-REJECTED
   s" tools/check.f tells a top-level {: require :} to move into a definition"
   T-LABEL
   BODY$ CHECK-RUN
   s" {:" s" {: require :}" BODY-ONLY-EXPECT  70 ASSERT-REJECTED
   s" tools/check.f tells an if before an unclosed {: to move into a definition"
   T-LABEL
   BODY$ S\" if {: a\n" FS:WRITE-ALL
   BODY$ CHECK-RUN
   s" if" s" if {: a" BODY-ONLY-EXPECT  70 ASSERT-REJECTED ;

: TEST-TOP-LOCALS-END ( -- )
   s" a top-level :} is told it closes no locals list" T-LABEL
   BODY$ S\" :}\n" FS:WRITE-ALL
   BODY$ RUN
   SB-RESET
   s" error[E-UNDEFINED]: `:}` closes no locals list" SB-APPEND
   S\" \n --> " SB-APPEND  BODY$ SB-APPEND
   S\" :1:1\n  |\n1 | :}\n  | ^^ no `{:` open\n" SB-APPEND
   S\"   = help: delete it: a locals list is written only inside a definition\n\n"
      SB-APPEND
   70 ASSERT-REJECTED ;

\ A TRUSTED: body's `'` gets the record a checked body's `'` gets.
: TEST-TRUSTED-TICK ( -- )
   s" a TRUSTED: body using ' names it a top-level parser" T-LABEL
   BODY$ S\" TRUSTED: LRD-TT ( n -- xt ) ' nosuchword ;\n" FS:WRITE-ALL
   BODY$ RUN
   SB-RESET
   s" error[E-UNDEFINED]: `'` is a top-level parser, not a word" SB-APPEND
   S\" \n --> " SB-APPEND  BODY$ SB-APPEND
   S\" :1:29\n  |\n1 | TRUSTED: LRD-TT ( n -- xt ) ' nosuchword ;\n" SB-APPEND
   S\"   |                             ^ parser, not a word\n" SB-APPEND
   S\"   = help: write `[']` in a body\n\n" SB-APPEND
   70 ASSERT-REJECTED ;

\ Under --all-errors the scan goes on past the keyword, but not into its operand.
: TEST-BODY-OPERAND ( -- )
   s" tools/check.f --all-errors reads past a top-level [char]'s operand" T-LABEL
   BODY$ S\" [char] zzq\n" FS:WRITE-ALL
   BODY$ CHECK-ALL-RUN
   s" [char]" s" [char] zzq" BODY-ONLY-EXPECT  70 ASSERT-REJECTED
   s" tools/check.f --all-errors reads past a top-level {: group" T-LABEL
   BODY$ S\" {: a b :}\n" FS:WRITE-ALL
   BODY$ CHECK-ALL-RUN
   s" {:" s" {: a b :}" BODY-ONLY-EXPECT  70 ASSERT-REJECTED
   s" tools/check.f --all-errors reads past a top-level {: to the source's end" T-LABEL
   BODY$ S\" {: a\n" FS:WRITE-ALL
   BODY$ CHECK-ALL-RUN
   s" {:" s" {: a" BODY-ONLY-EXPECT  70 ASSERT-REJECTED
   s" tools/check.f --all-errors reads a top-level [type]'s operand as a type" T-LABEL
   BODY$ S\" [type] box< n >\n" FS:WRITE-ALL
   BODY$ CHECK-ALL-RUN
   s" [type]" s" [type] box< n >" BODY-ONLY-EXPECT  70 ASSERT-REJECTED
   s" tools/check.f --all-errors ends a top-level [type]'s operand before ;]" T-LABEL
   BODY$ S\" [type] ;]\n" FS:WRITE-ALL
   BODY$ CHECK-ALL-RUN
   ERR$ s" error[E-UNDEFINED]" STR:COUNT-SUB 2 T=
   ERR$ s" `;]` works only inside a definition" STR:CONTAINS? TTRUE
   RC @ 70 T=
   s" tools/check.f --all-errors reads a top-level is past a comment" T-LABEL
   BODY$ S\" is ( c ) zzq\n" FS:WRITE-ALL
   BODY$ CHECK-ALL-RUN
   s" is" s" is ( c ) zzq" BODY-ONLY-EXPECT  70 ASSERT-REJECTED ;

\ A structure sized by a constant only the run defines is left to the run;
\ only --verify-only reports a deferral, since no run follows to check it.
: TEST-TYPE-DEFERRED ( -- )
   s" [type] of a structure the run sizes is left to the run" T-LABEL
   BODY$ S\" : ROOM-BYTES ( -- n ) 24 ;\nROOM-BYTES constant ROOM\n" FS:WRITE-ALL
   BODY$ S\" STRUCTURE holder\n   FIELD token n\n   BUFFER bytes ROOM\n" FS:APPEND-FILE
   BODY$ S\" ;STRUCTURE\n: MAKE ( -- n ) [type] holder width>n ;\n" FS:APPEND-FILE
   BODY$ S\" package LRD-PKS\nglobal\n: LRD-GROOM-BYTES ( -- n ) 24 ;\n"
   FS:APPEND-FILE
   BODY$ S\" LRD-GROOM-BYTES constant LRD-GROOM\nSTRUCTURE lrd-gholder\n"
   FS:APPEND-FILE
   BODY$ S\"    FIELD token n\n   BUFFER bytes LRD-GROOM\n;STRUCTURE\n;package\n"
   FS:APPEND-FILE
   BODY$ S\" package LRD-PKT\n: LRD-T1 ( LRD-PKS:lrd-gholder -- ) drop ;\n"
   FS:APPEND-FILE
   BODY$ S\" : LRD-T2 ( lrd-gholder -- ) drop ;\n;package\n" FS:APPEND-FILE
   BODY$ CHECK-ALL-VERIFY-RUN
   ERR$ s" E-BAD-STORAGE" STR:CONTAINS? TFALSE
   ERR$ s" W-CHECK-DEFERRED" STR:CONTAINS? TTRUE
   ERR$ s" from `holder` on" STR:CONTAINS? TTRUE
   s" a structure a global section sizes by the run is its package's public type"
   T-LABEL
   ERR$ s" from `LRD-PKS:lrd-gholder` on" STR:CONTAINS? TTRUE
   ERR$ s" unknown type `lrd-gholder` in signature" STR:CONTAINS? TTRUE
   ERR$ s" E-UNKNOWN-SIGNATURE-TYPE" STR:COUNT-SUB 1 T= ;

\ A word or type a renderer's run may define is deferred only where one
\ declared at its call would resolve, or qualified by a package the check does
\ not know.
: TEST-TYPE-MARK-SCOPE ( -- )
   s" a use no earlier renderer's product would resolve stays rejected"
   T-LABEL
   BODY$ S\" package LRD-TM\ns\q \q evaluate\n" FS:WRITE-ALL
   BODY$ S\" : LRD-TL ( nosuch -- ) drop ;\n;package\n" FS:APPEND-FILE
   BODY$ S\" package LRD-TN\n: LRD-TQ ( LRD-TM:nosuch -- ) drop ;\n"
   FS:APPEND-FILE
   BODY$ S\" : LRD-TB ( nosuch -- ) drop ;\n" FS:APPEND-FILE
   BODY$ S\" : LRD-TBW ( -- ) LRD-NOWORD ;\n" FS:APPEND-FILE
   BODY$ S\" : LRD-TS ( STR:nosuch -- ) drop ;\n;package\n" FS:APPEND-FILE
   BODY$ S\" package LRD-TP\npublic\ns\q \q evaluate\n;package\n"
   FS:APPEND-FILE
   BODY$ S\" package LRD-TO\n: LRD-TR ( LRD-TP:nosuch -- ) drop ;\n;package\n"
   FS:APPEND-FILE
   BODY$ S\" package LRD-TA\npublic\ns\q \q evaluate\nprivate\n" FS:APPEND-FILE
   BODY$ S\" package LRD-TK\n: LRD-TE ( lrd-pubt -- ) drop ;\n;package\n"
   FS:APPEND-FILE
   BODY$ S\" ;package\npackage LRD-TG\nglobal\ns\q \q evaluate\n;package\n"
   FS:APPEND-FILE
   BODY$ S\" package LRD-TH\n: LRD-TC ( LRD-TG:lrd-gtyp -- ) drop ;\n"
   FS:APPEND-FILE
   BODY$ S\" : LRD-TD ( lrd-gtyp -- ) drop ;\n" FS:APPEND-FILE
   BODY$ S\" : LRD-TDW ( -- ) LRD-GWORD ;\n;package\n" FS:APPEND-FILE
   BODY$ S\" s\q \q evaluate\n: LRD-TW ( -- ) LRD-NP:LRD-NX ;\n" FS:APPEND-FILE
   BODY$ S\" : LRD-TV ( LRD-NP:lrd-rowid -- ) drop ;\n" FS:APPEND-FILE
   BODY$ CHECK-ALL-VERIFY-RUN
   ERR$ s" E-UNKNOWN-SIGNATURE-TYPE" STR:COUNT-SUB 4 T=
   ERR$ s" E-UNDEFINED" STR:COUNT-SUB 1 T=
   RC @ 70 T=
   s" a private renderer defers unknown types in its package only" T-LABEL
   ERR$ s" source from `nosuch` on" STR:COUNT-SUB 1 T=
   SB-RESET  BODY$ SB-APPEND  s" :3:12" SB-APPEND  ERR$ SB$ STR:CONTAINS? TTRUE
   s" a public renderer defers qualified unknown types from elsewhere" T-LABEL
   ERR$ s" from `LRD-TP:nosuch` on" STR:CONTAINS? TTRUE
   s" a part sees the type mark in its package's public section" T-LABEL
   ERR$ s" from `lrd-pubt` on" STR:CONTAINS? TTRUE
   s" a renderer in a global section marks its package's public types and every later bare word" T-LABEL
   ERR$ s" from `LRD-TG:lrd-gtyp` on" STR:CONTAINS? TTRUE
   ERR$ s" unknown type `lrd-gtyp` in signature" STR:CONTAINS? TTRUE
   ERR$ s" from `LRD-GWORD` on" STR:CONTAINS? TTRUE
   s" a renderer outside a package defers a package it may make" T-LABEL
   ERR$ s" from `LRD-NP:LRD-NX` on" STR:CONTAINS? TTRUE
   ERR$ s" from `LRD-NP:lrd-rowid` on" STR:CONTAINS? TTRUE ;

\ The body's check defers NAME and passes; then the body runs.
: ASSERT-QUALIFIED-DEFERS ( str -- ) {: name:str :}
   BODY$ CHECK-ALL-VERIFY-RUN
   SB-RESET  s" from `" SB-APPEND  name SB-APPEND  s" ` on" SB-APPEND
   ERR$ SB$ STR:CONTAINS? TTRUE
   RC @ 0 T=
   BODY$ RUN ;

\ A renderer's run in a package may define a name qualified by a package the
\ check does not know, by a qualified definition or DEFLINEAR.
: TEST-QUALIFIED-MARK ( -- )
   s" a renderer in a package defers a word of a package the check does not know"
   T-LABEL
   BODY$ S\" package LRD-QA\ns\q : LRD-QNEW:LRD-QW ( -- n ) 7 ;\q evaluate\n"
   FS:WRITE-ALL
   BODY$ S\" : LRD-QU ( -- n ) LRD-QNEW:LRD-QW ;\n;package\n" FS:APPEND-FILE
   s" LRD-QNEW:LRD-QW" ASSERT-QUALIFIED-DEFERS  ASSERT-OK
   s" a renderer in a package defers a type of a package the check does not know"
   T-LABEL
   BODY$ S\" package LRD-QA\ns\q DEFLINEAR LRD-QNONE:lrd-qt\q evaluate\n"
   FS:WRITE-ALL
   BODY$ S\" : LRD-QZ ( LRD-QNONE:lrd-qt -- LRD-QNONE:lrd-qt ) ;\n;package\n"
   FS:APPEND-FILE
   s" LRD-QNONE:lrd-qt" ASSERT-QUALIFIED-DEFERS  ASSERT-OK
   s" another package's public word defers a rendered qualified word" T-LABEL
   BODY$ S\" package LRD-QA s\q : LRD-QNEW:LRD-QW ( -- n ) 7 ;\q evaluate"
   FS:WRITE-ALL
   BODY$ S\"  ;package\npackage LRD-QB public\n" FS:APPEND-FILE
   BODY$ S\" : LRD-QU ( -- n ) LRD-QNEW:LRD-QW ; ;package\nLRD-QB:LRD-QU . cr\n"
   FS:APPEND-FILE
   s" LRD-QNEW:LRD-QW" ASSERT-QUALIFIED-DEFERS  s" 7" ASSERT-OK-OUT ;

\ BODY$ up to the top-level call of LRD-MK, which makes LRD-MADE, a word that
\ registers lrd-mt when it runs.
: MADE-HEAD ( -- )
   BODY$ S\" package LRD-MT\n: LRD-MREG ( -- ) s\q NEWTYPE lrd-mt\q evaluate-closed ;\n"
   FS:WRITE-ALL
   BODY$ S\" : LRD-MK ( -- ) s\q LRD-MADE\q EFFECT:EMPTY define-word\n"
   FS:APPEND-FILE
   BODY$ S\"    s\q LRD-MREG\q EFFECT:CALL postpone ; ;\nLRD-MK\n" FS:APPEND-FILE ;

\ BODY$ ends with SRC, then a use of lrd-mt; its check defers that use, and
\ the run defines it.
: MADE-DEFERS ( str -- ) {: src:str :}
   BODY$ src FS:APPEND-FILE
   BODY$ S\" : LRD-MW ( lrd-mt -- ) drop ;\n;package\n" FS:APPEND-FILE
   s" lrd-mt" ASSERT-QUALIFIED-DEFERS  ASSERT-OK ;

\ A word a definer made may register a type when it runs. A buffer check
\ resolves no top-level token, so this case runs through tools/check.f.
: TEST-MADE-TYPE-MARK ( -- )
   s" a top-level call of a word the check did not see defers a later missing type"
   T-LABEL
   MADE-HEAD  S\" LRD-MADE\n" MADE-DEFERS
   s" a call of a made word in a structure's body defers a later missing type"
   T-LABEL
   MADE-HEAD
   S\" BEGIN-STRUCTURE LRD-MS LRD-MADE CELL +FIELD LRD-MS.A END-STRUCTURE\n"
   MADE-DEFERS
   s" a call in a structure's body of a definition the check left to the run defers a later missing type"
   T-LABEL
   MADE-HEAD  BODY$ S\" : LRD-MU ( -- ) LRD-MADE ;\n" FS:APPEND-FILE
   S\" BEGIN-STRUCTURE LRD-MS LRD-MU CELL +FIELD LRD-MS.A END-STRUCTURE\n"
   MADE-DEFERS
   s" a definer that calls a made word defers a later missing type" T-LABEL
   MADE-HEAD
   S\" : LRD-MD ( -- ) LRD-MADE create 0 , does> ( -- ^n ) ;\nLRD-MD LRD-MF\n"
   MADE-DEFERS
   s" a definer that calls one which calls a made word defers a later missing type"
   T-LABEL
   MADE-HEAD  BODY$ S\" : LRD-MU ( -- ) LRD-MADE ;\n" FS:APPEND-FILE
   S\" : LRD-MD ( -- ) LRD-MU create 0 , does> ( -- ^n ) ;\nLRD-MD LRD-MF\n"
   MADE-DEFERS ;

\ A structure's body runs its words, and a definer's statement runs it, as a
\ top-level call does: its tokens and ticks resolve as top-level ones.
: TEST-RUN-TYPE-MARK ( -- )
   s" a definer that evaluates text defers a later missing type" T-LABEL
   BODY$ S\" package LRD-RT\n: LRD-RREG ( -- ) s\q NEWTYPE lrd-rt\q evaluate-closed ;\n"
   FS:WRITE-ALL
   BODY$ S\" : LRD-RD ( -- ) LRD-RREG create 0 , does> ( -- ^n ) ;\nLRD-RD LRD-RF\n"
   FS:APPEND-FILE
   BODY$ S\" : LRD-RW ( lrd-rt -- ) drop ;\n;package\n" FS:APPEND-FILE
   s" lrd-rt" ASSERT-QUALIFIED-DEFERS  ASSERT-OK
   s" an undefined word in a structure's body is rejected" T-LABEL
   BODY$ S\" package LRD-RS\nBEGIN-STRUCTURE LRD-RSZ LRD-RNOWORD\n" FS:WRITE-ALL
   BODY$ S\" CELL +FIELD LRD-RS.A END-STRUCTURE\n;package\n" FS:APPEND-FILE
   BODY$ CHECK-ALL-VERIFY-RUN
   ERR$ s" E-UNDEFINED" STR:COUNT-SUB 1 T=
   ERR$ s" LRD-RNOWORD" STR:CONTAINS? TTRUE
   RC @ 70 T=
   BODY$ RUN
   ERR$ s" E-UNDEFINED" STR:COUNT-SUB 1 T=
   s" LRD-RNOWORD" ASSERT-NAMED
   s" a structure's body defers a word a declared definer's run may make" T-LABEL
   BODY$ S\" package LRD-RG\n: LRD-RX ( -- ) parse-name EFFECT:EMPTY define-word\n"
   FS:WRITE-ALL
   BODY$ S\"    postpone ; ;\ngenerates: LRD-RX ( -- )\nLRD-RX LRD-RFOO\n" FS:APPEND-FILE
   BODY$ S\" BEGIN-STRUCTURE LRD-RSG LRD-RNOPE CELL +FIELD LRD-RSG.A END-STRUCTURE\n"
   FS:APPEND-FILE
   BODY$ S\" ;package\n" FS:APPEND-FILE
   BODY$ CHECK-ALL-VERIFY-RUN
   ERR$ s" from `LRD-RNOPE` on" STR:CONTAINS? TTRUE
   ERR$ s" E-UNDEFINED" STR:COUNT-SUB 0 T=
   RC @ 0 T=
   BODY$ RUN
   s" LRD-RNOPE" ASSERT-NAMED
   s" a tick of no word in a structure's body is rejected" T-LABEL
   BODY$ S\" BEGIN-STRUCTURE LRD-RST ' LRD-RNOTICK drop\n" FS:WRITE-ALL
   BODY$ S\" CELL +FIELD LRD-RST.A END-STRUCTURE\n" FS:APPEND-FILE
   BODY$ CHECK-ALL-VERIFY-RUN
   ERR$ s" E-UNDEFINED" STR:COUNT-SUB 1 T=
   ERR$ s" LRD-RNOTICK" STR:CONTAINS? TTRUE
   RC @ 70 T=
   BODY$ RUN
   ERR$ s" E-UNDEFINED" STR:COUNT-SUB 1 T=
   s" LRD-RNOTICK" ASSERT-NAMED ;

\ The record of keyword KW named at column COL of the one line SRC.
: KEYWORD-EXPECT ( str str n -- )
   {: kw:str src:str col:n :}
   SB-RESET
   s" error[E-UNDEFINED]: `" SB-APPEND  kw SB-APPEND
   s" ` is a keyword, not a word" SB-APPEND
   S\" \n --> " SB-APPEND  BODY$ SB-APPEND  s" :1:" SB-APPEND  col FMT:SB-INT
   S\" \n  |\n1 | " SB-APPEND  src SB-APPEND  S\" \n  |" SB-APPEND
   col 0 ?do 32 SB-APPEND-C loop
   kw STR:LEN 0 ?do 94 SB-APPEND-C loop
   S\"  not a word\n" SB-APPEND
   s"   = help: name a word defined with `:` … `;` that uses `" SB-APPEND
   kw SB-APPEND  S\" `\n\n" SB-APPEND ;

\ The load and tools/check.f give SRC, which names keyword KW at column COL
\ where a word is needed, KEYWORD-EXPECT's record.
: KEYWORD-REJECT ( str str n -- )
   {: kw:str src:str col:n :}
   BODY$ src FS:WRITE-ALL
   BODY$ RUN
   kw src col KEYWORD-EXPECT  70 ASSERT-REJECTED
   BODY$ CHECK-RUN
   kw src col KEYWORD-EXPECT  70 ASSERT-REJECTED ;

: TEST-KEYWORD-OPERAND ( -- )
   s" a top-level tick of if is told it is not a word" T-LABEL
   s" if" s" ' if drop" 3 KEYWORD-REJECT
   s" a postpone of if is told it is not a word" T-LABEL
   s" if" s" : X ( -- ) postpone if ;" 21 KEYWORD-REJECT
   s" a body tick of >r is told it is not a word" T-LABEL
   s" >r" s" : X ( -- ) ['] >r drop ;" 16 KEYWORD-REJECT ;

\ Under --load a top-level `evaluate` leaves the definitions after it no mark:
\ the checker rejects their undefined name (VERDICT-REJECTED), leaving none to
\ the run.
: TEST-EVALUATED-UNDEFINED ( -- )
   s" a name undefined after a top-level evaluate prints one E-UNDEFINED" T-LABEL
   BODY$ S\" package LRD-EVALUATED\ns\q \q evaluate\n: LRD-AFTER ( -- ) LRD-MADE ;\n;package\n"
   FS:WRITE-ALL
   BODY$ RUN
   SB-RESET
   S\" error[E-UNDEFINED]: cannot find word `LRD-MADE`\n --> " SB-APPEND
   BODY$ SB-APPEND
   S\" :3:20\n  |\n3 | : LRD-AFTER ( -- ) LRD-MADE ;\n" SB-APPEND
   S\"   |                    ^^^^^^^^ not found\n" SB-APPEND
   s"   = help: define `LRD-MADE` before this point," SB-APPEND
   S\"  or check its spelling\n\n" SB-APPEND
   70 ASSERT-REJECTED ;

: TEST-SHADOW ( -- )
   s" a bare word a global and a used package share is rejected" T-LABEL
   SHADOW$ RUN
   SB-RESET
   s" error[E-USING-SHADOW-GLOBAL]: `LRD-SHADOW` is both a global word" SB-APPEND
   S\"  and a public of used package `LRD-SH`\n --> " SB-APPEND  SHADOW$ SB-APPEND
   S\" :7:1\n  |\n7 | LRD-SHADOW\n  | ^^^^^^^^^^ ambiguous here\n" SB-APPEND
   S\"   = global: LRD-SHADOW\n  = package: LRD-SH:LRD-SHADOW\n" SB-APPEND
   s"   = help: write `LRD-SH:LRD-SHADOW` to call the package's word," SB-APPEND
   S\"  or rename one of the two: the global word has no qualified form\n\n"
   SB-APPEND
   70 ASSERT-REJECTED ;

\ A path no file name holds is rejected by the loader word, labelled with why.
: TEST-EMPTY-PATH ( -- )
   s" an empty path is rejected at its loader word" T-LABEL
   BODY$ s\" s\" \" included" FS:WRITE-ALL
   BODY$ RUN
   SB-RESET
   S\" error[E-PATH-RANGE]: `included` got an empty path\n --> " SB-APPEND
   BODY$ SB-APPEND  S\" :1:6\n  |\n1 | s\" \" included\n" SB-APPEND
   S\"   |      ^^^^^^^^ passes a path that is empty\n  = help: pass a path of 1 to " SB-APPEND
   PATH-CAP FMT:SB-INT  S\"  bytes\n\n" SB-APPEND
   70 ASSERT-REJECTED
   s" an empty path is rejected in one JSON line in JSON mode" T-LABEL
   BODY$ S\" true REJECTION:JSON!\ns\" \" included" FS:WRITE-ALL
   BODY$ RUN
   SB-RESET
   S\" {\"severity\":\"error\",\"code\":\"E-PATH-RANGE\"" SB-APPEND
   S\" ,\"message\":\"`included` got an empty path\",\"file\":\"" SB-APPEND
   BODY$ SB-APPEND
   S\" \",\"line\":2,\"column\":6,\"byte_start\":26,\"byte_end\":34" SB-APPEND
   S\" ,\"token\":\"included\",\"source_line\":\"s\\\" \\\" included\"" SB-APPEND
   S\" ,\"label\":\"passes a path that is empty\",\"help\":\"pass a path of 1 to " SB-APPEND
   PATH-CAP FMT:SB-INT  S\"  bytes\"}\n" SB-APPEND
   70 ASSERT-REJECTED ;

\ SRC as the body exits 85, its stderr opening with the line
\ SB holds and then its help: the record has no place.
: PATH-PASS-NOWHERE ( str -- ) {: src:str :}
   S\" \n  = help: " SB-APPEND
   BODY$ src FS:WRITE-ALL
   BODY$ RUN
   ERR$ SB$ STR:STARTS-WITH? TTRUE
   OUT-U @ 0 T=
   EXITED @ TTRUE
   RC @ EXIT-STATUS:UNCAUGHT T= ;

\ The record on stderr helps with a path of 1 to PATH-CAP bytes.
: HELP-MOST ( -- )
   SB-RESET  s" = help: pass a path of 1 to " SB-APPEND
   PATH-CAP FMT:SB-INT  S\"  bytes\n" SB-APPEND
   ERR$ SB$ STR:CONTAINS? TTRUE ;

4220 constant LONG-QS
create LONG LONG-QS 64 + allot
variable LONG-U

: LONG+ ( str -- )
   {: s:str :}
   s STR:DATA LONG LONG-U @ + s STR:LEN BYTE-COPY  s STR:LEN LONG-U +! ;

\ A missing path of 4223 bytes, which CANONICAL normalizes past the cap.
: LONG$ ( -- str )
   0 LONG-U !  S\" s\" /x/" LONG+
   LONG-QS 0 ?do [char] q LONG LONG-U @ + c!  1 LONG-U +! loop
   S\" \" SOURCE-ROOT:CANONICAL drop drop" LONG+
   LONG LONG-U @ >str ;

: TEST-PATH-PASS ( -- )
   s" CANON-OS's uncaught throw on an empty path prints its record" T-LABEL
   SB-RESET
   s" error[E-PATH-RANGE]: a path is empty" SB-APPEND
   S\" s\" \" SOURCE-ROOT:CANON-OS drop drop" PATH-PASS-NOWHERE
   HELP-MOST
   s" JOIN's uncaught throw on a negative root length prints its record" T-LABEL
   SB-RESET
   s" error[E-PATH-RANGE]: a path's length is -1, below 0" SB-APPEND
   S\" s\" r\" str> drop -1 >str s\" x\" SOURCE-ROOT:JOIN drop" PATH-PASS-NOWHERE
   HELP-MOST
   s" CANONICAL's uncaught throw on a long path prints its record" T-LABEL
   SB-RESET
   s" error[E-PATH-RANGE]: a path resolves to more than the " SB-APPEND
   PATH-CAP FMT:SB-INT  s"  bytes a path may have" SB-APPEND
   LONG$ PATH-PASS-NOWHERE ;

: TEST-IMM-INCLUDE ( -- )
   s" checked include rejects before executing its fragment" T-LABEL
   INC$ RUN
   s" E-UNMODELED-IMMEDIATE" ASSERT-NAMED
   1 44 s" include"
   S\" move `include` and its path out of the definition to top level, or load the file when the word runs with `s\" path\" included`"
   ASSERT-IMM-DIAG
   OUT$ s" LRD-FRAGMENT-EXECUTED" STR:CONTAINS? TFALSE ;

: TEST-IMM-REQUIRE ( -- )
   s" checked require rejects before executing its fragment" T-LABEL
   REQ$ RUN
   s" E-UNMODELED-IMMEDIATE" ASSERT-NAMED
   1 44 s" require"
   S\" move `require` and its path out of the definition to top level, or load the file when the word runs with `s\" path\" required`"
   ASSERT-IMM-DIAG
   OUT$ s" LRD-FRAGMENT-EXECUTED" STR:CONTAINS? TFALSE ;

: TEST-IMM-CHECK ( -- )
   s" check.f loads nothing for a body's include" T-LABEL
   MISS$ CHECK-RUN
   EXITED @ TTRUE
   RC @ 70 T=
   ERR$ s" E-UNMODELED-IMMEDIATE" STR:COUNT-SUB 1 T=
   ERR$ s" E-MISSING-SOURCE" STR:CONTAINS? TFALSE ;

: TEST-IMM-CALLER ( -- )
   s" an unmodeled immediate gets one canonical preflight diagnostic" T-LABEL
   CALLER$ RUN
   s" E-UNMODELED-IMMEDIATE" ASSERT-NAMED
   3 34 s" RAW-IMM"
   s" state the count with `parses: RAW-IMM n` after `RAW-IMM`"
   ASSERT-IMM-DIAG
   ERR$ GJA-PARSE dup GJA-OBJ {: root:SPAN:span<u8> :}
   \ Bytes count from the file's start, not the definition's: RAW-IMM is on line 3.
   root s" byte_start" 99 GJA-ASSERT-INT-FIELD
   root s" byte_end" 106 GJA-ASSERT-INT-FIELD ;

: TEST-IMM-REBOUND ( -- )
   s" an unmodeled immediate's help follows the word it binds, not its spelling" T-LABEL
   REBOUND$ RUN
   s" E-UNMODELED-IMMEDIATE" ASSERT-NAMED
   4 20 s" include"
   s" state the count with `parses: include n` after `include`"
   ASSERT-IMM-DIAG ;

: TEST-IMM-TRUSTED ( -- )
   s" trusted body cannot bypass unmodeled immediate rejection" T-LABEL
   TRUSTED$ RUN
   s" E-UNMODELED-IMMEDIATE" ASSERT-NAMED
   1 106 s" LRD-TRUST-IMM"
   s" state the count with `parses: LRD-TRUST-IMM n` after `LRD-TRUST-IMM`"
   ASSERT-IMM-DIAG ;

\ A rejection at a token a definer evaluated, which no source holds, is one record at
\ the definition's `;`, where the check runs, with the token in a `word` note.
: TEST-UNSOURCED-RECORD ( -- )
   s" a rejection at an evaluated token is placed where the check runs" T-LABEL
   BODY$ S\" true REJECTION:JSON!\n: OPEN2 ( str -- ) EFFECT:EMPTY define-word s\" drop\" evaluate-closed ;\ns\" Q\" OPEN2 ( a comment ) ;\n" FS:WRITE-ALL
   BODY$ RUN
   s" E-INPUT-UNDERFLOW" ASSERT-NAMED
   ERR$ GJA-PARSE dup GJA-OBJ {: root:SPAN:span<u8> :}
   root s" token" GJA-REQ s" ;" GJA-ASSERT-STR
   root s" line" 3 GJA-ASSERT-INT-FIELD
   root s" column" 27 GJA-ASSERT-INT-FIELD
   root s" notes" GJA-REQ s" word" GJA-REQ s" drop" GJA-ASSERT-STR
   root GJA-RECORD-FORM ;

\ The checker refuses a TRUSTED: quotation's read of its definition's local, which
\ tier 0 cannot reach; T0 rejects an `is` that names no deferred word.
: TEST-UNCERTIFIED-MALFORMED ( -- )
   s" a trusted quotation reading its definition's local is rejected" T-LABEL
   BODY$ s" TRUSTED: LRD-QLOCAL ( n -- n ) {: a:n :} [: a ;] execute ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-BAD-LOCAL-SHAPE]: a TRUSTED: body's quotation cannot read its definition's local"
      s" :1:45" BODY-REJECT-AT
   ERR$ s" pass the local's value to the quotation on the stack" STR:CONTAINS? TTRUE
   s" a trusted quotation reading its definition's numeric local is rejected" T-LABEL
   BODY$ s" TRUSTED: LRD-QNUM ( n -- n ) {: 1:n :} [: 1 ;] execute ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-BAD-LOCAL-SHAPE]: a TRUSTED: body's quotation cannot read its definition's local"
      s" :1:43" BODY-REJECT-AT
   s" a trusted is with no target is rejected" T-LABEL
   BODY$ s" TRUSTED: LRD-NO-TARGET ( -- ) [: ;] is ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-T0-DEFER]: `is` names no deferred word" s" :1:37" BODY-REJECT-AT
   ERR$ s" E-UNDEFINED" STR:CONTAINS? TFALSE
   s" a trusted is naming no word is rejected" T-LABEL
   BODY$ s" TRUSTED: LRD-NO-DEFER ( -- ) [: ;] is LRD-NO-SUCH-DEFER ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-T0-DEFER]: cannot find deferred word `LRD-NO-SUCH-DEFER`"
      s" :1:39" BODY-REJECT-AT
   s" a trusted is naming a colon word is rejected" T-LABEL
   BODY$ s" : LRD-PLAIN ( -- ) ; TRUSTED: LRD-IS-PLAIN ( -- ) [: ;] is LRD-PLAIN ;" FS:WRITE-ALL
   BODY$ RUN
   s" error[E-T0-DEFER]: `LRD-PLAIN` is not a deferred word" s" :1:60"
      BODY-REJECT-AT ;

: TEST-PREFLIGHT-POSITIVES ( -- )
   s" top-level include remains live" T-LABEL
   TOP-INC$ RUN s" 74" ASSERT-OK-OUT
   s" top-level require remains live" T-LABEL
   TOP-REQ$ RUN s" 74" ASSERT-OK-OUT
   s" runtime included required and provided remain live" T-LABEL
   RUNTIME$ RUN s" 74" ASSERT-OK-OUT
   s" an immediate that reads and writes nothing remains live" T-LABEL
   MODELED$ RUN s" 73" ASSERT-OK-OUT ;

\ A rollback with a task live retires the records it drops and keeps the
\ cursors, so the rejection it recovers from is all the load prints.
: TEST-LIVE-ROLLBACK ( -- )
   s" a rejected declaration with a task live prints only its rejection" T-LABEL
   SB-RESET
   S\" require src/lib/task.f\nrequire src/lib/test/wait.f\n" SB-APPEND
   S\" TASK:MIN-STACK TASK:TASK LRD-WORKER\nvariable LRD-READY\n" SB-APPEND
   S\" : LRD-SPIN ( -- ) 1 LRD-READY atomic! begin TASK:PAUSE again ;\n" SB-APPEND
   s" : LRD-GO ( -- ) ['] LRD-SPIN LRD-WORKER TASK:ACTIVATE" SB-APPEND
   S\"   LRD-READY 1 LRD-WORKER TEST-WAIT:FOR-CELL ;\nLRD-GO\n" SB-APPEND
   S\" ENUM lrd-col green red green ;ENUM\n" SB-APPEND
   BODY$ SB$ FS:WRITE-ALL
   BODY$ RUN
   s" E-BAD-DECLARATION" ASSERT-NAMED
   ERR$ s" E-TASK-COMPILE" STR:CONTAINS? TFALSE ;

: MAIN ( -- )
   T-RESET
   SETUP
   TEST-STORE-SIGNALED
   TEST-UNDEF
   TEST-BODY
   TEST-PARAMETRIC
   TEST-BYTE-PTR-STORE
   TEST-BYTE-PTR-FETCH
   TEST-RAW-CELL-BINDS
   TEST-FAILING-PAIR-BINDS
   TEST-CONTROL-FLOW
   TEST-STORAGE
   TEST-MISSING-SIGNATURE
   TEST-CAST
   TEST-UNSAFE
   TEST-KEYWORD
   TEST-KEYWORD-CHAR
   TEST-KEYWORD-TICK
   TEST-LOCALS-END
   TEST-KEYWORD-CONSTANT
   TEST-CONSTANT-TYPE
   TEST-EXPORT-COUNT
   TEST-SEALED-PACKAGE
   TEST-SEALED-DEFINE
   TEST-SEALED-DUPLICATE
   TEST-EVALUATED-PLACE
   TEST-EVALUATED-SLICE
   TEST-OUTER-FILE-PLACE
   TEST-REPLAY-TASK
   TEST-WINDOW-KEPT
   TEST-COMPOSE-KEPT
   TEST-OPEN-AT-CLOSE
   TEST-LOAD-IN-DECLARATION
   TEST-BAD-SIGNATURE-LINE
   TEST-REQUIRE-CHAIN
   TEST-RESIDUE
   TEST-TARGET
   TEST-DEF-ONCE
   TEST-INFERRED-ROWS
   TEST-CAPTURE-RELEASE
   TEST-CAPTURE-SEALED
   TEST-RECURSE-HELP
   TEST-UNDEF-HOLDER
   TEST-UNDEF-HIDDEN
   TEST-BODY-ONLY
   TEST-TOP-LOCALS-END
   TEST-TRUSTED-TICK
   TEST-BODY-OPERAND
   TEST-TYPE-DEFERRED
   TEST-TYPE-MARK-SCOPE
   TEST-QUALIFIED-MARK
   TEST-MADE-TYPE-MARK
   TEST-RUN-TYPE-MARK
   TEST-KEYWORD-OPERAND
   TEST-EVALUATED-UNDEFINED
   TEST-SHADOW
   TEST-EMPTY-PATH
   TEST-PATH-PASS
   TEST-IMM-INCLUDE
   TEST-IMM-REQUIRE
   TEST-IMM-CHECK
   TEST-IMM-CALLER
   TEST-IMM-REBOUND
   TEST-IMM-TRUSTED
   TEST-UNSOURCED-RECORD
   TEST-BIG-LITERAL
   TEST-BIG-FLOAT
   TEST-CHAR-OPERAND
   TEST-TRUSTED-TOKENS
   TEST-REJECTED-STORED
   TEST-SECTION-CLASH
   TEST-KEEP-CALL
   TEST-CONSTRUCT-WIDE-AT
   TEST-DEAD-PARSE
   TEST-DEAD-PARSES
   TEST-DEAD-FORM
   HB-TARGET-ARM64? if
      TEST-UNCERTIFIED-MALFORMED
      TEST-T0-UNBOUND
      TEST-T0-RAW-SPLIT
      TEST-T0-RAW-STORE
   then
   TEST-PREFLIGHT-POSITIVES
   TEST-LIVE-ROLLBACK
   FS:CLEANUP-RUN
   T-REPORT
   s" load-reject-diag-test: ok" type cr ;

MAIN

;package
