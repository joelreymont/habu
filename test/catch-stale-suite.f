\ catch-stale-suite.f - the cells a caught throw leaves stale.
\     bin/hb --load test/catch-stale-suite.f
\

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/adt/option.f
require src/lib/adt/result.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/json/value.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require test/pcap-result.f
require src/lib/engine-candidate.f
require src/lib/time.f
require src/lib/reason.f

package CS-SHADOW
public
: 0= ( n -- bool ) drop true ;
: 0<> ( n -- bool ) drop false ;
;package

package CATCH-STALE-TEST

7311 constant E-CS-BOOM
public
DEFLINEAR CATCH-STALE-TEST:cslease
private
LINEAR: CS-UNLEASE ( CATCH-STALE-TEST:cslease -- n )
LINEAR: CS-LEASE ( n -- CATCH-STALE-TEST:cslease )
public

variable CS-TICK
variable CS-TICK2
defer CS-GEN ( -- a )
: CS-P-ID ( ^b -- ^b ) ;
16 BUFFER: CS-FIN
: WBOOM ( ^u8 -- ) drop E-CS-BOOM throw ;
: WMAYBE ( ^u8 -- ^u8 ) dup c@ 0= IF E-CS-BOOM throw THEN ;
: WMAYBEN ( n -- n ) dup 0= IF E-CS-BOOM throw THEN ;
: WBOOL ( n -- bool ) dup 0 < IF E-CS-BOOM throw THEN 1 > ;
: WKEEP ( ^u8 -- ^u8 ) dup c@ drop ;
: CLEANMAYBE ( -- ) CS-TICK @ 0= IF E-CS-BOOM throw THEN ;
: FINBODY ( ^u8 -- ^u8 ) drop CS-FIN ;
: FINW ( ^u8 -- ^u8 ) [: FINBODY ;] [: CLEANMAYBE ;] finally ;

: WMAYBE2 ( ^u8 -- ^u8 )
   dup c@ 0= IF E-CS-BOOM throw THEN
   dup c@ 65 = IF E-CS-BOOM throw THEN ;
: WPARTLY ( ^u8 -- ^u8 )
   dup c@ 0= IF E-CS-BOOM throw THEN
   dup c@ 65 = IF drop 5 E-CS-BOOM throw THEN ;
: WSWAPT ( n ^u8 -- n ^u8 ) swap E-CS-BOOM throw ;
: WSWAPN ( n n -- n n ) swap E-CS-BOOM throw ;
: WSWAPBACK ( n n -- n n ) swap swap E-CS-BOOM throw ;
: WREPLN ( n -- n ) drop 5 E-CS-BOOM throw ;
: WLOOPSWAP ( n n -- n n )
   begin CS-TICK @ 0= if E-CS-BOOM throw then swap again ;
: WLOOPBACK ( n n -- n n )
   begin CS-TICK @ 0= if E-CS-BOOM throw then swap swap again ;
: WLEAVESWAP ( n n -- n n ) 2 0 do swap CS-TICK @ IF leave THEN swap loop E-CS-BOOM throw ;
: WRUN ( ^u8 -- ^u8 ) [: WMAYBE ;] execute ;
: WRUNDUP ( ^u8 -- ^u8 ) [: dup drop WMAYBE ;] execute ;
: WRUNPARTLY ( ^u8 -- ^u8 ) [: WPARTLY ;] execute ;
: WFLIP ( n n -- n n ) swap ;
: WOTHER ( n -- n ) drop 5 ;
: WFLIPS ( n n -- n n ) WFLIP swap E-CS-BOOM throw ;
: WFLIPT ( n n -- n n ) WFLIP E-CS-BOOM throw ;
: WREPLCALL ( n -- n ) WOTHER E-CS-BOOM throw ;
: WPASS ( a -- a ) ;
: WPASS2 ( a a -- a ) drop ;
: WRUNPASS ( ^n -- ^n ) [: WPASS ;] execute dup @ 0= IF E-CS-BOOM throw THEN ;
: WRUNSAME ( ^n -- ^n ) [: CS-TICK WPASS2 ;] execute dup @ 0= IF E-CS-BOOM throw THEN ;
: WRUNREPL ( ^n -- ^n ) [: drop CS-TICK2 ;] execute dup @ 0= IF E-CS-BOOM throw THEN ;
: WMAYFLIPS ( n n -- n n ) CS-TICK @ 0= IF E-CS-BOOM throw THEN WFLIP swap ;
: WMAYFLIP ( n n -- n n ) CS-TICK @ 0= IF E-CS-BOOM throw THEN WFLIP ;
: WCATCHFLIPS ( n n -- n n ) ['] WMAYFLIPS catch drop E-CS-BOOM throw ;
: WCATCHFLIP ( n n -- n n ) ['] WMAYFLIP catch drop E-CS-BOOM throw ;
: WBIND ( ^u8 -- ^u8 ) {: p :} p drop E-CS-BOOM throw ;
: WRECUR ( n -- n ) dup 0 > if 1- [: RECURSE ;] execute 1+ then ;
: WRECUR-BOTH ( n -- n )
   dup 0 > if 1- dup 1 > if [: RECURSE ;] else [: RECURSE 0 * ;] then execute 1+ then ;
: WRECUR-NONE ( n -- n )
   dup 0 > if 1- dup 1 > if [: RECURSE ;] else [: ;] then execute 1+ then ;
: WRECUR-THROW ( n -- n )
   dup 0 > if 1- dup 1 > if [: RECURSE ;] else [: 5 throw ;] then execute 1+ then ;
\ Walked twice: its literal throws only by its recursive call, which its own
\ throw makes a throw.
: WRECUR-TWICE ( n -- n )
   dup 0< if E-CS-BOOM throw then
   dup 0 > if [: 1 - RECURSE ;] catch 2drop 0 then ;
\ Its catch goes on only by a throw, which its recursive call never makes.
: WRECUR-HANGS ( n -- n )
   dup 0 > if [: 1 - RECURSE begin again ;] catch 2drop 0 then ;
TYPED-VARIABLE CS-RENDER [ -- renders ]
: WKEEPACT ( n n [ n n -- ] -- n n [ n n -- ] )
   {: c s action :}
   c s action c s action execute ;
: WKEEPSWAP ( n n [ n n -- ] -- n n [ n n -- ] )
   {: c s action :}
   s c action c s action execute ;
: WKEEPTOP ( ^u8 n -- n n )
   {: a:^ n:n :} 5 n E-CS-BOOM throw ;
: WNUMBER-NEW ( -- n )
   CS-TICK @ 0= if E-CS-BOOM throw then
   31 ;
: WNUMBER ( n -- n )
   drop WNUMBER-NEW ;
: KEEPN ( n -- n ) ;                     \ its output keeps no catch proof
: KEEPO ( option<n> -- option<n> ) ;
: SETO ( option<n> -- option<n> )
   drop 4 OPTION:SOME CS-TICK @ 0= IF E-CS-BOOM throw THEN ;
: READO ( option<n> -- n ) MATCH option none OF 0 ENDOF some OF ENDOF ;MATCH ;

: OUTER-ZERO-QUOTE ( n -- n )
   drop
   [: 5 ['] WNUMBER catch dup 0= if drop 1+ else 2drop 0 then ;] execute
   E-CS-BOOM throw ;
: OUTER-PARTIAL-QUOTE ( ^u8 n -- ^u8 n )
   [: over drop ['] WNUMBER catch
      dup 0= if drop 1+ else 2drop 0 then ;] catch drop
   E-CS-BOOM throw ;
: INNER-LATER ( n n -- n n )
   [: WNUMBER ;] catch {: code:n :}
   code 0<> if drop code throw then
   swap 91 throw ;
: CODE-REPLACE ( n -- n )
   CS-TICK @ 0= if E-CS-BOOM throw then
   drop 0 ;
: SWAP-CODES ( a a -- a a ) swap ;
: ORDINARY-ZERO ( -- n ) 0 ;
: ANY-ZERO? ( n -- bool ) drop true ;
: CS-APPLY ( R [ R -- R ] -- R ) execute ;
: CS-SAME-ROW ( [ R -- R ] -- [ R -- R ] ) ;
: CS-SOME-ROW ( [ R -- S ] -- [ R -- S ] ) ;
: WRUN-OPEN ( ^n -- ^n )
   [: drop 5 CS-TICK @ 0= if E-CS-BOOM throw then drop CS-TICK ;] [: CS-APPLY ;] execute ;
: WRUN-TICKED ( ^n -- ^n )
   [: drop 5 CS-TICK @ 0= if E-CS-BOOM throw then drop CS-TICK ;] ['] CS-APPLY execute ;
: WRUN-KEEP ( ^n -- ^n ) [: CS-TICK @ 0= if E-CS-BOOM throw then ;] [: CS-APPLY ;] execute ;
: WRUN-KEEP-TICKED ( ^n -- ^n ) [: CS-TICK @ 0= if E-CS-BOOM throw then ;] ['] CS-APPLY execute ;
: WRUN-SAME ( ^n -- ^n ) [: CS-TICK @ 0= if E-CS-BOOM throw then ;] CS-SAME-ROW execute ;

: CS-CODE< ( str -- )
   REJECTION:CAPTURE  true REJECTION:JSON!
   CHECK-CANDIDATE! 0 T= ;
: CS-CODE? ( str -- )
   REJECTION:BUFFER$ swap STR:CONTAINS? TTRUE ;
: CS-CODE-END ( -- ) false REJECTION:JSON! REJECTION:BUFFER-OFF ;
\ A body's stale read is the catch's, never the interpret row's unknown cell,
\ so its help keeps the value in a local before the catch.
: CS-STALE? ( -- )
   s\" \"code\":\"E-STALE-READ\"" CS-CODE?
   s\" \"help\":\"bind the value to a local before the `catch`" CS-CODE? ;
: CS-CARRIED? ( -- )
   s\" \"message\":\"the loop body leaves a carried cell different from the one it entered with\"" CS-CODE? ;

\ R1: the throw path swapped the two cells and `catch` put back only the depth.
: CS-SECTION-REPRODUCERS ( -- )
   s" reproducers" T-LABEL
   s" R1 ( n ^u8 -- n ^u8 n ) [: swap -99 throw ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END ;

\ `catch` restores the depth of both stacks, never their contents: a window cell
\ keeps its type only when every throw path of the body left it in place. Any
\ other is `stale<t>`: it may be moved, dropped or bound to an untyped local,
\ and a read is E-STALE-READ, named on the token that reads it, not on the
\ binding.
: CS-SECTION-READS ( -- )
   s" a stale cell is rejected where it is read" T-LABEL
   s" R3 ( ^u8 -- n ) [: WBOOM ;] catch {: v code:n :} v c@" CS-CODE<
   CS-STALE?  s\" \"token\":\"c@\"" CS-CODE?  CS-CODE-END
   \ arithmetic on the stale cell is named E-STALE-READ on that token, not a ptr
   \ u8 / n mismatch
   s" R4 ( ^u8 -- n ) [: WBOOM ;] catch {: v code:n :} v 1 +" CS-CODE<
   CS-STALE?  s\" \"token\":\"+\"" CS-CODE?  CS-CODE-END
   \ a typed local is itself the read
   s" R5 ( ^u8 -- n ) [: WBOOM ;] catch {: v:n code:n :} code" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ `0=` and `0<>` take any one cell and still read it
   s" R6 ( n -- bool ) {: k:n :} [: k WBOOL ;] catch {: rc:n :} 0=" CS-CODE<
   CS-STALE?  s\" \"token\":\"0=\"" CS-CODE?  CS-CODE-END
   s" R6NE ( n -- bool ) {: k:n :} [: k WBOOL ;] catch {: rc:n :} 0<>" CS-CODE<
   CS-STALE?  s\" \"token\":\"0<>\"" CS-CODE?  CS-CODE-END
   s" R7 ( n -- bool ) {: k:n :} [: k WBOOL ;] catch {: rc:n :} rc 0<> if rc throw then 0="
      CHECK-QUIET-CANDIDATE! -1 T= ;

: CS-NP? ( -- )
   s\" \"code\":\"E-NONPARAMETRIC-EFFECT\"" CS-CODE? ;

\ A declared row a catch left stale is read only on the success arm of its code.
: CS-CATCH-FIX? ( -- )
   s" declare row `R` as the row the body leaves and read it only where the code is 0: after `code 0<> if code throw then`"
   CS-CODE? ;

TYPED-VARIABLE FL bool

\ A zero branch proves only the matching catch completed normally. Equal
\ numbers, another catch, and a predicate with the same effect cannot stand in
\ for its code. The reader overwrites its input on both real paths.
: CS-SECTION-PROOF ( -- )
   s" a read where the code is proven 0" T-LABEL
   s" P1 ( n n -- n ) [: WNUMBER ;] catch {: a ca:n :} [: WNUMBER ;] catch {: b cb:n :} cb 0= if a 1+ else 0 then" CS-CODE<
   CS-STALE? CS-CODE-END
   s" P2 ( n -- n ) [: WNUMBER ;] catch {: v code:n :} 0 0= if v 1+ else 0 then" CS-CODE<
   CS-STALE? CS-CODE-END
   s" P3 ( n -- n ) [: WNUMBER ;] catch {: v code:n :} ORDINARY-ZERO 0= if v 1+ else 0 then" CS-CODE<
   CS-STALE? CS-CODE-END
   s" P4 ( n -- n ) [: WNUMBER ;] catch {: code:n :} code 0<> if 1+ else drop 0 then" CS-CODE<
   CS-STALE? CS-CODE-END
   s" P5 ( option<cspt> -- n ) [: CS-BUNDLE-THROW ;] catch {: code:n :} code 0<> if CS-READ-BUNDLE else drop 0 then" CS-CODE<
   CS-STALE? CS-CODE-END
   s" P6 ( n -- n ) [: WNUMBER ;] catch {: old code:n :} [: ;] catch {: later:n :} later 0= if old 1+ else 0 then" CS-CODE<
   CS-STALE? CS-CODE-END
   s" P7 ( n -- n ) [: WNUMBER ;] catch {: code:n :} code 0= if 1+ else then 1+" CS-CODE<
   CS-STALE? CS-CODE-END
   s" P8 ( n -- n ) [: WNUMBER ;] catch {: v code:n :} 1 1 = if code else 0 then 0= if v 1+ else 0 then" CS-CODE<
   CS-STALE? CS-CODE-END
   s" P9 ( n -- n ) [: WNUMBER ;] catch {: v code:n :} code ANY-ZERO? if v 1+ else 0 then" CS-CODE<
   CS-STALE? CS-CODE-END
   s" P10 ( n -- n ) [: WNUMBER ;] catch {: v code:n :} code CS-SHADOW:0= if v 1+ else 0 then" CS-CODE<
   CS-STALE? CS-CODE-END
   s" P11 ( n -- n ) [: WNUMBER ;] catch {: v code:n :} code CS-SHADOW:0<> if 0 else v 1+ then" CS-CODE<
   CS-STALE? CS-CODE-END
   \ Iteration one may skip the read on failure. Iteration two must not treat the
   \ loop-carried ordinary zero as the original status, even after it was
   \ checked on the first pass. The changed back-edge proof is E-LOOP-CARRIED.
   s" P12 ( n -- ) [: WNUMBER ;] catch swap {: v :} 2 0 do dup 0= if v 1+ drop then drop 0 loop drop" CS-CODE<
   s\" \"code\":\"E-LOOP-CARRIED\"" CS-CODE? CS-CODE-END
   \ A loop entered under the status guard may carry the caught cell through a
   \ word that drops its normal proof, read in the body or not.
   s" A4 ( option<n> -- n ) [: SETO ;] catch {: code:n :} code 0= IF 3 BEGIN dup 0 > WHILE 1- swap KEEPO swap REPEAT drop READO ELSE drop 0 THEN"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" N4 ( n -- n ) [: WNUMBER ;] catch {: code:n :} code 0= IF 3 BEGIN dup 0 > WHILE 1- swap KEEPN swap REPEAT drop 1+ ELSE drop 0 THEN"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" N4D ( n -- n ) [: WNUMBER ;] catch {: code:n :} code 0= IF 3 0 DO KEEPN LOOP 1+ ELSE drop 0 THEN"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" U1 ( option<n> -- n ) [: SETO ;] catch {: code:n :} code 0= IF 3 BEGIN dup 0 > WHILE 1- swap {: o :} o READO drop o KEEPO swap REPEAT drop READO ELSE drop 0 THEN"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ A loop entered without the guard may not drop the proof: the join hands the
   \ entry's slot another catch's stale cell, which c1's guard would read as typed.
   s" P22 ( option<n> -- n ) [: SETO ;] catch {: c1:n :} 3 BEGIN dup 0 > WHILE 1- swap OPTION:NONE [: SETO ;] catch drop CS-TICK @ 0= IF swap THEN nip swap REPEAT drop c1 0= IF READO ELSE drop 0 THEN" CS-CODE<
   s\" \"token\":\"REPEAT\"" CS-CODE?  CS-CARRIED?  CS-CODE-END
   \ The same at a LEAVE edge: the swap's join leaves c1's slot c2's stale cell.
   s" P23 ( option<n> option<n> -- n ) swap [: SETO ;] catch {: c1:n :} swap [: SETO ;] catch {: c2:n :} 3 0 DO CS-TICK @ 0<> IF swap THEN LEAVE LOOP drop c1 0= IF READO ELSE drop 0 THEN" CS-CODE<
   s\" \"token\":\"LEAVE\"" CS-CODE?  CS-CARRIED?  CS-CODE-END
   \ Success of the inner catch does not retroactively preserve the original
   \ input on a later throw through the enclosing catch.
   s" P13 ( n n -- n ) [: INNER-LATER ;] catch {: outer:n :} drop 1+" CS-CODE<
   CS-STALE? CS-CODE-END
   \ B's failure can preserve A's code, while B's success replaces it with an
   \ ordinary zero. A zero B code cannot certify the old A result.
   s" P14 ( n -- n ) [: WNUMBER ;] catch swap {: old :} [: CODE-REPLACE ;] catch {: later:n :} later 0= if 0= if old 1+ else 0 then else drop 0 then" CS-CODE<
   CS-STALE? CS-CODE-END
   \ A declared polymorphic effect cannot identify which equal-typed status it returned.
   s" P15 ( n n -- n ) [: WNUMBER ;] catch {: a ca:n :} [: WNUMBER ;] catch {: b cb:n :} ca cb SWAP-CODES drop 0= if a 1+ else 0 then" CS-CODE<
   CS-STALE? CS-CODE-END
   \ Facts established in one CASE or MATCH sibling must not authorize another.
   s" P16 ( n -- n ) [: WNUMBER ;] catch {: v code:n :} 0 case 0 of code 0= if v 1+ else 0 then endof 1 of v 1+ endof 0 swap endcase" CS-CODE<
   CS-STALE? CS-CODE-END
   s" P17 ( option<cspt> n -- n ) [: WNUMBER ;] catch {: v code:n :} MATCH option none OF code 0= if v 1+ else 0 then ENDOF some OF drop v 1+ ENDOF ;MATCH" CS-CODE<
   CS-STALE? CS-CODE-END
   s" Y ( n -- n ) [: drop 8 dup 0 > if 5 throw then ;] catch 0= if FL @ if then else 0 case 0 of 1+ endof nip 7 swap endcase then" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ An outer proof survives a neutral loop; an inner proof is spent per turn.
   s" P18 ( n -- n ) [: WNUMBER ;] catch {: v code:n :} code 0= if 2 0 do v 1+ drop loop v 1+ else 0 then"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" P19 ( n -- n ) 2 0 do 0 [: WNUMBER ;] catch {: v code:n :} code 0= if v 1+ drop then loop"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ A zero-input quotation still exports a result derived from an internal
   \ guarded catch. Losing that result's lineage would forge an intact outer n.
   s" P20 ( n -- n ) ['] OUTER-ZERO-QUOTE catch drop 1+" CS-CODE<
   CS-STALE? CS-CODE-END
   \ A local bound under the guard reads as its success type in a quotation; one
   \ bound off it keeps its proof for joins, loop edges and the quotation's tests.
   s" S6Q ( n -- n ) [: WNUMBER ;] catch {: code:n :} code 0<> if code throw then {: v:n :} [: v 1+ ;] execute"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" Q4 ( n -- n ) [: WNUMBER ;] catch {: v code:n :} [: code 0<> if code throw then v 1+ ;] execute"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" J1 ( n -- n ) [: WNUMBER ;] catch {: c:n :} c 0= if {: v:n :} v else then drop 0"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" L4 ( n -- n n ) [: WNUMBER ;] catch {: code:n :} code 0<> if code throw then dup {: a:n :} a 3 0 do drop dup loop"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" V1 ( n -- n ) [: WNUMBER ;] catch {: v:y code:n :} code 0= if v 1+ else code then"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" U1 ( n -- n ) [: WNUMBER ;] catch {: code:n :} code 0<> if code throw then {: v :} [: v 1+ ;] execute"
      CHECK-QUIET-CANDIDATE! -1 T= ;

: CS-SECTION-PROOF-PRECISION ( -- )
   \ Two tests of one status mint equivalent facts on sibling paths. Their
   \ join must keep the successful branch's value proof.
   s" two equivalent status tests retain proof" T-LABEL
   s" PP1 ( n bool -- n ) swap [: WNUMBER ;] catch {: v code:n :} if code 0= else code 0= then if v 1+ else 0 then"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ The quotation only replaces its numeric output; the pointer below it
   \ remains intact when the enclosing word throws.
   s" normal output loss stays with its occurrence" T-LABEL
   s" PP2 ( ^u8 n -- n ) ['] OUTER-PARTIAL-QUOTE catch {: code:n :} drop c@"
      CHECK-QUIET-CANDIDATE! -1 T= ;

4096 constant CS-CHILD-CAP
create CS-CHILD-OUT CS-CHILD-CAP allot
create CS-CHILD-ERR CS-CHILD-CAP allot
: CS-ENV! ( -- )
   PROC-ENV-RESET
   s" HABU_UNDER_TEST" ENGINE-CANDIDATE:PATH$ PROC-ENV+
   PROC-ENV-INHERIT-MISSING ;

\ Definition control summaries survive a --repl build. The built hb runs the
\ guarded source as its MAIN, then loads fresh unsafe source, so stale and
\ zero-test semantics must still be enforced.
create CS-IMAGE-ROOT-BUF PATH-CAP allot
create CS-IMAGE-PATH-BUF PATH-CAP allot
variable CS-IMAGE-ROOT-U
variable CS-IMAGE-PATH-U
variable CS-CHILD-OUT-U
variable CS-CHILD-ERR-U

: CS-IMAGE-ROOT$ ( -- str ) CS-IMAGE-ROOT-BUF CS-IMAGE-ROOT-U @ >str ;
: CS-IMAGE$ ( -- str ) CS-IMAGE-PATH-BUF CS-IMAGE-PATH-U @ >str ;

: CS-IMAGE-PREPARE ( -- )
   s" habu-catch-success" FS:MKTEMP-DIR {: path:str :}
   path STR:DATA CS-IMAGE-ROOT-BUF path STR:LEN BYTE-COPY
   path STR:LEN CS-IMAGE-ROOT-U !
   CS-IMAGE-ROOT$ FS:CLEANUP-TREE+
   CS-IMAGE-ROOT$ s" built-hb" CS-IMAGE-PATH-BUF FS:JOIN-PATH
   CS-IMAGE-PATH-U ! ;

: CS-IMAGE-RC ( result<pcap:captured,pcap:failed> -- n )
   PCAP-RESULT:>N >r CS-CHILD-ERR-U ! CS-CHILD-OUT-U ! r> ;

: CS-IMAGE-BUILD ( -- )
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+  s" tools/hb-build.f" PROC-ARGV+
   s" --" PROC-ARGV+  s" --repl" PROC-ARGV+
   s" test/catch-success-image-subject.f" PROC-ARGV+
   s" -o" PROC-ARGV+  CS-IMAGE$ PROC-ARGV+
   CS-ENV!
   ENGINE-CANDIDATE:PATH$
   s" "
   CS-CHILD-OUT CS-CHILD-CAP >LEN CS-CHILD-ERR CS-CHILD-CAP >LEN
   TIME:FOREVER RUN-ARGV-ENV-STDIN-CAPTURE CS-IMAGE-RC 0 T=
   CS-IMAGE$ FS:EXECUTABLE? TTRUE ;

: CS-IMAGE-RUN ( -- )
   PROC-ARGV-RESET
   CS-ENV!
   CS-IMAGE$
   S\" s\" test/catch-success-image-consumer.f\" included\n"
   CS-CHILD-OUT CS-CHILD-CAP >LEN CS-CHILD-ERR CS-CHILD-CAP >LEN
   TIME:FOREVER RUN-ARGV-ENV-STDIN-CAPTURE CS-IMAGE-RC 0 T=
   CS-CHILD-OUT CS-CHILD-OUT-U @ >str s" catch-image: ok" STR:CONTAINS? TTRUE
   CS-CHILD-OUT CS-CHILD-OUT-U @ >str s" catch-image-fresh: ok" STR:CONTAINS? TTRUE ;

: CS-SAVED-REJECTION ( str str -- )
   {: src:str want:str :}
   PROC-ARGV-RESET
   CS-ENV!
   CS-IMAGE$ src
   CS-CHILD-OUT CS-CHILD-CAP >LEN CS-CHILD-ERR CS-CHILD-CAP >LEN
   TIME:FOREVER RUN-ARGV-ENV-STDIN-CAPTURE CS-IMAGE-RC 70 T=
   CS-CHILD-OUT CS-CHILD-OUT-U @ >str s" catch-image-load: began" STR:CONTAINS? TTRUE
   CS-CHILD-ERR CS-CHILD-ERR-U @ >str s" error[E-STALE-READ]: stale cell" STR:CONTAINS? TTRUE
   CS-CHILD-ERR CS-CHILD-ERR-U @ >str want STR:CONTAINS? TTRUE ;

: CS-IMAGE-BODY ( -- )
   CS-IMAGE-BUILD
   CS-IMAGE-RUN
   S\" s\" catch-image-load: began\" type cr\ns\" test/catch-success-override.f\" included\n"
      s" catch-success-override.f:11:24" CS-SAVED-REJECTION ;

: CS-SECTION-IMAGE ( -- )
   s" a built hb executes a guarded catch and still rejects forged proof" T-LABEL
   FS:CLEANUP-RESET
   CS-IMAGE-PREPARE
   [: CS-IMAGE-BODY ;] catch {: code:n :}
   FS:CLEANUP-RUN
   code 0<> if code throw then ;

\ A callee that throws counts as overwriting every input it declared unless its
\ own body proved otherwise: the checker records, per definition, which declared
\ inputs every throw path left in place, and a call takes the edge with those
\ cells kept. WMAYBE only reads its input, so R6 certifies.
: CS-SECTION-EDGES ( -- )
   s" throw edges" T-LABEL
   s" R6 ( ^u8 -- ^u8 n ) [: WMAYBE ;] catch" CHECK-QUIET-CANDIDATE! -1 T=
   \ a `finally` cleanup that throws is a throw edge of the word that runs it
   s" R7 ( ^u8 -- ^u8 n ) [: FINW ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ a join: the loop needs the cell's type on the back edge, and WMAYBE's
   \ evidence is what carries it there (with WBOOM in its place this is rejected,
   \ and no refinement ever un-stales a cell)
   s" R8 ( ^u8 -- ^u8 ) begin [: WMAYBE ;] catch 0= until" CHECK-QUIET-CANDIDATE! -1 T=
   s" R8B ( ^u8 -- ^u8 ) begin [: WBOOM CS-BUF ;] catch 0= until" CS-CODE<
   CS-CODE-END
   \ a value of the same type in the cell's place is not the cell's own ...
   s" R9 ( n -- n n ) [: drop 5 -99 throw ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ ... nor is the other input once `+` has made both one type
   s" R10 ( n n -- n n n ) [: 2dup + drop swap -99 throw ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" R11 ( n n -- n n n ) [: begin CS-TICK @ 0= if -99 throw then swap again ;] catch" CS-CODE< CS-STALE? CS-CODE-END
   s" R12 ( n n -- n n n ) [: [: swap ;] CS-APPLY -99 throw ;] catch" CS-CODE< CS-STALE? CS-CODE-END
   \ a literal's recursive call, run in place or from a local
   s" R13 ( n -- ) 0= if E-CS-BOOM throw then 5 [: drop 0 RECURSE CS-TICK ;] catch drop @ drop"
      CS-CODE< CS-STALE? CS-CODE-END
   s" R14 ( n -- ) 0= if E-CS-BOOM throw then [: 0 RECURSE ;] {: q :} 5 [: drop q execute CS-TICK ;] catch drop @ drop"
      CS-CODE< CS-STALE? CS-CODE-END
   s" R15 ( n -- ) 0 > if 5 [: drop 0 RECURSE CS-TICK ;] catch 2drop then"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ a word that throws only by its own recursive call may still overflow in it,
   \ its input replaced
   s" R16 ( -- n ) 3 ['] WRECUR catch drop" CS-CODE< CS-STALE? CS-CODE-END
   s" V ( n -- n ) {: x:n :} x 0 > IF x [: 1 - RECURSE ;] catch drop ELSE x THEN"
      CS-CODE< CS-STALE? CS-CODE-END
   \ ... as the word that throws too leaves it
   s" W ( n -- n ) {: x:n :} x 0 > IF x [: 1 - RECURSE ;] catch drop x 0< IF 5 throw THEN ELSE x THEN"
      CS-CODE< CS-STALE? CS-CODE-END
   \ a word that never throws is rejected for its own fault, not a stale read
   s" WOWN ( n -- [ -- ] ) dup 0= if drop CS-RENDER @ else 1- [: RECURSE ;] catch 0<> if drop [: ;] then then"
      CS-CODE< s\" \"code\":\"E-MISMATCH\"" CS-CODE? CS-CODE-END
   3 WRECUR-TWICE 0 T= ;

\ The evidence is per declared input, folded with AND over every throw path of
\ the callee's body and measured as a quotation's is: the cell at that position
\ is still the value the body was given there. A cell the body bound to a local,
\ swapped or replaced is not, whatever its type, and one arm that overwrites
\ clears the bit for every path.
: CS-SECTION-CALLEES ( -- )
   s" callees" T-LABEL
   \ both throw paths leave the input where it was
   s" C1 ( ^u8 -- ^u8 n ) [: WMAYBE2 ;] catch" CHECK-QUIET-CANDIDATE! -1 T=
   \ one of the two overwrote it
   s" C2 ( ^u8 -- ^u8 n ) [: WPARTLY ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ R1's body as a callee: the throw path swapped the two cells
   s" C3 ( n ^u8 -- n ^u8 n ) [: WSWAPT ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ the same with two inputs of one type
   s" C8 ( n n -- n n n ) [: WSWAPN ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ a number in place of the number given
   s" C9 ( n -- n n ) [: WREPLN ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ the second swap put both inputs back, but between them each place held the
   \ other cell, which compiled code may write there at any later step
   s" C10 ( n n -- n n n ) [: WSWAPBACK ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ the pass after the first throws over the inputs swapped
   s" C11 ( n n -- n n n ) [: WLOOPSWAP ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" C12 ( n n -- n n n ) [: WLOOPBACK ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ a called word's outputs are the inputs its body returns
   s" C13 ( n n -- n n n ) [: WFLIPS ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" C14 ( n n -- n n n ) [: WFLIPT ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" C15 ( n -- n n ) [: WREPLCALL ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ a local holds the input it was bound from: pushed back in its place, it
   \ is that input; pushed back in another's place, the cell is replaced
   s" C16 ( n n [ n n -- ] -- n n [ n n -- ] n ) [: WKEEPACT ;] catch"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" C17 ( n n [ n n -- ] -- n n [ n n -- ] n ) [: WKEEPSWAP ;] catch"
      CS-CODE<
   CS-STALE?  CS-CODE-END
   s" C18 ( n n -- n n n ) [: WLEAVESWAP ;] catch" CS-CODE< CS-STALE? CS-CODE-END
   \ a quotation run by `execute` keeps on its throw paths what its body keeps
   s" C19 ( ^u8 -- n ) [: WRUN ;] catch drop c@" CHECK-QUIET-CANDIDATE! -1 T=
   s" C20 ( ^u8 -- n ) [: WRUNDUP ;] catch drop c@" CHECK-QUIET-CANDIDATE! -1 T=
   s" C21 ( ^u8 -- n ) [: WRUNPARTLY ;] catch drop c@" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ the input was bound to a local: the cells the callee was given are spent
   s" C4 ( ^u8 -- ^u8 n ) [: WBIND ;] catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ per cell, not per word: WKEEPTOP keeps the top of its window and not the
   \ cell below it, so the `n` comes back typed ...
   s" C6 ( ^u8 n -- n ) [: WKEEPTOP ;] catch {: code:n :} nip"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ ... and reading the cell below it is E-STALE-READ on the token that reads
   s" C7 ( ^u8 n -- n ) [: WKEEPTOP ;] catch {: code:n :} drop c@" CS-CODE<
   CS-STALE?  s\" \"token\":\"c@\"" CS-CODE?  CS-CODE-END
   \ an input a literal's run passes on is still the input after the run ...
   s" C22 ( -- n ) CS-TICK [: WRUNPASS ;] catch drop @" CHECK-QUIET-CANDIDATE! -1 T=
   s" C23 ( -- n ) CS-TICK [: WRUNSAME ;] catch drop @" CHECK-QUIET-CANDIDATE! -1 T=
   \ ... and one the run replaces is not
   s" C24 ( -- n ) CS-TICK [: WRUNREPL ;] catch drop @" CS-CODE<
   CS-STALE?  CS-CODE-END ;

: CS-SECTION-ADMITS ( -- )
   s" admitted bodies" T-LABEL
   \ window 0: a body that takes nothing has nothing to lose
   s" A1 ( -- n ) [: -99 throw ;] catch" CHECK-QUIET-CANDIDATE! -1 T=
   s" A2 ( -- n ) [: 1 2 3 throw ;] catch" CHECK-QUIET-CANDIDATE! -1 T=
   s" A3 ( -- n ) [: 1 throw ;] catch" CHECK-QUIET-CANDIDATE! -1 T=
   \ the throw path left the window cell exactly where it was
   s" A4 ( ^u8 -- ^u8 n ) [: dup c@ drop -99 throw ;] catch" CHECK-QUIET-CANDIDATE! -1 T=
   \ a body that faults with its cell in place stales nothing
   s" A5 ( ^u8 -- ^u8 n ) [: WKEEP ;] catch" CHECK-QUIET-CANDIDATE! -1 T=
   \ a stale cell may be bound to an untyped local and never read
   s" A6 ( ^u8 -- ) [: WBOOM ;] catch {: v code:n :}" CHECK-QUIET-CANDIDATE! -1 T=
   \ and it may be moved and dropped
   s" A7 ( ^u8 ^u8 -- ) [: WBOOM ;] catch drop swap 2drop" CHECK-QUIET-CANDIDATE! -1 T= ;

\ A multicell bundle is one stale value: `catch` wraps each of a layout value's
\ W hidden cells, and every question that finds the group sees through the
\ wrapper, so an `option<cspt>` window comes back as one `stale<option<cspt>>`
\ that one `drop` removes and one `nip` moves; every typed use (word input,
\ typed local, MATCH) is E-STALE-READ.
STRUCTURE cspt
   FIELD x n
   FIELD y n
;STRUCTURE

: CS-PT ( -- cspt ) 17 25 CATCH--STALE--TEST-CSPT:MAKE ;
: CS-SOME ( -- option<cspt> ) CS-PT OPTION:SOME ;
: CS-BUNDLE-THROW ( option<cspt> -- option<cspt> )
   drop CS-SOME E-CS-BOOM throw ;
: CS-BUNDLE-MAYBE ( option<cspt> -- option<cspt> )
   drop CS-SOME CS-TICK @ 0= IF E-CS-BOOM throw THEN ;
: CS-READ-BUNDLE ( option<cspt> -- n )               \ a declared logical input: a read
   MATCH option
      none OF 0 ENDOF
      some OF CATCH--STALE--TEST-CSPT:UNMAKE + ENDOF
   ;MATCH ;
: CS-BUNDLE-RT ( cspt option<cspt> -- n )
   [: CS-BUNDLE-THROW ;] catch {: rc:n :}
   drop drop rc ;
: CS-BUNDLE-GUARD ( option<cspt> -- n )
   [: CS-BUNDLE-MAYBE ;] catch {: o code:n :}
   code 0= IF o CS-READ-BUNDLE ELSE 0 THEN ;
: CS-NUM-THROW ( option<n> -- option<n> )
   drop 4 OPTION:SOME E-CS-BOOM throw ;
: CS-PT-ZERO ( cspt ^n n -- cspt ^n n ) dup 0= IF E-CS-BOOM throw THEN ;
: CS-PT-ID ( cspt n ^n -- cspt n ^n ) ;
: CS-MAYP ( ^n -- ^n ) dup @ 0= IF E-CS-BOOM throw THEN ;
: CS-OPT-MAYP ( option<a> ^n -- option<a> ^n ) CS-MAYP ;
\ An option a generic constructor built inline: the call learns the width
\ (`a` := n gives two cells), so the stale group is two cells one drop removes.
: CS-INLINE-RT ( -- n )
   depth {: d:n :}
   5 OPTION:SOME [: CS-NUM-THROW ;] catch drop drop
   depth d - ;
\ A body that replaces an option of open width and the address above it.
: CS-OPEN-RESHAPE ( option<a> ^n -- )
   [: CS-TICK @ 0= if E-CS-BOOM throw then drop drop 0 CS-TICK ;] catch drop drop drop ;
: CS-OPEN-RESHAPE-RT ( -- n )
   depth {: d:n :}
   5 OPTION:SOME CS-TICK2 CS-OPEN-RESHAPE
   depth d - ;

: CS-SECTION-BUNDLES ( -- )
   s" bundles" T-LABEL
   \ the stale bundle is dropped by one drop, the cspt below it by the other
   s" B1 ( cspt option<cspt> -- ) [: CS-BUNDLE-THROW ;] catch {: rc:n :} drop drop"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ passing it to a word that declares the logical type reads it, and the
   \ diagnostic names the value, not a hidden field
   s" B2 ( option<cspt> -- n ) [: CS-BUNDLE-THROW ;] catch {: rc:n :} CS-READ-BUNDLE" CS-CODE<
   CS-STALE?  s" stale<option<cspt>>" CS-CODE?  CS-CODE-END
   \ a typed local is the same read
   s" B3 ( option<cspt> -- ) [: CS-BUNDLE-THROW ;] catch {: o:option<cspt> rc:n :}" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ and so is a MATCH on the bundle
   s" B4 ( option<cspt> -- n ) [: CS-BUNDLE-THROW ;] catch {: rc:n :} MATCH option none OF 0 ENDOF some OF CATCH--STALE--TEST-CSPT:UNMAKE + ENDOF ;MATCH"
      CS-CODE<  CS-STALE?  CS-CODE-END
   \ an untyped local holds the whole bundle and gives it back stale in every
   \ cell: it still drops in one, and it still cannot be read
   s" B5 ( option<cspt> -- ) [: CS-BUNDLE-THROW ;] catch {: o rc:n :} o drop"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" B6 ( option<cspt> -- n ) [: CS-BUNDLE-THROW ;] catch {: o rc:n :} o CS-READ-BUNDLE" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ transport moves the group whole: `nip` takes the scalar out from under it
   s" B7 ( n option<cspt> -- ) [: CS-BUNDLE-THROW ;] catch {: rc:n :} nip drop"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ The entire captured group gets the normal view under its own status guard.
   s" B8 ( option<cspt> -- n ) [: CS-BUNDLE-MAYBE ;] catch {: o code:n :} code 0= if o CS-READ-BUNDLE else 0 then"
      CHECK-QUIET-CANDIDATE! -1 T=
   1 CS-TICK ! CS-SOME CS-BUNDLE-GUARD 42 T=
   0 CS-TICK ! CS-SOME CS-BUNDLE-GUARD 0 T=
   \ B1's shape, run: the drops agree with the checker on the bundle's width
   CS-PT CS-SOME CS-BUNDLE-RT E-CS-BOOM T=
   \ an option a generic constructor built inline cannot be read
   s" B10 ( -- n ) 5 OPTION:SOME [: CS-NUM-THROW ;] catch drop MATCH option none OF 0 ENDOF some OF ENDOF ;MATCH"
      CS-CODE<  CS-STALE?  CS-CODE-END
   \ a bundle the inner run spreads over its cells: the address above it is stale
   s" B11 ( -- n ) 1 2 CATCH--STALE--TEST-CSPT:MAKE 0 CS-TICK [: rot rot rot swap [: CS-PT-ZERO ;] execute swap ;] catch drop @ >r drop drop r>"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ a call's outputs spread the bundle before a run or a call throws: the address is stale
   s" B12 ( -- n ) 1 2 CATCH--STALE--TEST-CSPT:MAKE 0 CS-TICK [: rot rot rot CS-PT-ID swap [: WMAYBEN ;] execute swap ;] catch drop @ >r drop drop r>"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" B13 ( -- n ) 1 2 CATCH--STALE--TEST-CSPT:MAKE 0 CS-TICK [: rot rot rot CS-PT-ID swap WMAYBEN swap ;] catch drop @ >r drop drop r>"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ a bundle seeded at open width sits below the address: the address is stale
   s" B14 ( -- n ) 1 2 CATCH--STALE--TEST-CSPT:MAKE CS-TICK [: >r drop 0 r> CS-MAYP >r drop 3 4 CATCH--STALE--TEST-CSPT:MAKE r> ;] catch drop @ >r drop r>"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ the option kept below the address is the input itself: the address is intact
   s" B16 ( -- n ) 5 OPTION:SOME CS-TICK [: CS-OPT-MAYP ;] catch drop @ swap MATCH option none OF 0 ENDOF some OF ENDOF ;MATCH +"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ a literal that states no row replaces an input of a width it leaves open: the
   \ address above it is stale, and a row that says the width keeps it
   s" B17 ( -- n ) 5 CS-TICK [: >r drop 0 r> CS-MAYP >r drop 3 r> ;] catch drop @ nip"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" B17K ( -- n ) 5 CS-TICK [: ( n ^n -- n ^n ) >r drop 0 r> CS-MAYP >r drop 3 r> ;] catch drop @ nip"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ a body that changes the stack but leaves the address where it found it, the same way
   s" B22 ( -- n ) CS-TICK2 CS-TICK [: >r drop 0 r> CS-TICK @ 0= if 7 throw then ;] catch drop @ nip"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" B22K ( -- n ) CS-TICK2 CS-TICK [: ( ^n ^n -- n ^n ) >r drop 0 r> CS-TICK @ 0= if 7 throw then ;] catch drop @ nip"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ an option of open width below the address: the window's cells do not pair
   \ with the output's, so the address is stale
   s" B23 ( option<a> ^n -- n ) [: CS-TICK @ 0= if 7 throw then drop drop 0 CS-TICK ;] catch drop @ nip"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ a cell the body turns linear is stale with the linear type: no drop discards it
   s" B24 ( -- ) 5 CS-TICK [: CS-TICK @ 0= if 7 throw then swap CS-LEASE swap ;] catch drop drop drop"
      CS-CODE<  s\" \"code\":\"E-LINEAR-DROP\"" CS-CODE?  CS-CODE-END
   \ an address the reshaping body pushes is intact: a literal the catch runs at once
   \ meets the input's address by changing only the literal's vars
   s" B25 ( n n ^n -- n ) [: CS-TICK @ 0= if 7 throw then 5 OPTION:SOME >r drop drop drop r> CS-TICK ;] catch drop @ nip"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ and a copy of the literal has vars of its own
   s" B26 ( n n ^n -- n ) [: CS-TICK @ 0= if 7 throw then 5 OPTION:SOME >r drop drop drop r> CS-TICK ;] dup {: q :} catch drop @ nip"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ an older var the body binds to an address over the literal's var: the address is stale
   s" B27 ( n n ^n -- n ) CS-GEN {: g :} [: CS-TICK @ 0= if 7 throw then drop drop drop 5 OPTION:SOME g CS-P-ID ;] catch drop @ nip"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ an address pushed before the literal meets the literal's by binding the literal's var:
   \ the address is intact
   s" B28 ( -- n ) 1 2 CS-TICK2 [: CS-TICK @ 0= if 7 throw then 5 OPTION:SOME >r drop drop drop r> CS-TICK ;] catch drop @ nip"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ the reshaped cells above an option of open width keep their types with no throw
   1 CS-TICK !  CS-OPEN-RESHAPE-RT 0 T=  0 CS-TICK !
   \ a join of two literals that each overwrite the bundle below the address: the address is stale
   s" B18 ( bool -- n ) >r 1 2 CATCH--STALE--TEST-CSPT:MAKE CS-TICK r> IF [: >r drop 0 r> CS-MAYP >r drop 3 4 CATCH--STALE--TEST-CSPT:MAKE r> ;] ELSE [: >r drop 0 r> CS-MAYP >r drop 3 4 CATCH--STALE--TEST-CSPT:MAKE r> ;] THEN catch drop @ >r drop r>"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ a `leave` that holds another cell ends the loop: the throw inside it meets the input
   s" B19 ( -- n ) CS-TICK [: dup drop 2 0 do begin CS-TICK @ if drop CS-TICK2 leave then CS-TICK2 @ 0= if 7 throw then CS-TICK2 @ until loop ;] catch drop @"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ a join of two literals keeps what both keep
   s" B20 ( bool -- n ) >r 5 CS-TICK r> IF [: >r drop 0 r> CS-MAYP >r drop 3 r> ;] ELSE [: >r drop 0 r> CS-MAYP >r drop 3 r> ;] THEN catch drop @ nip"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" B20K ( bool -- n ) >r 5 CS-TICK r> IF [: ( n ^n -- n ^n ) >r drop 0 r> CS-MAYP >r drop 3 r> ;] ELSE [: ( n ^n -- n ^n ) >r drop 0 r> CS-MAYP >r drop 3 r> ;] THEN catch drop @ nip"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ a window wider than the mask still judges its top cells
   s" B21 ( -- n ) 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 CS-TICK [: ( n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n ^n -- n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n n ^n ) CS-MAYP >r drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 r> ;] catch drop @ >r drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop r>"
      CHECK-QUIET-CANDIDATE! -1 T=
   CS-INLINE-RT 0 T= ;

\ Kept inputs map onto the caller by value: an option is one term at open
\ width, two as option<n>; CS-OPEN-KEEP keeps its deepest.
: CS-OPEN-KEEP ( n n option<b> [ n option<b> -- option<b> ] -- n n option<b> [ n option<b> -- option<b> ] )
   execute E-CS-BOOM throw ;
: CS-WIDE-KEEP ( n n option<n> [ n option<n> -- option<n> ] -- n n option<n> [ n option<n> -- option<n> ] )
   CS-OPEN-KEEP ;
: CS-LOCAL-KEEP ( n n option<n> [ n option<n> -- option<n> ] -- n n option<n> [ n option<n> -- option<n> ] )
   {: q :} q execute E-CS-BOOM throw ;
: CS-REPL-OPT ( n option<n> -- option<n> ) drop drop 77 OPTION:SOME ;
: CS-EXP-KEEP ( n bool option<n> -- n bool option<n> ) swap drop 55 swap E-CS-BOOM throw ;
: CS-OPT-ID ( option<a> -- option<a> ) ;     \ leaves the option's width open
: CS-OPT-MAYBE ( n option<n> -- n option<n> ) CS-TICK @ 99 = IF E-CS-BOOM throw THEN ;

: CS-SECTION-WIDTHS ( -- )
   s" widths" T-LABEL
   \ the cell above the deepest was consumed: reading it is rejected ...
   s" W1 ( -- n ) 1 2 9 OPTION:SOME ['] CS-REPL-OPT ['] CS-WIDE-KEEP catch drop drop {: o :} nip"
      CS-CODE<  CS-STALE?  CS-CODE-END
   \ ... and the deepest is intact
   s" W2 ( -- n ) 1 2 9 OPTION:SOME ['] CS-REPL-OPT ['] CS-WIDE-KEEP catch drop drop {: o :} drop 1+"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ ... and so it is where the callee runs its input from a local
   s" W5 ( -- n ) 1 2 9 OPTION:SOME ['] CS-REPL-OPT ['] CS-LOCAL-KEEP catch drop drop {: o :} drop 1+"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ the window holds the option as one open cell: the bool is stale ...
   s" W3 ( -- n ) 1 false 9 OPTION:SOME [: CS-OPT-ID CS-EXP-KEEP ;] catch drop {: o :} IF 1 ELSE 0 THEN nip"
      CS-CODE<  CS-STALE?  s\" \"token\":\"IF\"" CS-CODE?  CS-CODE-END
   \ ... and the n below it is intact
   s" W4 ( -- n ) 1 false 9 OPTION:SOME [: CS-OPT-ID CS-EXP-KEEP ;] catch drop {: o :} drop 1+"
      CHECK-QUIET-CANDIDATE! -1 T= ;

\ A4's shape, run: the caught body reads the address and throws, and the catch
\ hands back the SAME address with the throw code on top.
16 BUFFER: CS-BUF
: CS-RT ( ^u8 -- ^u8 n ) [: dup c@ drop E-CS-BOOM throw ;] catch ;

: CS-CRT ( ^u8 -- ^u8 n ) [: WMAYBE ;] catch ;

\ A body that returns 9 for selector 0 and throws a computed 0 for selector 1:
\ the catch answers E-THROW-ZERO for it, so the success arm reads no cell the
\ throw left.
: CS-ZBODY ( n n -- n n )
   {: p:n c:n :}
   c 1 = if 1 1 - throw then
   9 c ;
: CS-ZERO ( n -- n )
   {: sel:n :}
   5 sel ['] CS-ZBODY catch {: v c code:n :}
   code 0= if v exit then
   code ;

\ A body that changes the stack over the same tail is applied: each cell it
\ leaves reads only where its catch's code is 0, and it may not take a cell
\ that may be linear, which a throw would lose.
: CS-SPEND ( CATCH-STALE-TEST:cslease -- n ) CS-UNLEASE WMAYBEN ;
TYPED-VARIABLE CS-KEEP [ -- ]
: CS-KEEP-RUN ( [ -- ] -- [ -- ] ) CS-KEEP @ execute ;

: CS-SECTION-RESHAPE ( -- )
   s" a catch that changes the stack" T-LABEL
   s" S1 ( str -- n ) [: JSON:PARSE ;] catch nip" CHECK-QUIET-CANDIDATE! -1 T=
   s" S2 ( str -- n ) [: JSON:PARSE ;] catch drop JSON:TEXT$ STR:LEN" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" S3 ( str -- n ) [: JSON:PARSE ;] catch {: code:n :} code 0<> if code throw then JSON:TEXT$ STR:LEN"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ more, fewer and as many cells as it took, read under the guard
   s" S4 ( n -- n n ) [: WNUMBER dup ;] catch {: code:n :} code 0<> if code throw then"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" S5 ( n n -- n ) [: + WMAYBEN ;] catch {: code:n :} code 0<> if code throw then"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" S6 ( ^u8 -- n ) [: c@ WMAYBEN ;] catch {: code:n :} code 0<> if code throw then"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" S7 ( CATCH-STALE-TEST:cslease -- n n ) [: CS-SPEND ;] catch" CS-CODE<
   s\" \"code\":\"E-LINEAR-DROP\"" CS-CODE?
   s" open the handle inside the caught body" CS-CODE?  CS-CODE-END
   \ a misfit body is not charged with the quotation below it
   s" S8 ( -- ) [: [: parse-name drop ;] 5 [: drop [: ;] 0 ;] catch drop drop drop drop ;] CS-KEEP !"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ at top level the engine's catch gives back the depth the body took
   REJECTION:CAPTURE  true REJECTION:JSON!
   s" ' CATCH-STALE-TEST:WNUMBER-NEW catch 2drop" TEST-EVAL:RC 70 T=
   s\" \"code\":\"E-LAYOUT-VALUE\"" CS-CODE?
   s" move the catch inside a definition" CS-CODE?  CS-CODE-END ;

: CS-SECTION-RUNTIME ( -- )
   s" runtime" T-LABEL
   CS-BUF CS-RT {: p code:n :}
   code E-CS-BOOM T=
   p CS-BUF = TTRUE
   \ WMAYBE reads the zero byte and throws without touching the address: the
   \ catch hands back the address the caller pushed, which is what its evidence
   \ promised the checker
   CS-BUF CS-CRT {: q code2:n :}
   code2 E-CS-BOOM T=
   q CS-BUF = TTRUE
   0 CS-ZERO 9 T=
   1 CS-ZERO E-THROW-ZERO T= ;

\ `['] W` pushes a term of W's declared effect carrying the edge W's own
\ definition proved, as the `[: W ;]` literal's term does. A recorded bit counts
\ from the top of W's declared input row, which is the pushed term's window; T4
\ and T5 are the two halves of that orientation. A word with no throw edge
\ records nothing and its tick carries nothing. A term made from a declared
\ type, and a `defer`'s tick, may throw, so a catch of the typed `xt<effect>`
\ cell (T9) or of the quotation parameter (T10) is rejected as the direct tick
\ of a thrower (T3) is.
\ A tick bound to a local in the same body is the term the tick pushed and
\ keeps its edge (T7, T8).
: WREPL ( ^u8 -- ^u8 ) drop CS-BUF E-CS-BOOM throw ;
TYPED-VARIABLE CS-XT [ ^u8 -- ^u8 ]
: CS-TRT ( ^u8 -- ^u8 n ) ['] WMAYBE catch ;
: CS-PAPPLY ( R [ R -- S ] -- S ) execute ;
: CS-PBODY ( n n -- ) 2drop ;
: CS-PKEEP ( n -- n ) {: a:n :} a  a a ['] CS-PBODY CS-PAPPLY ;
: CS-PW ( n -- n ) drop CS-TICK @ 0= if E-CS-BOOM throw then 7 ;
: CS-PKEEP2 ( n -- n ) {: a:n :} a ['] CS-PW CS-PAPPLY ;
defer CS-RSD ( R n -- S n )
: CS-RSK ( n -- n ) {: a:n :} a 7 ['] CS-RSD CS-APPLY drop ;
: CS-RECUR-RUN ( n ^n -- n ^n )
   CS-TICK @ 0<> if E-CS-BOOM throw then  1 CS-TICK ! [: 2drop 7 9 CS-TICK RECURSE rot drop ;] execute ;
: CS-RECUR ( n ^n -- n ^n )
   CS-TICK @ 0<> if E-CS-BOOM throw then  2drop 1 CS-TICK ! 7 9 CS-TICK RECURSE rot drop ;
: CS-RECUR-KEEP ( n ^n -- n ^n ) over 0= if E-CS-BOOM throw then {: n p :} n 1- p RECURSE ;
: CS-RECUR-SWAP ( n ^n -- n ^n ) over 0= if E-CS-BOOM throw then swap 1- swap RECURSE ;
: CS-RECUR-KEEP-RUN ( n ^n -- n ^n )
   over 0= if E-CS-BOOM throw then {: n p :} n 1- p [: RECURSE ;] execute ;
: CS-RECUR-REPL ( n ^n -- n ^n ) over 0= if E-CS-BOOM throw then swap 1- swap drop CS-TICK RECURSE ;

: CS-SECTION-TICK ( -- )
   s" ticked callees" T-LABEL
   \ R1's twin with the body as a callee: the tick carries its evidence
   s" T1 ( n ^u8 -- n ^u8 n ) ['] WSWAPT catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ C8, C9 and C10 through the tick
   s" T12 ( n n -- n n n ) ['] WSWAPN catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" T13 ( n -- n n ) ['] WREPLN catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" T14 ( n n -- n n n ) ['] WSWAPBACK catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" T15 ( n n -- n n n ) ['] WCATCHFLIPS catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" T16 ( n n -- n n n ) ['] WCATCHFLIP catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ R6's twin: the callee that only reads its input keeps the address typed
   s" T2 ( ^u8 -- ^u8 n ) ['] WMAYBE catch" CHECK-QUIET-CANDIDATE! -1 T=
   \ the callee that replaces it does not, and the rejection names the read
   s" T3 ( ^u8 -- n ) ['] WREPL catch {: v code:n :} v c@" CS-CODE<
   CS-STALE?  s\" \"token\":\"c@\"" CS-CODE?  CS-CODE-END
   \ per cell, as C6/C7: WKEEPTOP keeps the top of its window ...
   s" T4 ( ^u8 n -- n ) ['] WKEEPTOP catch {: code:n :} nip"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ ... and the cell below it is stale, named on the token that reads it
   s" T5 ( ^u8 n -- n ) ['] WKEEPTOP catch {: code:n :} drop c@" CS-CODE<
   CS-STALE?  s\" \"token\":\"c@\"" CS-CODE?  CS-CODE-END
   \ C4's twin: a callee that bound its input to a local proved nothing
   s" T6 ( ^u8 -- ^u8 n ) ['] WBIND catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ the local-bound tick: the same term, so the same edge
   s" T7 ( ^u8 -- ^u8 n ) ['] WREPL {: x :} x catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" T8 ( ^u8 -- ^u8 n ) ['] WMAYBE {: x :} x catch" CHECK-QUIET-CANDIDATE! -1 T=
   \ a callee that runs its quotation over the row may replace the literal
   \ there; with no declared effect that row is the caller's own
   s" T17 [: dup drop ;] swap CS-APPLY {: q :} CS-TICK [: q execute ;] catch drop @"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ a stack word keeps the literal, and the edge with it
   s" T18 ( -- n ) [: dup drop ;] dup drop {: q :} CS-TICK [: q execute ;] catch drop @"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ a literal that leaves the row in place gives each cell under it its fact back
   s" T19 ( -- n ) 7 0 [: ;] CS-APPLY /" CS-CODE<
      s\" \"code\":\"E-DIV-ZERO\"" CS-CODE?  s\" \"token\":\"/\"" CS-CODE?  CS-CODE-END
   s" T20 ( -- n ) [: 5 throw ;] [: ;] CS-APPLY execute 0" CS-CODE<
      s\" \"code\":\"E-DEAD-CODE\"" CS-CODE?  CS-CODE-END
   \ a quotation known only by its type, run or run as a finally's body or
   \ cleanup, may replace the literal under it that its row variable binds
   s" T21 CS-SAME-ROW {: g :} [: dup drop ;] g execute {: q :} CS-TICK [: q execute ;] catch drop @"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" T22 CS-SAME-ROW {: g :} [: dup drop ;] g [: ;] finally {: q :} CS-TICK [: q execute ;] catch drop @"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" T23 CS-SAME-ROW {: g :} [: dup drop ;] [: ;] g finally {: q :} CS-TICK [: q execute ;] catch drop @"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ and so may a literal that runs one: run, as a finally's body or by a word
   s" T25 CS-SAME-ROW {: g :} [: dup drop ;] [: g execute ;] execute {: q :} CS-TICK [: q execute ;] catch drop @"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" T26 CS-SAME-ROW {: g :} [: dup drop ;] [: g execute ;] [: ;] finally {: q :} CS-TICK [: q execute ;] catch drop @"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" T27 CS-SAME-ROW {: g :} [: dup drop ;] [: g execute ;] CS-APPLY {: q :} CS-TICK [: q execute ;] catch drop @"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" T28 CS-SOME-ROW {: g :} [: dup drop ;] [: g execute ;] CS-APPLY {: q :} CS-TICK [: q execute ;] catch drop @"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ A literal that runs an input naming its tail keeps nothing below, whatever it is handed:
   \ its edge is fixed where it closes, as a ticked word's is.
   s" T36 [: dup drop ;] swap [: CS-APPLY ;] execute {: q :} CS-TICK [: q execute ;] catch drop @"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" T39 ( -- n ) [: ;] [: dup drop ;] swap [: CS-APPLY ;] execute {: q :} CS-TICK [: q execute ;] catch drop @"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ typed storage cannot hold a quotation that names a row, so one read from it
   \ leaves the cells under its window to the caller
   s" T24 ( -- n ) [: ;] CS-KEEP-RUN {: q :} CS-TICK [: q execute ;] catch drop @"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ the cell read and the parameter are terms of the declared xt type, which
   \ may throw, so the cell each catch keeps is stale
   s" T9 ( ^u8 -- n ) ['] WREPL CS-XT ! CS-XT @ catch {: v code:n :} v c@"
      CS-CODE<  CS-STALE?  s\" \"token\":\"c@\"" CS-CODE?  CS-CODE-END
   s" T10 ( ^u8 [ ^u8 -- ^u8 ] -- ^u8 n ) catch" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ R5's twin: a callee that never returns keeps its window as the literal
   \ does, so the cell its throw overwrote comes back stale
   s" T11 ( ^u8 -- n ) ['] WBOOM catch {: v:n code:n :} code" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ a ticked word keeps the cells below its input row, as its literal does ...
   s" T29 ( n -- ) ['] CS-PKEEP catch {: a:n code:n :} code ." CHECK-QUIET-CANDIDATE! -1 T=
   \ ... but not the cell it replaces
   s" T30 ( n -- ) ['] CS-PKEEP2 catch {: a:n code:n :} a . code ." CS-CODE<
   CS-STALE?  CS-CODE-END
   \ and those below an input row its output row does not end in: no word
   \ general in both tails changes them
   s" T31 ( n -- ) ['] CS-RSK catch {: a:n code:n :} a . code ." CHECK-QUIET-CANDIDATE! -1 T=
   \ and the intact cell is honest at run time through the tick as well: WMAYBE
   \ reads the byte and throws, and the catch hands back the address pushed here
   CS-BUF CS-TRT {: r code3:n :}
   code3 E-CS-BOOM T=
   r CS-BUF = TTRUE
   \ a recursive call, in a literal or not, keeps the cells its word keeps: none
   \ the word replaced before the call ...
   s" T32 ( -- n ) 1 CS-TICK ['] CS-RECUR-RUN catch {: k p code :} p @" CS-CODE<
   CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" T33 ( -- n ) 1 CS-TICK ['] CS-RECUR catch {: k p code :} p @" CS-CODE<
   CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ ... the one it passes on untouched, as the tick hands back ...
   s" T40 ( -- n ) 3 CS-TICK ['] CS-RECUR-KEEP catch {: k p code :} p @"
      CHECK-QUIET-CANDIDATE! -1 T=
   3 CS-TICK ['] CS-RECUR-KEEP catch {: k4 p4 code4:n :}
   code4 E-CS-BOOM T=
   p4 CS-TICK = TTRUE
   s" T41 ( -- n ) 3 CS-TICK ['] CS-RECUR-KEEP-RUN catch {: k p code :} p @"
      CHECK-QUIET-CANDIDATE! -1 T=
   3 CS-TICK ['] CS-RECUR-KEEP-RUN catch {: k5 p5 code5:n :}
   code5 E-CS-BOOM T=
   p5 CS-TICK = TTRUE
   \ ... but not one it put another cell over and back
   s" T46 ( -- n ) 3 CS-TICK ['] CS-RECUR-SWAP catch {: k p code :} p @" CS-CODE<
   CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ and the fixpoint clears a cell the body replaces before it recurses
   s" T42 ( -- n ) 3 CS-TICK ['] CS-RECUR-REPL catch {: k p code :} p @" CS-CODE<
   CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ a word that throws only by its own recursive call, direct or run, never throws;
   \ loaded, so its facts text is written
   s" : T37 ( n -- ) dup 10 < if drop exit then dup 10 / RECURSE drop ;"
      TEST-EVAL:RC 0 T=
   s" : T38 ( n -- ) dup 10 < if drop exit then dup 10 / [: RECURSE ;] execute drop ;"
      TEST-EVAL:RC 0 T=
   \ ... also when the literal it recurses in has an open row
   s" : T47W ( R [ R -- R ] n -- R ) dup 0= if 2drop exit then 1- [: RECURSE ;] execute ; : T47 ( -- n ) 7 [: ;] 3 T47W ; T47"
      TEST-EVAL:N 7 T=
   \ literals joined by an IF throw only by the word's own recursive calls, where
   \ one side throws nothing too ...
   3 WRECUR-BOTH 2 T=
   3 WRECUR-NONE 3 T=
   \ ... but one side's own throw is the word's
   s" T35B ( -- n ) 3 ['] WRECUR-THROW catch drop" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ a run whose row reaches the caller's cells may overwrite them on its throw
   \ path, run by a literal, a ticked word or a caught literal
   s" T43 ( -- n ) CS-TICK ['] WRUN-OPEN catch {: p code :} p @" CS-CODE<
   CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" T44 ( -- n ) CS-TICK ['] WRUN-TICKED catch {: p code :} p @" CS-CODE<
   CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   s" T45 ( -- n ) CS-TICK [: [: drop 5 CS-TICK @ 0= if E-CS-BOOM throw then drop CS-TICK ;] [: CS-APPLY ;] execute ;] catch {: p code :} p @"
      CS-CODE<  CS-STALE?  s\" \"token\":\"@\"" CS-CODE?  CS-CODE-END
   \ a run's throw keeps the cells the quotation it runs leaves in place
   s" T48 ( -- n ) CS-TICK ['] WRUN-KEEP catch {: p code :} p @" CHECK-QUIET-CANDIDATE! -1 T=
   s" T49 ( -- n ) CS-TICK ['] WRUN-KEEP-TICKED catch {: p code :} p @" CHECK-QUIET-CANDIDATE! -1 T=
   s" T50 ( -- n ) CS-TICK ['] WRUN-SAME catch {: p code :} p @" CHECK-QUIET-CANDIDATE! -1 T=
   CS-TICK @ {: tick:n :}  0 CS-TICK !
   CS-TICK ['] WRUN-KEEP catch {: p6 code6:n :}
   code6 E-CS-BOOM T=  p6 CS-TICK = TTRUE
   CS-TICK ['] WRUN-KEEP-TICKED catch {: p7 code7:n :}
   code7 E-CS-BOOM T=  p7 CS-TICK = TTRUE
   tick CS-TICK ! ;

: CS-PICK ( a a -- a ) drop ;
: CS-EMPTY ( -- ) CS-TICK @ 99 = IF E-CS-BOOM throw THEN ;
\ A quotation two paths or two arguments pick from leaves intact only the cells
\ each of them does; one that cannot throw changes none before a throw.
: CS-SECTION-JOINS ( -- )
   s" joined callees" T-LABEL
   s" M1 ( n bool -- n ) if [: dup 99 = if 3 throw then ;] else [: drop 8 dup 0 > if 5 throw then ;] then catch drop 1+" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ The arms' order must not change which cells stay intact.
   s" M2 ( n bool -- n ) if [: drop 8 dup 0 > if 5 throw then ;] else [: dup 99 = if 3 throw then ;] then catch drop 1+" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" M3 ( n -- n ) [: dup 99 = if 3 throw then ;] [: drop 8 dup 0 > if 5 throw then ;] swap CS-PICK catch drop 1+" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ a layout counts as one term in a declared row and as its fields in a literal's
   s" M4 ( n option<n> bool -- n ) if ['] CS-OPT-MAYBE else [: CS-OPT-ID swap drop 8 swap 5 0 > if 3 throw then ;] then catch drop drop 1+" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" M5 ( n option<n> bool -- n ) if ['] CS-OPT-MAYBE else [: CS-OPT-ID 5 99 = if 3 throw then ;] then catch drop drop 1+"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" M6 ( n bool -- n ) if [: drop 8 ;] else [: dup 99 = if 3 throw then ;] then catch drop 1+"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" M7 ( n bool -- n ) if ['] CS-EMPTY else [: dup 99 = if 3 throw then ;] then catch drop 1+"
      CHECK-QUIET-CANDIDATE! -1 T= ;

TYPED-VARIABLE CS-KV [ -- ]
: CS-RUNP ( [ -- parses ] -- [ -- ] n ) execute [: ;] 0 ;
: CS-KEPT? ( -- ) s" does more than the type that keeps it states" CS-CODE? ;

\ A cell holds what the body returned, or either path's quotation where a throw
\ leaves it in place, the body's where the code is 0; the fit runs neither.
: CS-SECTION-LEFT ( -- )
   s" what a catch leaves in a cell" T-LABEL
   s" K1 ( -- ) [: parse-name drop ;] [: drop [: ;] ;] catch drop CS-KV !"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" K2 ( -- ) [: parse-name drop ;] [: CS-EMPTY drop [: ;] ;] catch drop CS-KV !" CS-CODE<
   CS-KEPT?  CS-CODE-END
   s" K3 ( -- ) [: ;] [: CS-EMPTY drop [: parse-name drop ;] ;] catch drop CS-KV !" CS-CODE<
   CS-KEPT?  CS-CODE-END
   s" K4 ( -- ) [: parse-name drop ;] [: CS-EMPTY drop [: ;] ;] catch dup 0= if drop CS-KV ! else drop drop then"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" K5 ( -- ) [: [: parse-name drop ;] 5 [: drop drop [: ;] 0 ;] catch drop drop drop ;] CS-KV !"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ a body that runs the parsing quotation it is given is charged with it
   s" K6 ( -- ) [: [: parse-name drop ;] ['] CS-RUNP catch drop drop drop ;] CS-KV !" CS-CODE<
   CS-KEPT?  CS-CODE-END ;

defer CS-NP ( a -- ^a )
: CS-GET ( ^a -- a ) @ ;
: CS-GETQ ( [ -- ^a ] -- a ) execute @ ;
\ A quotation read through a pointer leaves no cell intact, as one read from a
\ typed variable: the cell may hold a later store's quotation.
: CS-SECTION-CELLS ( -- )
   s" quotations read through a pointer" T-LABEL
   s" P1 ( n -- n ) [: dup 99 = if 3 throw then ;] CS-NP {: p :} [: drop 8 dup 0 > if 5 throw then ;] p ! p @ catch drop 1+" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" P4 ( n -- n ) [: dup 99 = if 3 throw then ;] CS-NP {: p :} [: drop 8 dup 0 > if 5 throw then ;] p ! p CS-GET catch drop 1+" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ even one whose stores cannot throw leaves none: a read knows only the type
   s" P5 ( n -- n ) [: 1+ ;] CS-NP {: p :} [: 2 + ;] p ! p @ catch drop 1+" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ through a pointer a quotation returns
   s" P7 ( n -- n ) [: dup 99 = if 3 throw then ;] CS-NP {: p :} [: drop 8 dup 0 > if 5 throw then ;] p ! [: p ;] CS-GETQ catch drop 1+" CS-CODE<
   CS-STALE?  CS-CODE-END ;

\ A caught body that reaches the open row below its window leaves it stale<R>,
\ named by the declared row; a helper returns that row only on the success arm.
: CS-EXEC ( R [ R -- R ] -- R [ R -- R ] ) dup >r execute r> ;
: CS-TIE ( R [ R -- R ] -- R [ R -- R ] ) ;
: CS-TAKE ( R [ R -- R ] -- R ) execute ;
: CS-NOOP ( R -- R [ R -- R ] ) [: ;] ;
: CS-FORALL ( S forall<p,[ S -- S ]> [ S -- S ] -- S ) drop drop ;

: CS-SECTION-OPEN ( -- )
   s" open rows" T-LABEL
   \ a quotation parameter over the row keeps no cell of R intact, so returning
   \ R is a stale read
   s" O1 ( R [ R -- R ] -- R n ) catch" CS-CODE<
   s" stale<R> n" CS-CODE?  s\" \"code\":\"E-STALE-READ\"" CS-CODE?
   s" returns cells `catch` left stale: a throw or fault in the caught body may have overwritten them" CS-CODE?
   s\" \"help\":\"return them where the code is 0: after `code 0<> if code throw then`" CS-CODE?
   CS-CODE-END
   s" D1 ( R [ R -- R ] -- n ) catch" CS-CODE<
   CS-NP?  s" `R` and the unnamed row" CS-CODE?  CS-CATCH-FIX?  CS-CODE-END
   s" D2 ( R [ R -- R ] -- S n ) catch" CS-CODE<
   CS-NP?  s" `R` and row `S`" CS-CODE?  CS-CATCH-FIX?  CS-CODE-END
   \ a literal that runs the parameter reaches R alike
   s" O2 ( R [ R -- R ] -- R n ) {: q :} [: q execute ;] catch" CS-CODE<
   s" stale<R> n" CS-CODE?  CS-CODE-END
   \ a literal whose window holds a quotation over the caller's row reaches it
   s" O3 ( R [ R -- R ] -- R ) [: CS-EXEC ;] catch {: code:n :} drop" CS-CODE<
   s" stale<R>" CS-CODE?  CS-CODE-END
   \ the expected side then shows its row too, and a stale row is no empty stack
   s" O11 ( R n [ R n -- R n ] -- R n n ) catch" CS-CODE<
   s\" \"expected\":\"R n n\",\"found\":\"stale<R> stale<n> n\"" CS-CODE?  CS-CODE-END
   s" O12 ( R [ R n -- R n ] -- R ) [: 5 swap [: [: CS-EXEC ;] catch drop drop ;] execute ;] execute"
      CS-CODE<
   s\" \"label\":\"the stack holds stale<R n> after this\"" CS-CODE?  CS-CODE-END
   \ the inferred effect names its rows by its own rule, never by the pair's
   s" O13 ( R [ R -- R ] -- R ) dup >r catch drop r> execute" CS-CODE<
   s\" \"inferred\":\"R [ R -- R ] -- R\"" CS-CODE?  CS-CODE-END
   \ a quotation on a side of the pair shows the pair's row by its letter too
   s" O14 ( R [ R -- R ] -- R [ R -- R ] ) catch drop" CS-CODE<
   s\" \"expected\":\"R [ R -- R ]\"" CS-CODE?  CS-CODE-END
   \ a stale row may be moved; taking a cell from it is a read
   s" O4 ( R [ R -- R ] -- R ) catch drop drop" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ a step that takes the stale row whole reads the row
   s" O15 ( R [ R -- R ] -- R ) dup >r catch drop r> CS-TAKE" CS-CODE<
   s\" \"code\":\"E-STALE-READ\"" CS-CODE?
   s" stale row: `CS-TAKE` takes cells `catch` left stale: a throw or fault in the caught body may have overwritten them" CS-CODE?
   s\" \"help\":\"pass them on where the code is 0: after `code 0<> if code throw then`" CS-CODE?
   CS-CODE-END
   \ a quotation on a side of the pair shows a row of its own by its cells alone
   s" O16 ( R [ R -- R ] -- R [ n -- n ] ) catch drop [: 1+ ;]" CS-CODE<
   s\" \"expected\":\"R [ n -- n ]\",\"found\":\"stale<R> [ n -- n ]\"" CS-CODE?
   CS-CODE-END
   \ a row cycle's notes name a stale pair's row once
   s" O17 ( R [ R -- R ] -- R ) dup >r catch drop r> dup execute" CS-CODE<
   s\" \"expected\":\"R\",\"found\":\"stale<R> [ R -- R ]\"" CS-CODE?
   CS-CODE-END
   \ a stale tail in a quotation on a side of the pair is named once, by stale<R>
   s" O18 ( R [ R -- R ] [ S -- S ] -- R [ S -- S ] ) {: g :} catch drop g catch drop g" CS-CODE<
   s\" \"expected\":\"R [ stale<R> -- stale<R> ]\",\"found\":\"stale<R> [ stale<R> -- stale<R> ]\"" CS-CODE?
   CS-CODE-END
   \ the success arm of the exact code gives the row back, past a join
   s" O5 ( R [ R -- R ] -- R ) catch {: code:n :} code 0<> if code throw then"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" O6 ( R [ R -- R ] -- R ) [: CS-EXEC ;] catch {: code:n :} drop code 0= if exit then code throw"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" O7 ( R [ R -- R ] -- R ) catch {: code:n :} 7 KEEPN code 0= if 1+ else 2 + then drop code 0<> if code throw then"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ a forall's input and output rows copy one stale row to one term
   s" O19 ( R [ R -- R ] -- R ) catch {: code:n :} 5 CS-NOOP [: dup drop ;] swap CS-FORALL drop code 0<> if code throw then"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ each run binds a quotation's row to a row ending in the last catch's
   \ stale row: every stale row is named by the row under all of them, then
   \ shows the cells it wraps
   s" O9 ( R [ R -- R ] [ S -- S ] [ T -- T ] -- R ) {: g h :} catch drop 5 [: g catch ;] execute 6 [: h catch ;] execute"
      CS-CODE<
   s" [ stale<R n> n n -- stale<R n> n n ] -- stale<R n n n> n" CS-CODE?  CS-CODE-END
   \ a body over a row of its own cannot reach the caller's
   s" O8 ( R ^u8 -- R ^u8 n ) [: WMAYBE ;] catch" CHECK-QUIET-CANDIDATE! -1 T=
   \ nor through a quotation over the caller's row below its window
   s" BW1 ( R [ R -- R ] n -- R [ R -- R ] n n ) [: WMAYBEN ;] catch"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ a nested literal whose window holds a quotation over the caller's row
   s" O20 ( R [ R -- R ] -- R ) [: [: CS-EXEC ;] catch drop drop ;] execute" CS-CODE<
   s" stale<R>" CS-CODE?  CS-CODE-END
   \ a stale row held only in a cell's type stays one across a literal's run
   s" O10 ( R [ R -- R ] -- R [ R -- R ] ) [: [: CS-EXEC ;] catch >r [: ;] CS-TIE r> dup 0<> if throw then drop ;] execute"
      CS-CODE<
   s\" \"code\":\"E-MISMATCH\"" CS-CODE?  s" [ stale<R> stale<[ R -- R ]> --" CS-CODE?  CS-CODE-END ;

\ A body whose output row ends in another tail than its input row leaves the
\ whole row under the code one stale<S>: only the success arm of the code gives
\ it back, so the failure arm throws or dies and no cell of it is read. CS-NAMED
\ restates a failure and throws it on, over bodies that grow, shrink and keep
\ the stack; CS-FAILS counts calls whose throw gave back a wrong code, then
\ answers the cells it added, which a wrong depth would change.
: CS-NAMED-SAY ( n -- ) {: code:n :}
   code REASON:CAUGHT$ {: t:str :}
   REASON:OPEN  s" body B1: " REASON:APPEND  t REASON:APPEND  code REASON:STOP ;
: CS-NAMED ( R [ R -- S ] -- S ) catch {: code:n :} code 0<> if code CS-NAMED-SAY then ;
: CS-GROWS ( n -- n n ) [: dup CS-TICK @ 0= if E-CS-BOOM throw then 1+ ;] CS-NAMED ;
: CS-SHRINKS ( n n -- n ) [: + CS-TICK @ 0= if E-CS-BOOM throw then ;] CS-NAMED ;
: CS-KEEPS ( n -- n ) [: 1+ CS-TICK @ 0= if E-CS-BOOM throw then ;] CS-NAMED ;
: CS-SAYS ( -- ) [: s" inner text" E-CS-BOOM REASON:THROW ;] CS-NAMED ;
variable CS-WRONG
: CS-WRONG? ( n -- ) E-CS-BOOM <> if CS-WRONG @ 1+ CS-WRONG ! then ;
: CS-FAILS ( n -- n n n ) {: k:n :}
   depth {: d0:n :}  41 42  k 0 ?do
      7 ['] CS-GROWS catch {: code:n :} drop drop code CS-WRONG?
      8 9 ['] CS-SHRINKS catch {: code:n :} drop code CS-WRONG?
      7 ['] CS-KEEPS catch {: code:n :} drop code CS-WRONG?
   loop depth d0 - ;
: CS-SAID ( -- n str )
   [: [: CS-SAYS ;] [: ;] finally ;] catch {: code:n :} code  code REASON:TEXT$ ;

: CS-SECTION-SPLIT ( -- )
   s" a catch of a body whose rows end in two tails" T-LABEL
   s" SP1 ( R [ R -- S ] -- S ) catch {: code:n :} code 0<> if exit then" CS-CODE<
   s\" \"code\":\"E-STALE-READ\"" CS-CODE?  s" stale<S>" CS-CODE?  CS-CODE-END
   s" SP2 ( R [ R -- S n ] -- S ) catch drop drop" CS-CODE<
   s\" \"code\":\"E-STALE-READ\"" CS-CODE?  s" stale cell" CS-CODE?  s" stale<S n>" CS-CODE?
   CS-CODE-END
   s" SP3 ( R [ R -- S ] [ S -- S ] -- S ) {: g :} catch drop g execute" CS-CODE<
   s\" \"code\":\"E-STALE-READ\"" CS-CODE?  s" `execute` takes cells" CS-CODE?  CS-CODE-END
   s" SP4 ( R [ R -- S ] -- S ) catch {: code:n :} code 0<> if 5 drop then" CS-CODE<
   s\" \"code\":\"E-STALE-READ\"" CS-CODE?  s" stale<S>" CS-CODE?  CS-CODE-END
   \ a throw would lose the linear cell the body took
   s" SP5 ( R CATCH-STALE-TEST:cslease [ R CATCH-STALE-TEST:cslease -- S ] -- S ) catch {: code:n :} code 0<> if code throw then"
      CS-CODE<
   s\" \"code\":\"E-LINEAR-DROP\"" CS-CODE?  CS-CODE-END
   1 CS-TICK !
   5 CS-GROWS 6 T= 5 T=
   3 4 CS-SHRINKS 7 T=
   9 CS-KEEPS 10 T=
   0 CS-TICK !  0 CS-WRONG !
   10000 CS-FAILS 2 T= 42 T= 41 T=
   CS-WRONG @ 0 T=
   CS-SAID s" body B1: inner text" T$=  E-CS-BOOM T= ;

SUMTYPE csopt<a> VARIANT none ;VARIANT VARIANT some a ;VARIANT ;SUMTYPE
: CS-SAME ( a a -- a ) drop ;
: CS-SAMEO ( csopt<a> a -- csopt<a> ) drop ;
: CS-SAMEOPT ( option<a> a -- option<a> ) drop ;
: CS-IF-RUN if drop [: ;] then execute ;
: CS-SAME-RUN [: ;] CS-SAME execute ;
: CS-LOOP-RUN 0 ?do drop [: ;] loop execute ;
: CS-EDGE-RUN 0 ?do i 0= if drop [: ;] then dup execute drop [: E-CS-BOOM throw ;] loop drop ;
: CS-APPLY-THROW ( R [ R -- R ] -- R ) execute CS-TICK @ if E-CS-BOOM throw then ;
: CS-KEEPRUN ( n -- n ) {: x:n :} x [: ;] CS-APPLY-THROW ;
: CS-HOLDRUN ( n -- n ) {: x:n :} x [: >r 7 CS-TICK @ if E-CS-BOOM throw then drop r> ;] CS-APPLY ;
: CS-RUN-PASS ( R [ R -- R ] [ R -- S ] -- S ) >r execute r> execute ;
: CS-KEPT-RUN dup CS-KEEP ! execute ;
\ An input's quotation, and one a loop's back edge brings, may throw and leaves
\ no cell intact whatever literal it is bound to; a literal the body pushes
\ keeps what is known of it wherever the cell is proven to hold that value.
: CS-SECTION-INPUTS ( -- )
   s" quotation inputs bound to a literal" T-LABEL
   s" I1 ( ^n -- n ) [: drop [: E-CS-BOOM throw ;] false CS-IF-RUN CS-TICK ;] catch drop @" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I2 ( ^n -- n ) [: drop [: E-CS-BOOM throw ;] CS-SAME-RUN CS-TICK ;] catch drop @" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I3 ( ^n -- n ) [: drop [: E-CS-BOOM throw ;] false [: if drop [: ;] then execute ;] execute CS-TICK ;] catch drop @" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I4 ( ^n -- n ) [: drop [: E-CS-BOOM throw ;] 0 CS-LOOP-RUN CS-TICK ;] catch drop @" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I5 ( ^n -- n ) [: drop [: ;] 2 CS-EDGE-RUN CS-TICK ;] catch drop @" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I6 ( -- n ) CATCH--STALE--TEST-CSOPT:NONE 2 0 do i 0= if drop [: ;] CATCH--STALE--TEST-CSOPT:SOME then MATCH csopt none OF 0 ENDOF some OF {: q :} CS-TICK2 [: drop q execute CS-TICK ;] catch drop @ ENDOF ;MATCH drop [: E-CS-BOOM throw ;] CATCH--STALE--TEST-CSOPT:SOME loop drop 0" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I7 {: u :} CATCH--STALE--TEST-CSOPT:NONE 0 begin {: i:n :} [: ;] CS-SAMEO MATCH csopt none OF 0 ENDOF some OF {: q :} CS-TICK2 [: drop q execute CS-TICK ;] catch drop @ ENDOF ;MATCH drop u CATCH--STALE--TEST-CSOPT:SOME i 1 + dup 2 >= until 2drop 0" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I8 ( -- n ) CATCH--STALE--TEST-CSOPT:NONE 0 begin {: i:n :} [: ;] CS-SAMEO MATCH csopt none OF 0 ENDOF some OF {: q :} CS-TICK2 [: drop q execute CS-TICK ;] catch drop @ ENDOF ;MATCH drop [: E-CS-BOOM throw ;] CATCH--STALE--TEST-CSOPT:SOME i 1 + dup 2 >= until 2drop 0" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I9 {: u :} CATCH--STALE--TEST-CSOPT:NONE [: ;] CS-SAMEO drop u CATCH--STALE--TEST-CSOPT:SOME [: ;] CS-SAMEO MATCH csopt none OF 0 ENDOF some OF {: q :} CS-TICK2 [: drop q execute CS-TICK ;] catch drop @ ENDOF ;MATCH" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I10 {: u :} CATCH--STALE--TEST-CSOPT:NONE 2 0 do [: ;] CS-SAMEO MATCH csopt none OF 0 ENDOF some OF {: q :} CS-TICK2 [: drop q execute CS-TICK ;] catch drop @ ENDOF ;MATCH drop u CATCH--STALE--TEST-CSOPT:SOME loop drop 0" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I11 {: u :} OPTION:NONE 2 0 do [: ;] CS-SAMEOPT MATCH option none OF 0 ENDOF some OF {: q :} CS-TICK2 [: drop q execute CS-TICK ;] catch drop @ ENDOF ;MATCH drop u OPTION:SOME loop drop 0" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I12 {: u :} CATCH--STALE--TEST-CSOPT:NONE 2 0 do i 0= if drop [: ;] CATCH--STALE--TEST-CSOPT:SOME then MATCH csopt none OF 0 ENDOF some OF {: q :} CS-TICK2 [: drop q execute CS-TICK ;] catch drop @ ENDOF ;MATCH drop u CATCH--STALE--TEST-CSOPT:SOME loop drop 0" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I13 ( [ -- ] -- n ) {: u :} CATCH--STALE--TEST-CSOPT:NONE 2 0 do [: ;] CS-SAMEO MATCH csopt none OF 0 ENDOF some OF {: q :} CS-TICK2 [: drop q execute CS-TICK ;] catch drop @ ENDOF ;MATCH drop u CATCH--STALE--TEST-CSOPT:SOME loop drop 0" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ the literal's own cell, moved by stack words, a local or the return stack
   s" I14 ( -- n ) 7 [: dup drop ;] swap drop dup drop {: q :} CS-TICK2 [: q execute ;] catch drop @"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" I15 ( -- n ) [: dup drop ;] >r 7 r> swap drop {: q :} CS-TICK2 [: q execute ;] catch drop @"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" I16 ( -- n ) [: drop CS-TICK ;] {: q :} CS-TICK2 q catch drop @"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ two literals joined: what both guarantee
   s" I17 ( bool -- n ) if [: dup drop ;] else [: dup @ drop ;] then {: q :} CS-TICK2 [: q execute ;] catch drop @"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ a call's output that passes its first input through, pushed in either order
   s" I18 ( -- n ) [: dup drop ;] [: E-CS-BOOM throw ;] CS-SAME {: q :} CS-TICK2 [: q execute ;] catch drop @"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" I19 ( -- n ) [: E-CS-BOOM throw ;] [: dup drop ;] swap CS-SAME {: q :} CS-TICK2 [: q execute ;] catch drop @"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ a row callee that throws after running a literal: the cell under it is
   \ intact where the literal leaves it in place when it throws too
   s" I20 ( n -- n ) ['] CS-KEEPRUN catch drop 1+"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" I21 ( n -- n ) ['] CS-HOLDRUN catch drop 1+" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ what a literal keeps is measured when read: its input's type, open at `;]`,
   \ is known by the run that passes the other literal through
   s" I22 ( -- n ) 9 [: dup drop ;] [: >r drop 8 r> ;] execute swap drop {: q :} CS-TICK [: q execute ;] catch drop @"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" I23 ( [ -- ] -- n ) {: u :} 9 [: ;] [: >r drop 8 r> drop u ;] execute swap drop {: q :} 5 [: drop q execute CS-TICK ;] catch drop @" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ a callee's quotation over its input row reaches the cells it passes on
   s" I24 {: g :} [: dup drop ;] g [: ;] CS-RUN-PASS {: q :} CS-TICK [: q execute ;] catch drop @" CS-CODE<
   CS-STALE?  CS-CODE-END
   s" I25 ( -- n ) [: dup drop ;] [: ;] [: ;] CS-RUN-PASS {: q :} CS-TICK [: q execute ;] catch drop @"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ an unsigned helper runs an input its cell types, which may throw
   s" I26 ( -- n ) [: [: E-CS-BOOM throw ;] CS-KEPT-RUN 1 ;] catch drop" CS-CODE<
   CS-STALE?  CS-CODE-END
   \ so a word running its input through the helper throws as one running it itself
   s" I27 ( [ -- ] n -- [ -- ] ) dup 0= if drop execute [: ;] else 1- >r r> [: RECURSE ;] catch drop then"
      CS-CODE< CS-STALE? CS-CODE-END
   s" I28 ( [ -- ] n -- [ -- ] ) dup 0= if drop CS-KEPT-RUN [: ;] else 1- >r r> [: RECURSE ;] catch drop then"
      CS-CODE< CS-STALE? CS-CODE-END ;

: CS-DEEP ( n -- n ) dup 0= if exit then 1- RECURSE 1+ ;
: CS-NONE ( n -- n ) CS-DEEP ;
\ What H's body does, in a word and with its input in a local.
: CS-PUSHES ( ^n -- ^n )
   drop 7 1 2 3 4 5 CS-DEEP drop drop drop drop drop drop CS-TICK2 ;
: CS-LOCAL ( ^n -- ^n ) {: p:^ :} 1 2 3 CS-DEEP drop drop drop p ;
: CS-PN ( ^u8 n -- ^u8 n ) {: a:^ u:n :} a 1000000 CS-NONE drop u ;
: CS-NOP ( -- ) ;
: CS-TURN ( ^u8 ^n -- ^u8 ^n ) swap CS-NOP swap ;
: CS-DEREF ( ^n n -- ^n n ) over @ drop ;
: CS-WRAPS ( ^n [ ^n -- ] -- ^n [ ^n -- ] ) {: s:^ run :} s run s run execute ;
: CS-READS ( ^u8 n ^n bool -- ^u8 n ^n bool )
   drop {: a:^ u:n b:^ :} a u b  a u drop drop b @ 0= ;
: CS-TRIES ( ^n -- bool ) @ dup 0= if E-CS-BOOM throw then 1 > ;

STRUCTURE csw10
   FIELD a0 n  FIELD a1 n  FIELD a2 n  FIELD a3 n  FIELD a4 n
   FIELD a5 n  FIELD a6 n  FIELD a7 n  FIELD a8 n  FIELD a9 n
;STRUCTURE
TYPED-VARIABLE CS-W10 csw10
private
CAST: CS-BAD ( n -- ^n )
public
\ Each faults, a pointer's place having held another cell or none: copied over by a
\ wide `swap`, by a catch's count, by a call of a caught code, by a call. The KEEP
\ of each leaves the pointer there.
: CS-WIDE ( csw10 csw10 ^n -- csw10 csw10 ^n )
   {: x y p:^ :} x y swap 2drop x y p 8 CS-BAD @ drop ;
: CS-WIDE-KEEP2 ( csw10 csw10 ^n -- csw10 csw10 ^n )
   {: x y p:^ :} x y 2drop x y p 8 CS-BAD @ drop ;
: CS-COUNT ( n ^n -- n ^n )
   {: a p :} [: 5 throw ;] catch {: c :} c 0<> if c throw then a p ;
: CS-COUNT-KEEP ( n ^n -- n ^n ) [: 5 throw ;] catch {: c :} c 0<> if c throw then ;
: CS-HOP ( n n -- n ) dup 0<> if throw then drop ;
: CS-CODE-CALL ( n ^n -- n ^n ) {: a p :} 1 [: 5 throw ;] catch CS-HOP drop a p ;
: CS-CODE-KEEP ( n ^n -- n ^n ) 1 [: 5 throw ;] catch CS-HOP drop ;
: CS-SUB ( -- ) 11 22 33 cr drop drop drop ;
: CS-CALLS ( n ^n -- n ^n ) {: a p :} CS-SUB a p 8 CS-BAD @ drop ;
: CS-CALLS-KEEP ( n ^n -- n ^n ) {: a p :} a p CS-SUB 8 CS-BAD @ drop ;

\ A place another cell stood in is lost at each later fault, though its cell
\ came back, and so is one the body emptied while anything was written over the row.
: CS-SECTION-LOST ( -- )
   s" a place that held another cell" T-LABEL
   s" L1 ( -- ^n ) CS-TICK 7 [: over 1 1 2drop drop swap 5 case 1 of endof 2 of endof endcase swap 8 CS-BAD @ drop ;] catch drop drop"
      CS-CODE< CS-STALE? CS-CODE-END
   s" L1K ( -- ^n ) CS-TICK 7 [: over 1 1 2drop drop 5 case 1 of endof 2 of endof endcase 8 CS-BAD @ drop ;] catch drop drop"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" L2 ( -- ^n ) CS-TICK 7 [: 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 2drop 2drop 2drop 2drop 2drop 2drop 2drop 2drop swap 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 2drop 2drop 2drop 2drop 2drop 2drop 2drop 2drop swap 8 CS-BAD @ drop ;] catch drop drop"
      CS-CODE< CS-STALE? CS-CODE-END
   s" L2K ( -- ^n ) CS-TICK 7 [: 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 2drop 2drop 2drop 2drop 2drop 2drop 2drop 2drop 2dup swap 2drop 8 CS-BAD @ drop ;] catch drop drop"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" L3 ( csw10 csw10 ^n -- ^n ) [: CS-WIDE ;] catch drop {: p:^ :} 2drop p" CS-CODE< CS-STALE? CS-CODE-END
   s" L3K ( csw10 csw10 ^n -- ^n ) [: CS-WIDE-KEEP2 ;] catch drop {: p:^ :} 2drop p" CHECK-QUIET-CANDIDATE! -1 T=
   s" L4 ( n ^n -- ^n ) [: CS-COUNT ;] catch drop nip" CS-CODE< CS-STALE? CS-CODE-END
   s" L4K ( n ^n -- ^n ) [: CS-COUNT-KEEP ;] catch drop nip" CHECK-QUIET-CANDIDATE! -1 T=
   s" L5 ( n ^n -- ^n ) [: CS-CODE-CALL ;] catch drop nip" CS-CODE< CS-STALE? CS-CODE-END
   s" L5K ( n ^n -- ^n ) [: CS-CODE-KEEP ;] catch drop nip" CHECK-QUIET-CANDIDATE! -1 T=
   s" L6 ( n ^n -- ^n ) [: CS-CALLS ;] catch drop nip" CS-CODE< CS-STALE? CS-CODE-END
   s" L6K ( n ^n -- ^n ) [: CS-CALLS-KEEP ;] catch drop nip" CHECK-QUIET-CANDIDATE! -1 T=
   s" L7 ( -- ^n ) CS-TICK [: 1 2 3 4 5 6 7 2drop 2drop 2drop drop drop 7 1 case 1 of endof endcase 1 2 3 4 5 1 case 1 of endof endcase 2drop 2drop drop drop CS-TICK ;] catch drop"
      CS-CODE< CS-STALE? CS-CODE-END
   s" L7K ( -- ^n ) CS-TICK [: 1 2 3 4 5 6 7 2drop 2drop 2drop drop 7 1 case 1 of endof endcase drop 1 2 3 4 5 1 case 1 of endof endcase 2drop 2drop drop drop CS-TICK ;] catch drop"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" L8 ( n ^n -- ^n ) [: swap swap 8 CS-BAD @ drop ;] catch drop nip" CS-CODE< CS-STALE? CS-CODE-END
   s" L8K ( n ^n -- ^n ) [: 2dup swap 2drop 8 CS-BAD @ drop ;] catch drop nip" CHECK-QUIET-CANDIDATE! -1 T=
   \ a zero divisor faults on x86-64
   s" L9 ( ^n -- ^n ) [: drop 1 0 * 7 swap / drop CS-TICK ;] catch drop" CS-CODE< CS-STALE? CS-CODE-END
   s" L9K ( ^n -- ^n ) [: 7 CS-TICK2 @ / drop ;] catch drop" CHECK-QUIET-CANDIDATE! -1 T=
   \ a wide read may write its first cells over its address before it reads its last
   s" L10 ( ^csw10 n n n n n n n n n n n n -- ^csw10 ) [: 2drop 2drop 2drop 2drop 2drop 2drop @ drop CS-W10 1 2 3 4 5 6 7 8 9 10 11 12 ;] catch drop 2drop 2drop 2drop 2drop 2drop 2drop"
      CS-CODE< CS-STALE? CS-CODE-END
   s" L10K ( ^n n n n n n n n n n n n n -- ^n ) [: ( ^n n n n n n n n n n n n n -- ^n n n n n n n n n n n n n ) 2drop 2drop 2drop 2drop 2drop 2drop @ drop CS-TICK 1 2 3 4 5 6 7 8 9 10 11 12 ;] catch drop 2drop 2drop 2drop 2drop 2drop 2drop"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ an arm's loss holds past the join, and the other arm's is no loss of its own
   s" L11 ( n ^n -- ^n ) [: CS-TICK @ if swap swap then CS-NOP ;] catch drop nip" CS-CODE< CS-STALE? CS-CODE-END
   s" L11K ( n ^n -- ^n ) [: CS-TICK @ if drop CS-TICK2 else CS-NOP then ;] catch drop nip" CHECK-QUIET-CANDIDATE! -1 T=
   \ and a loop's in its next pass
   s" L12 ( n ^n -- ^n ) [: begin CS-NOP swap swap CS-TICK @ until ;] catch drop nip" CS-CODE< CS-STALE? CS-CODE-END ;

\ The pointer's place holds 7 where a stack may be full.
: CS-OVER-ROW ( ^n cspt cspt -- ^n cspt cspt ) {: p:^ x y :} 7 x y swap 2drop drop CS-TICK2 x y ;
: CS-OVER-ROWK ( ^n cspt cspt -- ^n cspt cspt ) {: p:^ x y :} 7 x y 2drop drop CS-TICK2 x y ;

\ A step that may meet a stack's guard, or call the kernel, is one a body can fault at,
\ though it writes over no cell: what the body had lost by then is lost.
: CS-SECTION-GUARDS ( -- )
   s" a step that may find a stack full" T-LABEL
   \ the return stack
   s" G1 ( ^n n n -- ^n ) [: 2drop drop 7 1 case 1 of endof endcase 1 2>r 2r> 2drop CS-TICK2 0 0 ;] catch drop 2drop"
      CS-CODE< CS-STALE? CS-CODE-END
   s" G1K ( ^n n n -- ^n ) [: 1 1 2>r 2r> 2drop 2drop drop CS-TICK2 0 0 ;] catch drop 2drop"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" G2 ( ^n n n -- ^n ) [: 2drop drop 7 1 case 1 of endof endcase >r r> drop CS-TICK2 0 0 ;] catch drop 2drop"
      CS-CODE< CS-STALE? CS-CODE-END
   \ the emptied place still holds its cell at a push that writes nothing over the row
   s" G2K ( ^n n -- ^n ) [: >r >r r> r> ;] catch 2drop" CHECK-QUIET-CANDIDATE! -1 T=
   \ a cell moved through the return stack is no more the input's than one put there
   s" G3 ( ^n -- ^n ) [: drop CS-TICK2 >r r> ;] catch drop" CS-CODE< CS-STALE? CS-CODE-END
   s" G3K ( ^n -- ^n ) [: >r r> drop CS-TICK2 ;] catch drop" CHECK-QUIET-CANDIDATE! -1 T=
   \ the loop stack
   s" G4 ( ^n n n -- ^n ) [: 2drop drop 7 1 case 1 of endof endcase 1 0 do leave loop drop CS-TICK2 0 0 ;] catch drop 2drop"
      CS-CODE< CS-STALE? CS-CODE-END
   s" G4K ( ^n n n -- ^n ) [: 1 0 do leave loop 2drop drop CS-TICK2 0 0 ;] catch drop 2drop"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" G5 ( ^n n n -- ^n ) [: 2drop drop 7 1 0 ?do leave loop drop CS-TICK2 0 0 ;] catch drop 2drop"
      CS-CODE< CS-STALE? CS-CODE-END
   \ the machine stack, under a kernel call
   s" G6 ( ^n n n -- ^n ) [: 2drop drop 7 NULL-PTR char+ drop drop CS-TICK2 0 0 ;] catch drop 2drop"
      CS-CODE< CS-STALE? CS-CODE-END
   s" G6K ( ^n n n -- ^n ) [: 2drop drop 7 NULL-PTR cell+ drop drop CS-TICK2 0 0 ;] catch drop 2drop"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" G7 ( ^n n n -- ^n ) [: 2drop drop 7 create drop CS-TICK2 0 0 ;] catch drop 2drop"
      CS-CODE< CS-STALE? CS-CODE-END
   \ the data stack, under a move of wide values, which goes above the row
   s" G8 ( ^n cspt cspt -- ^n ) [: CS-OVER-ROW ;] catch drop 2drop" CS-CODE< CS-STALE? CS-CODE-END
   s" G8K ( ^n cspt cspt -- ^n ) [: CS-OVER-ROWK ;] catch drop 2drop" CHECK-QUIET-CANDIDATE! -1 T=
   \ a cell the body leaves over its inputs was there only if no push failed
   s" G9 ( n -- ^n ) [: 1 >r CS-TICK2 r> drop ;] catch drop nip" CS-CODE< CS-STALE? CS-CODE-END
   \ a string is two pushes, and its parts are in place
   s\" G10 ( ^n n n -- ^n ) [: 2drop drop s\" ab\" STR:LEN drop CS-TICK2 0 0 ;] catch drop 2drop"
      CHECK-QUIET-CANDIDATE! -1 T=
   s\" G11 ( ^n n n -- ^n ) [: 2drop drop 7 s\" ab\" STR:LEN 2drop CS-TICK2 0 0 ;] catch drop 2drop"
      CHECK-QUIET-CANDIDATE! -1 T= ;

\ A fault returns to the catch from where it happens: a cell is its own after
\ the catch only where it stood at its place at each step that can fault.
: CS-SECTION-FAULTS ( -- )
   s" a fault in the body" T-LABEL
   s" H1 ( ^n -- ^n n ) [: drop 7 1 2 3 4 5 CS-DEEP drop drop drop drop drop drop CS-TICK2 ;] catch"
      CS-CODE< CS-STALE? CS-CODE-END
   s" H2 ( ^n -- ^n n ) [: CS-PUSHES ;] catch" CS-CODE< CS-STALE? CS-CODE-END
   s" H3 ( ^n -- ^n n ) [: [: drop 7 CS-DEEP drop CS-TICK2 ;] execute ;] catch"
      CS-CODE< CS-STALE? CS-CODE-END
   s" H4 ( ^n -- ^n n ) [: drop 7 [: 1 throw ;] catch 2drop CS-TICK2 ;] catch"
      CS-CODE< CS-STALE? CS-CODE-END
   s" H5 ( ^n -- ^n n ) [: CS-LOCAL ;] catch" CS-CODE< CS-STALE? CS-CODE-END
   s" H6 ( ^u8 n -- ^u8 n n ) [: CS-PN ;] catch" CS-CODE< CS-STALE? CS-CODE-END
   s" H7 ( ^u8 ^n -- ^u8 ^n n ) [: CS-TURN ;] catch" CS-CODE< CS-STALE? CS-CODE-END
   s" H8 ( ^n -- ^n n ) [: drop 7 CS-TICK @ 2drop CS-TICK2 ;] catch"
      CS-CODE< CS-STALE? CS-CODE-END
   \ a push deeper than the body has been
   s" H9 ( ^n -- ^n n ) [: drop 7 1 2drop CS-TICK2 ;] catch" CS-CODE< CS-STALE? CS-CODE-END
   \ a cleanup that faults
   s" H10 ( ^n -- ^n n ) [: [: drop 7 ;] [: CS-NOP ;] finally drop CS-TICK2 ;] catch"
      CS-CODE< CS-STALE? CS-CODE-END
   \ a tick's word, and the cell it overwrites in a loop's later pass
   s" H11 ( ^n -- ^n n ) ['] CS-PUSHES catch" CS-CODE< CS-STALE? CS-CODE-END
   s" H12 ( ^n ^n -- ^n ^n n ) [: 3 0 do CS-NOP swap loop ;] catch" CS-CODE< CS-STALE? CS-CODE-END
   \ a depth only an arm or a loop's pass may have reached
   s" H13 ( ^n -- ^n n ) [: CS-TICK @ 0= if 1 1 1 1 2drop 2drop then drop 7 1 1 2drop drop CS-TICK2 ;] catch"
      CS-CODE< CS-STALE? CS-CODE-END
   s" H14 ( ^n -- ^n n ) [: CS-TICK @ 0= if 1 1 1 1 2drop 2drop else drop 7 1 1 2drop drop CS-TICK2 then ;] catch"
      CS-CODE< CS-STALE? CS-CODE-END
   s" H15 ( ^n -- ^n n ) [: CS-TICK @ 0 ?do 1 1 1 1 2drop 2drop loop drop 7 1 1 1 2drop 2drop CS-TICK2 ;] catch"
      CS-CODE< CS-STALE? CS-CODE-END
   s" H16 ( ^n -- ^n n ) [: CS-TICK @ case 1 of 1 1 1 1 2drop 2drop endof 2 of drop 7 1 1 1 2drop 2drop CS-TICK2 endof endcase ;] catch"
      CS-CODE< CS-STALE? CS-CODE-END
   \ a cell over the inputs may find no room, though the body has been as deep before
   s" H17 ( ^n -- ^n n ) [: CS-TICK @ 0= if 5 5 else 6 6 then rot drop CS-TICK2 nip nip ;] catch"
      CS-CODE< CS-STALE? CS-CODE-END
   \ an input put back after another cell stood in its place, then a call
   s" H18 ( ^u8 ^n -- ^u8 ^n n ) [: swap swap CS-NOP ;] catch" CS-CODE< CS-STALE? CS-CODE-END
   \ kept: every step that can fault has the cell at its place
   s" K1 ( ^n n -- ^n n n ) [: CS-DEREF 1 2 3 CS-DEEP 2drop drop ;] catch" CHECK-QUIET-CANDIDATE! -1 T=
   s" K2 ( ^n -- ^n n ) [: drop CS-TICK2 ;] catch" CHECK-QUIET-CANDIDATE! -1 T=
   s" K4 ( ^n [ ^n -- ] -- n ) ['] CS-WRAPS catch {: s:^ run code:n :} s @ code +"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" K5 ( ^u8 n ^n -- n ) false ['] CS-READS catch {: a:^ u:n b:^ ok code:n :} b @ u + code +"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" K6 ( ^n -- n ) false [: over CS-TRIES nip ;] catch {: code:n :} drop @ code +"
      CHECK-QUIET-CANDIDATE! -1 T= ;

: RUN ( -- )
   T-RESET
   CS-SECTION-REPRODUCERS
   CS-SECTION-READS
   CS-SECTION-PROOF
   CS-SECTION-PROOF-PRECISION
   CS-SECTION-EDGES
   CS-SECTION-CALLEES
   CS-SECTION-ADMITS
   CS-SECTION-BUNDLES
   CS-SECTION-WIDTHS
   CS-SECTION-RESHAPE
   CS-SECTION-RUNTIME
   CS-SECTION-TICK
   CS-SECTION-JOINS
   CS-SECTION-LEFT
   CS-SECTION-CELLS
   CS-SECTION-OPEN
   CS-SECTION-SPLIT
   CS-SECTION-INPUTS
   CS-SECTION-FAULTS
   CS-SECTION-LOST
   CS-SECTION-GUARDS
   CS-SECTION-IMAGE
   T-REPORT ;

RUN

;package
