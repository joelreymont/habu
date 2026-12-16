\ hb-build.f - `hb-build --target wasm` run by its command line, each module it
\ writes validated by wasm-tools and run by bun (test/wasm/harness.f). A program
\ whose build status, output or trap is under test has its own build process; the
\ seven that only run to status 0 share one. test/wasm/device.f runs it, as does
\ `bin/hb --load test/wasm/hb-build.f` from the tree's root. The sources and
\ modules stay in the printed directory.
\
\ A generated program fails check k by an uncaught `k throw`: status 1 and throw
\ code k. In the module the seven share, OUT's letters name the program a failed
\ check ran in.

require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/test/assert.f
require src/arch/wasm/profile.f
require src/arch/wasm/leb.f
require test/wasm/harness.f
require src/lib/engine-candidate.f
require src/lib/time.f

package WASM-HB-BUILD-TEST
private

4096 constant CAP
CAP BUFFER: OUT
CAP BUFFER: ERR
variable ERR-U
PATH-CAP BUFFER: DIR
variable DIR-U
PATH-CAP BUFFER: SRC
variable SRC-U
PATH-CAP BUFFER: MOD
variable MOD-U

: SETUP ( -- )
   s" wasm-hb-build" FS:MKTEMP-DIR {: s:str :}
   s STR:DATA DIR s STR:LEN BYTE-COPY  s STR:LEN DIR-U !
   s" wasm hb-build: sources and modules in " type  DIR s STR:LEN >str type cr ;

: ARG+ ( str -- )  PROC-ARGV+ ;

: DRIVER ( -- n )
   ENGINE-CANDIDATE:PATH$  OUT CAP >LEN  ERR CAP >LEN  TIME:FOREVER
   RUN-ARGV-CAPTURE-OUTCOME PROCESS:ENDING>RC RC>N {: outu:len erru:len rc:n :}
   erru LEN>N ERR-U !
   rc ;

: SOURCE! ( str str -- )
   {: text:str name:str :}
   DIR DIR-U @ >str name SRC FS:JOIN-PATH SRC-U !
   SRC SRC-U @ >str text FS:WRITE-ALL ;

: START ( str -- )
   {: name:str :}
   DIR DIR-U @ >str name MOD FS:JOIN-PATH MOD-U !
   PROC-ARGV-RESET
   s" --load" ARG+  s" tools/hb-build.f" ARG+  s" --" ARG+ ;

: WASM+ ( -- )  s" --target" ARG+  s" wasm" ARG+ ;
: SRC+ ( -- )  SRC SRC-U @ >str ARG+ ;
: MOD+ ( -- )  s" -o" ARG+  MOD MOD-U @ >str ARG+ ;

\ The source's module at the name, by `hb-build --target wasm`; answers its exit status.
: BUILD ( str -- n )
   START  WASM+  SRC+  MOD+  DRIVER ;

\ The fixture's module at the name, by `hb-build --target wasm`; answers its exit status.
: FIXTURE-BUILD ( str str -- n )
   {: src:str name:str :}
   name START  WASM+  src ARG+  MOD+  DRIVER ;

\ `hb-build --engine --target wasm`, and `--repl --target wasm` of the source,
\ each writing to the name and answering its exit status.
: BUILD-ENGINE ( str -- n )
   START  s" --engine" ARG+  WASM+  MOD+  DRIVER ;

: BUILD-REPL ( str -- n )
   START  s" --repl" ARG+  WASM+  SRC+  MOD+  DRIVER ;

\ `hb-build --names` of the source to the name, for Wasm and for the host
\ target, each answering its exit status.
: BUILD-NAMES ( str -- n )
   START  WASM+  s" --names" ARG+  SRC+  MOD+  DRIVER ;

: BUILD-HOST-NAMES ( str -- n )
   START  s" --names" ARG+  SRC+  MOD+  DRIVER ;

: RAN ( -- n )
   MOD MOD-U @ >str WASM-HARNESS:VALID? TTRUE
   MOD MOD-U @ >str WASM-HARNESS:RUN ;


\ m.f, and a file of requires whose paths hold DIR, may outgrow SB-CAP: their
\ text is built here.
CAP BUFFER: TEXT
variable TEXT-U

: TEXT+ ( str -- )
   {: s:str :}
   TEXT-U @ s STR:LEN + CAP > if E-STR-CAPACITY throw then
   s STR:DATA TEXT TEXT-U @ + s STR:LEN BYTE-COPY  s STR:LEN TEXT-U +! ;

: REQUIRE+ ( str -- )
   {: name:str :}
   s" require " TEXT+  DIR DIR-U @ >str TEXT+  s" /" TEXT+  name TEXT+  S\" \n" TEXT+ ;


: EMIT-CASE ( -- )
   s" : MAIN ( -- ) 53 emit ;" s" emit.f" SOURCE!
   s" `53 emit` builds into a module that validates, runs to status 0 and prints 5" T-LABEL
   s" emit.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ s" 5" T$= ;

: EMITS! ( n str -- )
   {: reps:n name:str :}
   SB-RESET
   s" : MAIN ( -- ) " SB-APPEND  reps FMT:SB-U  s"  0 do 120 emit loop ;" SB-APPEND
   SB$ name SOURCE! ;

\ Every byte of the span is EMITS!'s x, 120.
: ALL-X? ( str -- bool )
   {: s:str :}
   s STR:LEN 0 ?do  s STR:DATA i + c@ 120 <> if false unloop exit then  loop
   true ;

\ Past twice OUT's first size: two growths, the second freeing a mapped run.
: FULL-CASE ( -- )
   WPROF:OUT-CAP 2 * 1+ s" full.f" EMITS!
   s" emit grows OUT and the harness receives every byte" T-LABEL
   s" full.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ STR:LEN WPROF:OUT-CAP 2 * 1+ T=
   WASM-HARNESS:OUT$ ALL-X? TTRUE ;

\ One write to descriptor 2 past ERR's first size: ERR grows and takes it whole;
\ one to descriptor 1 goes to OUT.
\ A die of more than 2^32 bytes asks for more ERR than memory32 holds.
: ERR-CASE ( -- )
   WPROF:ERR-CAP 1+ {: n:n :}
   SB-RESET
   n FMT:SB-U  s"  BUFFER: B : MAIN ( -- ) " SB-APPEND
   n FMT:SB-U  s"  0 do 120 B i + c! loop  2 B " SB-APPEND
   n FMT:SB-U  s"  >str write drop  1 B 1 >str write drop ;" SB-APPEND
   SB$ s" err.f" SOURCE!
   s" a write to descriptor 2 grows ERR, which receives every byte, and one to 1 goes to OUT" T-LABEL
   s" err.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:ERR$ STR:LEN n T=
   WASM-HARNESS:ERR$ ALL-X? TTRUE
   WASM-HARNESS:OUT$ s" x" T$=
   S\" : MAIN ( -- ) s\" x\" str> drop 1 32 lshift 1+ >str 1 die ;" s" huge.f" SOURCE!
   s" a die ERR cannot grow for traps and records STREAM-GROW at ERR's end past it" T-LABEL
   s" huge.wasm" BUILD 0 T=
   RAN 2 T=
   WASM-HARNESS:FAULT-KIND 111 T=
   WASM-HARNESS:FAULT-ADDR WPROF:ERR-BASE 1 32 lshift + 1+ T= ;


\ Package K at the name, its first test comparing 5 FACT with want.
: K! ( n str -- )
   {: want:n name:str :}
   SB-RESET
   S\" package K\nprivate\nvariable SEED\n9 SEED !\n" SB-APPEND
   S\" variable ACC\n8 BUFFER: SPOT\n" SB-APPEND
   S\" : FACT ( n -- n ) dup 1 > if dup 1 - recurse * else drop 1 then ;\n" SB-APPEND
   S\" : SUM-TO ( n -- n ) 0 swap 0 ?do i + loop ;\n" SB-APPEND
   S\" : BUMP ( n -- ) ACC @ + ACC ! ;\npublic\n: MAIN ( -- )\n   5 FACT " SB-APPEND
   want FMT:SB-U
   S\"  <> if 1 throw then\n   10 SUM-TO 45 <> if 2 throw then\n" SB-APPEND
   S\"    SEED @ 9 <> if 3 throw then\n" SB-APPEND
   S\"    0 ACC !  7 BUMP 8 BUMP  ACC @ 15 <> if 4 throw then\n" SB-APPEND
   S\"    65 SPOT c!  SPOT c@ 65 <> if 5 throw then\n" SB-APPEND
   S\"    [: 1 ;] drop ;\n;package\n" SB-APPEND
   SB$ name SOURCE! ;

: PROGRAM-CASES ( -- )
   121 s" k-bad.f" K!
   0 TEXT-U !  s" k-bad.f" REQUIRE+  S\" : MAIN ( -- ) K:MAIN ;\n" TEXT+
   TEXT TEXT-U @ >str s" k-fail.f" SOURCE!
   s" the same program with a failing first test throws 1" T-LABEL
   s" k-fail.wasm" BUILD 0 T=
   RAN 1 T=
   WASM-HARNESS:THROW-CODE 1 T= ;

false [if] \ off until dot habu-add-the-checks-a49d054d
: LOW-CASE ( -- )
   S\" package K private CAST: >BYTES ( n -- ^u8 ) public : MAIN ( -- ) 65 8 >BYTES c! ; ;package : MAIN ( -- ) K:MAIN ;"
   s" low.f" SOURCE!
   s" a c! below WPROF:CTX-BASE faults and throws E-MEMORY-FAULT" T-LABEL
   s" low.wasm" BUILD 0 T=
   RAN 1 T=
   WASM-HARNESS:THROW-CODE 110 T=
   WASM-HARNESS:FAULT-KIND WPROF:CRASH-RC T=
   WASM-HARNESS:FAULT-ADDR 8 T=
   SB-RESET
   S\" package K private CAST: >BYTES ( n -- ^u8 )\n" SB-APPEND
   S\" : LOW ( -- ) 65 8 >BYTES c! ;\npublic\n" SB-APPEND
   S\" : MAIN ( -- ) [: LOW ;] catch 110 <> if 1 >BYTES c@ drop then\n" SB-APPEND
   S\"    65536 map-anon drop {: p:^ :} p 65536 munmap drop p 65536 munmap drop ;\n" SB-APPEND
   S\" ;package\n: MAIN ( -- ) K:MAIN ;\n" SB-APPEND
   SB$ s" caught.f" SOURCE!
   s" a caught fault leaves no fault kind for a later trap that records none" T-LABEL
   s" caught.wasm" BUILD 0 T=
   RAN 2 T=
   WASM-HARNESS:FAULT-KIND 0 T=
   SB-RESET
   S\" package K private CAST: >BYTES ( n -- ^u8 )\n" SB-APPEND
   S\" : LOW ( -- ) 65 8 >BYTES c! ;\npublic\n" SB-APPEND
   S\" : MAIN ( -- ) [: LOW ;] [: [: 9 throw ;] catch drop ;] finally ;\n" SB-APPEND
   S\" ;package\n: MAIN ( -- ) K:MAIN ;\n" SB-APPEND
   SB$ s" finally.f" SOURCE!
   s" a finally body's fault stands after a cleanup that catches its own throw" T-LABEL
   s" finally.wasm" BUILD 0 T=
   RAN 1 T=
   WASM-HARNESS:THROW-CODE 110 T=
   WASM-HARNESS:FAULT-KIND WPROF:CRASH-RC T=
   WASM-HARNESS:FAULT-ADDR 8 T= ;
[then]


\ Package D in d.f: division, max, min, invert and rshift, atomics and views
\ through words whose operands are not literals at the call.
: D! ( -- )
   SB-RESET
   S\" package D\nprivate\nvariable CELL0\nvariable SPOT\n" SB-APPEND
   S\" : DIV ( n n -- n ) / ;\n: REM ( n n -- n ) mod ;\n: BIG ( n n -- n ) max ;\n" SB-APPEND
   S\" : MIN-N ( -- n ) 1 63 lshift ;\n: FAIL ( n -- ) throw ;\n" SB-APPEND
   S\" : SMALL ( n n -- n ) min ;\n: FLIP ( n -- n ) invert 3 rshift ;\npublic\n" SB-APPEND
   S\" : MAIN ( -- )\n   17 5 DIV 3 <> if 1 FAIL then  17 5 REM 2 <> if 2 FAIL then\n" SB-APPEND
   S\"    -17 5 DIV -3 <> if 3 FAIL then  -17 5 REM -2 <> if 4 FAIL then\n" SB-APPEND
   S\"    MIN-N -1 DIV MIN-N <> if 5 FAIL then  MIN-N -1 REM 0 <> if 6 FAIL then\n" SB-APPEND
   S\"    5 CELL0 atomic!  CELL0 @ 5 <> if 9 FAIL then\n" SB-APPEND
   S\"    5 9 CELL0 atomic-cas 5 <> if 10 FAIL then  CELL0 @ 9 <> if 11 FAIL then\n" SB-APPEND
   S\"    5 1 CELL0 atomic-cas 9 <> if 12 FAIL then  CELL0 @ 9 <> if 13 FAIL then\n" SB-APPEND
   S\"    4 CELL0 atomic-add 9 <> if 17 FAIL then  CELL0 @ 13 <> if 18 FAIL then\n" SB-APPEND
   S\"    -3 SPOT !  SPOT @ 7 BIG 7 <> if 7 FAIL then  7 SPOT @ BIG 7 <> if 8 FAIL then\n" SB-APPEND
   S\"    SPOT @ 7 SMALL -3 <> if 19 FAIL then\n" SB-APPEND
   S\"    5 SPOT !  SPOT @ FLIP $1FFFFFFFFFFFFFFF <> if 16 FAIL then\n" SB-APPEND
   S\"    77 SPOT !  SPOT byte-view c@ 77 <> if 14 FAIL then\n" SB-APPEND
   S\"    SPOT cell-view @ 77 <> if 15 FAIL then ;\n;package\n" SB-APPEND
   SB$ s" d.f" SOURCE! ;


\ The program f.f: float words through a word whose operands are not literals
\ at the call, and a double out of an if's two arms, printed by `f.` and `.`.
: F! ( -- )
   SB-RESET
   S\" : ADD ( r r -- r ) f+ ;\n: SUB ( r r -- r ) f- ;\n: MUL ( r r -- r ) f* ;\n" SB-APPEND
   S\" : DIV ( r r -- r ) f/ ;\n: ROOT ( r -- r ) fsqrt ;\n: FLIP ( r -- r ) fnegate ;\n" SB-APPEND
   S\" : SIZE ( r -- r ) fabs ;\n: LESS ( r r -- ) f< bool>n . ;\n" SB-APPEND
   S\" : MORE ( r r -- ) f> bool>n . ;\n: SAME ( r r -- ) f= bool>n . ;\n" SB-APPEND
   S\" : BELOW0 ( r -- ) f0< bool>n . ;\n: AT0 ( r -- ) f0= bool>n . ;\n" SB-APPEND
   S\" : FLOAT ( n -- r ) s>f ;\n: TRUNC ( r -- n ) f>s ;\n" SB-APPEND
   S\" : CHOOSE ( n -- r ) 0<> if 1.5 else 2.5 then ;\n" SB-APPEND
   S\" : BIG ( -- r ) 1000000000000000.0 dup MUL ;\n: MAIN ( -- )\n" SB-APPEND
   S\"    1.5 2.25 ADD f.  1.5 2.25 SUB f.  1.5 2.25 MUL f.  1.5 0.25 DIV f.\n" SB-APPEND
   S\"    2.0 ROOT f.  -4.0 ROOT dup TRUNC .  dup SAME\n   -2.5 FLIP f.  -2.5 SIZE f.\n" SB-APPEND
   S\"    1.0 2.0 LESS  2.0 1.0 LESS  2.0 1.0 MORE  1.0 2.0 MORE  1.0 1.0 SAME  1.0 2.0 SAME\n" SB-APPEND
   S\"    0.0 FLIP BELOW0  0.0 BELOW0  -1.0 BELOW0  0.0 FLIP AT0  0.0 AT0  -1.0 AT0\n" SB-APPEND
   S\"    -7 FLOAT f.  2.9 TRUNC .  -2.9 TRUNC .  BIG TRUNC .  BIG FLIP TRUNC .\n" SB-APPEND
   S\"    1 CHOOSE f.  0 CHOOSE f. ;\n" SB-APPEND
   SB$ s" f.f" SOURCE! ;

\ What F!'s MAIN prints on the host: the square root of -4 is a NaN, which
\ truncates to 0 and equals nothing; 1e30 and -1e30 truncate to MAX-N and MIN-N.
: F-HOST$ ( -- str )
   SB-RESET
   S\" 3.750000\n-0.750000\n3.375000\n6.000000\n1.414213\n0\n0\n2.500000\n2.500000\n" SB-APPEND
   S\" -1\n0\n-1\n0\n-1\n0\n0\n0\n-1\n-1\n-1\n0\n" SB-APPEND
   S\" -7.000000\n2\n-2\n9223372036854775807\n-9223372036854775808\n" SB-APPEND
   S\" 1.500000\n2.500000\n" SB-APPEND
   SB$ ;

: FLOAT-CASE ( -- )
   F!
   s" the float words build into a module that prints what the host prints" T-LABEL
   s" f.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ F-HOST$ T$= ;


\ The program loops.f: +loop up, down and not entered, j, r@, leave, until and again.
: LOOPS! ( -- )
   SB-RESET
   S\" : STEP3 ( -- n ) 0 10 0 ?do i + 3 +loop ;\n: DOWN ( -- n ) 0 0 5 ?do i + -1 +loop ;\n" SB-APPEND
   S\" : NONE ( -- n ) 0 5 5 ?do i + 1 +loop ;\n" SB-APPEND
   S\" : OUTER ( -- n ) 0 3 0 do 4 0 do j + loop loop ;\n: PEEK ( n -- n ) >r r@ r> + ;\n" SB-APPEND
   S\" : QUIT5 ( -- n ) 0 10 0 do i 5 = if leave then 1 + loop ;\n" SB-APPEND
   S\" : UNTIL3 ( -- n ) 0 begin 1 + dup 3 = until ;\n" SB-APPEND
   S\" : AGAIN4 ( -- n ) 0 begin 1 + dup 4 = if exit then again ;\n" SB-APPEND
   S\" : MAIN ( -- ) STEP3 . DOWN . NONE . OUTER . 7 PEEK . QUIT5 . UNTIL3 . AGAIN4 . ;\n" SB-APPEND
   SB$ s" loops.f" SOURCE! ;

: LOOPS-HOST$ ( -- str )  S\" 18\n15\n0\n12\n14\n5\n3\n4\n" ;

: LOOP-CASE ( -- )
   LOOPS!
   s" +loop up, down and not entered, j, r@, leave, until and again print what the host prints" T-LABEL
   s" loops.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ LOOPS-HOST$ T$= ;


\ The program sha.f prints the SHA-256 of "abc", of FIPS 180's two-block message
\ and of 200 a's, whose first three blocks SHA256-FEED compresses.
: SHA! ( -- )
   SB-RESET
   S\" require src/core/sha256.f\nSHA256-CTX-BYTES BUFFER: CTX\n32 BUFFER: DG\n" SB-APPEND
   S\" 64 BUFFER: HX\n200 BUFFER: AS\n" SB-APPEND
   S\" : SHOW ( str -- ) {: s:str :} CTX s DG SHA256-IN  DG HX SHA256>HEX  HX 64 >str type cr ;\n" SB-APPEND
   S\" : MAIN ( -- ) s\" abc\" SHOW\n" SB-APPEND
   S\"    s\" abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq\" SHOW\n" SB-APPEND
   S\"    200 0 do 97 AS i + c! loop  AS 200 >str SHOW ;\n" SB-APPEND
   SB$ s" sha.f" SOURCE! ;

: SHA-HOST$ ( -- str )
   SB-RESET
   S\" ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad\n" SB-APPEND
   S\" 248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1\n" SB-APPEND
   S\" c2a908d98f5df987ade41b5fce213067efbcc21ef2240212a41e54b5e7c28ae5\n" SB-APPEND
   SB$ ;

\ Guards a program that hashes with SHA-256: a module's sha256-blocks compresses no block, so
\ SHA-BLOCK compresses them all.
: SHA-CASE ( -- )
   SHA!
   s" a program that hashes with SHA-256 builds into a module that prints the host's digests" T-LABEL
   s" sha.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ SHA-HOST$ T$= ;


\ The program arena.f prints a new arena's PEAK, then its PEAK after two
\ requests of 40000 bytes, the second past the first chunk's room.
: ARENA! ( -- )
   SB-RESET
   S\" require src/lib/arena.f\n: MAIN ( -- ) ARENA:NEW {: a:^ARENA:arena :}\n" SB-APPEND
   S\"    a ARENA:PEAK .  a 40000 ARENA:ALLOC 2drop  a 40000 ARENA:ALLOC 2drop\n" SB-APPEND
   S\"    a ARENA:PEAK .  a ARENA:RELEASE ;\n" SB-APPEND
   SB$ s" arena.f" SOURCE! ;

\ Wasm maps 64 KiB pages: the first chunk is one, and the second request is
\ mapped alone in another.
: ARENA-CASE ( -- )
   ARENA!
   s" an arena's PEAK counts the whole 64 KiB pages a module maps" T-LABEL
   s" arena.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ S\" 65536\n131072\n" T$= ;


\ The program nan.f prints 1 for each answer that is a NaN, unequal to itself:
\ a made NaN, then a NaN operand on the left, on the right, both, and under a
\ unary word. An operation that makes a NaN answers a quiet NaN whose sign and
\ payload are the target's, and a NaN operand gives a NaN, which one the
\ target's (docs/xcomp.md "The NaN an operation makes"), so no bits are checked.
: NAN! ( -- )
   SB-RESET
   S\" package N\nprivate\nCAST: >FLOAT ( n -- r )\n" SB-APPEND
   S\" : NAN ( r -- n ) dup f= if 0 else 1 then ;\n" SB-APPEND
   S\" : ADD ( r r -- r ) f+ ;\n: MUL ( r r -- r ) f* ;\n: ROOT ( r -- r ) fsqrt ;\n" SB-APPEND
   S\" : ODD ( n -- r ) $7FF8000000000000 + >FLOAT ;\npublic\n: MAIN ( -- )\n" SB-APPEND
   S\"    -4.0 ROOT NAN .\n" SB-APPEND
   S\"    1 ODD 1.5 ADD NAN .  1.5 2 ODD ADD NAN .  1 ODD 2 ODD MUL NAN .\n" SB-APPEND
   S\"    1 ODD ROOT NAN . ;\n;package\n: MAIN ( -- ) N:MAIN ;\n" SB-APPEND
   SB$ s" nan.f" SOURCE! ;

: NAN-CASE ( -- )
   NAN!
   s" a made NaN and every answer with a NaN operand is a NaN" T-LABEL
   s" nan.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ S\" 1\n1\n1\n1\n1\n" T$= ;


\ Package M in m.f: map-anon and munmap through words.
: M! ( -- )
   0 TEXT-U !
   S\" package M\nprivate\nCAST: >N ( ^u8 -- n )\n" TEXT+
   S\" : FAIL ( n -- ) throw ;\n" TEXT+
   S\" : CHECK ( bool n -- ) swap if drop else FAIL then ;\n: ONE-PAGE ( -- n ) 65536 ;\n" TEXT+
   S\" : MAP ( n -- ^u8 n ) map-anon ;\n: UNMAP ( ^u8 n -- n ) munmap ;\n" TEXT+
   S\" : AT ( ^u8 n -- bool ) swap >N swap = ;\n" TEXT+
   S\" : ALIGNED ( ^u8 -- bool ) >N 65535 and 0= ;\n" TEXT+
   S\" : FRESH ( n n -- ^u8 ) {: u:n k:n :} u MAP 0= k CHECK ;\n" TEXT+
   S\" : FREE-RUN ( ^u8 n n -- ) {: k:n :} UNMAP 0= k CHECK ;\n" TEXT+
   S\" : TWO ( -- ^u8 )\n   ONE-PAGE 1 FRESH {: a:^ :}  ONE-PAGE 2 FRESH {: b:^ :}\n" TEXT+
   S\"    a >N b >N <> 3 CHECK  a ALIGNED 4 CHECK  b ALIGNED 5 CHECK\n" TEXT+
   S\"    a c@ 0= 6 CHECK  b 65535 + c@ 0= 7 CHECK  b ONE-PAGE 8 FREE-RUN  a ;\n" TEXT+
   S\" : REUSE ( ^u8 -- )\n   {: a:^ :}  99 a 100 + c!  a ONE-PAGE 9 FREE-RUN\n" TEXT+
   S\"    ONE-PAGE 10 FRESH {: c:^ :}  c a >N AT 11 CHECK  c 100 + c@ 0= 12 CHECK\n" TEXT+
   S\"    c ONE-PAGE 13 FREE-RUN ;\n" TEXT+
   S\" : JOIN ( -- )\n   ONE-PAGE 14 FRESH {: d:^ :}  ONE-PAGE 15 FRESH {: e:^ :}\n" TEXT+
   S\"    ONE-PAGE 16 FRESH {: f:^ :}\n" TEXT+
   S\"    e d >N ONE-PAGE + AT 17 CHECK  f d >N ONE-PAGE 2 * + AT 18 CHECK\n" TEXT+
   S\"    d ONE-PAGE 19 FREE-RUN  f ONE-PAGE 20 FREE-RUN  e ONE-PAGE 21 FREE-RUN\n" TEXT+
   S\"    ONE-PAGE 3 * 22 FRESH {: g:^ :}  g d >N AT 23 CHECK  g ONE-PAGE 3 * 24 FREE-RUN\n" TEXT+
   S\"    ONE-PAGE 2 * 25 FRESH {: h:^ :}  h d >N AT 26 CHECK\n" TEXT+
   S\"    ONE-PAGE 27 FRESH {: t:^ :}  t d >N ONE-PAGE 2 * + AT 28 CHECK\n" TEXT+
   S\"    h ONE-PAGE 2 * 29 FREE-RUN  t ONE-PAGE 30 FREE-RUN ;\n" TEXT+
   S\" : REJECTIONS ( -- )\n   0 MAP -1 = 31 CHECK  0 AT 32 CHECK\n" TEXT+
   S\"    ONE-PAGE 33 FRESH {: p:^ :}  p 1 + ONE-PAGE UNMAP -1 = 34 CHECK  p ONE-PAGE 35 FREE-RUN\n" TEXT+
   S\"    NULL-PTR ONE-PAGE UNMAP -1 = 36 CHECK\n" TEXT+
   S\"    ONE-PAGE 37 FRESH {: q:^ :}  q ONE-PAGE 38 FREE-RUN  NULL-PTR ONE-PAGE UNMAP -1 = 39 CHECK\n" TEXT+
   S\"    ONE-PAGE 40 FRESH {: w:^ :}  w q >N AT 41 CHECK  w ONE-PAGE 42 FREE-RUN\n" TEXT+
   S\"    -1 MAP -1 = 43 CHECK  0 AT 44 CHECK  1 32 lshift 1 + MAP -1 = 45 CHECK  0 AT 46 CHECK\n" TEXT+
   S\"    1 32 lshift MAP -1 = 47 CHECK  0 AT 48 CHECK\n" TEXT+
   S\"    ONE-PAGE 49 FRESH {: z:^ :}  z 0 UNMAP -1 = 50 CHECK  z ONE-PAGE 51 FREE-RUN ;\n" TEXT+
   S\" public\n: MAIN ( -- ) TWO REUSE JOIN REJECTIONS ;\n;package\n" TEXT+
   TEXT TEXT-U @ >str s" m.f" SOURCE! ;

: TWICE-CASE ( -- )
   S\" : MAIN ( -- ) 65536 map-anon . {: p:^ :} p 65536 munmap . p 65536 munmap . ;"
   s" twice.f" SOURCE!
   s" a run unmapped twice traps after both earlier answers" T-LABEL
   s" twice.wasm" BUILD 0 T=
   RAN 2 T=
   WASM-HARNESS:OUT$ S\" 0\n0\n" T$= ;

: DEFER-CASE ( -- )
   S\" defer HOOK ( n -- n )\n: TWICE ( n -- n ) 2 * ;\n: SET ( -- ) [: TWICE ;] is HOOK ;\nSET\n: MAIN ( -- ) 3 HOOK .  [: 1 + ;] is HOOK  3 HOOK . ;"
   s" defer.f" SOURCE!
   s" a defer set while building and again while running calls each word it holds" T-LABEL
   s" defer.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ S\" 6\n4\n" T$= ;

: DOES-CASE ( -- )
   S\" require src/lib/span.f\n8 SPAN-BUFFER: B\n: MK ( n -- ) create , does> ( -- n ) @ ;\n5 MK FIVE\n: MAIN ( -- ) B SPAN:LEN .  FIVE . ;"
   s" does.f" SOURCE!
   s" a created word's does> clause runs in a Wasm module: B and FIVE print what the host prints" T-LABEL
   s" does.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ S\" 8\n5\n" T$=
   SB-RESET
   S\" package ADV\nprivate\nTYPED-VARIABLE ACTION [ ^n -- ]\nCAST: CLAUSE ( xt -- [ ^n -- ] )\npublic\n" SB-APPEND
   S\" : MAKER ( -- ) create 0 , does> ( -- ) drop ;\n: MAIN ( -- ) ACTION @ drop ;\n" SB-APPEND
   S\" ' MAKER;does CLAUSE ACTION !\n;package\n: MAIN ( -- ) ADV:MAIN ;\n" SB-APPEND
   SB$ s" clause-cell.f" SOURCE!
   s" a cell naming a does> clause places a definer no live word reaches, and its module runs to status 0" T-LABEL
   s" clause-cell.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ s" " T$= ;


: ERR-HAS ( str -- )
   {: s:str :}
   ERR ERR-U @ >str s STR:CONTAINS? TTRUE ;

: NO-MODULE ( -- )  MOD MOD-U @ >str FS:EXISTS? TFALSE ;

\ The build to the name stops with 70 and no module, rejecting the token at the
\ place with the label, as the program spells it: no `= word:` note.
: ENTRY-AT-LOAD ( str str str -- )
   {: name:str at:str label:str :}
   name BUILD 70 T=
   s" error[E-ENTRY-AT-LOAD]: a build runs `MAIN` at start; this top-level call would also run it while the build loads" ERR-HAS
   at ERR-HAS  label ERR-HAS
   ERR ERR-U @ >str s" = word:" STR:CONTAINS? TFALSE
   NO-MODULE ;

\ The build to the name stops with 70 and no module, rejecting DEF's does>
\ clause at the place.
: DOES-ENTRY ( str str -- ) {: name:str at:str :}
   name BUILD 70 T=
   s" error[E-ENTRY-AT-LOAD]: the `does>` clause of `DEF` may run the entry `MAIN`" ERR-HAS
   at ERR-HAS  s" ^^^^ ends a clause that may run the entry" ERR-HAS
   s" help: a word it creates may run while the build loads; keep `MAIN` out of the clause and let `MAIN` call the words it creates" ERR-HAS
   NO-MODULE ;

: REJECTION-CASES ( -- )
   s" : B ( -- n ) dbase@ 8 + ; : MAIN ( -- ) here drop align B drop ;" s" kernel.f" SOURCE!
   s" kernel words with no routine, one a copy word reads too, are each rejected by name with 70 and no module" T-LABEL
   s" kernel.wasm" BUILD 70 T=
   s" error[E-WASM-NO-KERNEL-WORD]: the program reaches `here`" ERR-HAS
   s" error[E-WASM-NO-KERNEL-WORD]: the program reaches `align`" ERR-HAS
   s" error[E-WASM-NO-KERNEL-WORD]: the program reaches `dbase@`" ERR-HAS
   NO-MODULE
   s" : MAIN ( -- ) 1 ;" s" unchecked.f" SOURCE!
   s" an unchecked MAIN is rejected with 70 and no module" T-LABEL
   s" unchecked.wasm" BUILD 70 T=
   s" error[E-MISMATCH]" ERR-HAS
   s" unchecked.f:1:15" ERR-HAS
   NO-MODULE
   s" require src/lib/span.f : MAIN ( -- ) 8 SPAN-BUFFER: ;" s" reached-definer.f" SOURCE!
   s" a definer MAIN reaches is rejected with 70 and no module" T-LABEL
   s" reached-definer.wasm" BUILD 70 T=
   s" error[E-CANNOT-RUN-STRIPPED]: `SPAN-BUFFER:` calls `create`" ERR-HAS
   NO-MODULE
   s" : MAIN ( n -- ) drop ;" s" cells.f" SOURCE!
   s" a MAIN that takes a cell is rejected at its effect with 70 and no module" T-LABEL
   s" cells.wasm" BUILD 70 T=
   s" error[E-MISMATCH]: the entry `MAIN` must be ( -- ); it declares ( n -- )" ERR-HAS
   s" cells.f:1:8" ERR-HAS
   NO-MODULE
   s" : HELPER ( -- ) ;" s" no-main.f" SOURCE!
   s" a program with no MAIN is rejected by name with 70 and no module" T-LABEL
   s" no-main.wasm" BUILD 70 T=
   s" error[E-NO-ENTRY]: the program defines no `MAIN`" ERR-HAS
   s" no-main.f" ERR-HAS
   NO-MODULE
   S\" : MAIN ( -- ) .\" x\" ;\nMAIN\n" s" run-main.f" SOURCE!
   s" a top-level call of MAIN is rejected at the call with 70 and no module" T-LABEL
   s" run-main.wasm" s" run-main.f:2:1" s" ^^^^ runs the entry at build time" ENTRY-AT-LOAD
   S\" : MAIN ( -- ) .\" x\" ;\n: GO ( -- ) MAIN ;\nGO\n" s" go-main.f" SOURCE!
   s" a top-level call of a word that calls MAIN is rejected at the call" T-LABEL
   s" go-main.wasm" s" go-main.f:3:1" s" `GO` may run the entry at build time" ENTRY-AT-LOAD
   S\" : MAIN ( -- ) .\" x\" ;\n' MAIN execute\n" s" exec-main.f" SOURCE!
   s" a top-level execute of MAIN's tick is rejected at the execute" T-LABEL
   s" exec-main.wasm" s" exec-main.f:2:8" s" `execute` may run the entry at build time" ENTRY-AT-LOAD
   S\" : MAIN ( -- ) .\" x\" ;\n' MAIN catch drop\n" s" catch-main.f" SOURCE!
   s" a top-level catch of MAIN's tick is rejected at the catch" T-LABEL
   s" catch-main.wasm" s" catch-main.f:2:8" s" `catch` may run the entry at build time" ENTRY-AT-LOAD
   S\" : MAIN ( -- ) .\" x\" ;\npackage P\npublic\nEXPORT MAIN\n;package\nP:MAIN\n"
   s" export-main.f" SOURCE!
   s" a top-level call of MAIN's re-export is rejected at the call" T-LABEL
   s" export-main.wasm" s" export-main.f:6:1" s" `P:MAIN` may run the entry at build time" ENTRY-AT-LOAD
   S\" : MAIN ( -- ) .\" x\" ;\ndefer D ( -- )\n: BIND ( -- ) [: MAIN ;] is D ;\nBIND\nD\n"
   s" defer-main.f" SOURCE!
   s" a top-level call of a word that keeps MAIN in a defer is rejected at the call" T-LABEL
   s" defer-main.wasm" s" defer-main.f:4:1" s" `BIND` may run the entry at build time" ENTRY-AT-LOAD
   S\" : MAIN ( -- ) .\" x\" ;\nTYPED-VARIABLE H [ -- ]\n: INIT ( -- ) ['] MAIN H ! ;\n: Q ( -- [ -- ] ) ['] MAIN ;\n"
   s" keep-main.f" SOURCE!
   s" a body that keeps MAIN in a cell or returns it builds and prints x" T-LABEL
   s" keep-main.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ s" x" T$=
   S\" : MAIN ( -- ) .\" x\" ;\n: Q [: MAIN ;] ;\n" s" quote-main.f" SOURCE!
   s" a body with no signature that returns a quotation of MAIN builds and prints x" T-LABEL
   s" quote-main.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ s" x" T$=
   S\" : MAIN ( -- ) .\" x\" ;\n: Q [: MAIN ;] ;\nQ execute\n" s" quote-exec.f" SOURCE!
   s" a top-level execute of the quotation of MAIN a body returns is rejected at the execute" T-LABEL
   s" quote-exec.wasm" s" quote-exec.f:3:3" s" `execute` may run the entry at build time" ENTRY-AT-LOAD
   S\" : MAIN ( -- ) .\" x\" ;\nTYPED-VARIABLE H [ -- ]\n: INIT ( -- ) ['] MAIN H ! ;\nINIT\n"
   s" init-main.f" SOURCE!
   s" a top-level call of a word that keeps MAIN in a cell is rejected at the call" T-LABEL
   s" init-main.wasm" s" init-main.f:4:1" s" `INIT` may run the entry at build time" ENTRY-AT-LOAD
   S\" : MAIN ( -- ) .\" x\" ;\n: L ( n -- ) [: ;] swap 0 ?do dup execute drop [: MAIN ;] loop drop ;\n2 L\n"
   s" loop-main.f" SOURCE!
   s" a top-level call of a word whose loop carries MAIN to its next pass is rejected at the call" T-LABEL
   s" loop-main.wasm" s" loop-main.f:3:3" s" `L` may run the entry at build time" ENTRY-AT-LOAD
   S\" : MAIN ( -- ) .\" x\" ;\n: IM ( -- ) MAIN ; immediate\n: F ( -- ) IM ;\n"
   s" imm-main.f" SOURCE!
   s" an immediate word that runs MAIN is rejected where a definition calls it" T-LABEL
   s" imm-main.wasm" BUILD 70 T=
   s" error[E-ENTRY-AT-LOAD]: `IM` may run the entry `MAIN` while the build loads" ERR-HAS
   s" imm-main.f:3:12" ERR-HAS  s" ^^ may run the entry" ERR-HAS
   NO-MODULE
   S\" : MAIN ( -- ) s\" [main]\" type cr ; immediate\nMAIN\n" s" imm-entry.f" SOURCE!
   s" a top-level call of an immediate MAIN is rejected at the call" T-LABEL
   s" imm-entry.wasm" s" imm-entry.f:2:1" s" ^^^^ runs the entry at build time" ENTRY-AT-LOAD
   S\" : MAIN ( -- ) s\" [main]\" type cr ; immediate\n: F ( -- ) MAIN ;\n"
   s" imm-entry-call.f" SOURCE!
   s" an immediate MAIN called inside a definition is rejected at the call" T-LABEL
   s" imm-entry-call.wasm" BUILD 70 T=
   s" error[E-ENTRY-AT-LOAD]: `MAIN` is the entry; immediate, it runs while the definition compiles"
   ERR-HAS
   s" imm-entry-call.f:2:12" ERR-HAS  s" ^^^^ runs the entry" ERR-HAS
   s" help: drop `immediate` from `MAIN`" ERR-HAS
   NO-MODULE
   S\" : MAIN ( -- ) .\" x\" ;\nTYPED-VARIABLE H [ -- ]\n: INIT ( -- ) [: parse-name drop MAIN ;] H ! ;\n"
   s" mixed-main.f" SOURCE!
   s" a kept quotation that runs MAIN and parses is rejected naming parses only" T-LABEL
   s" mixed-main.wasm" BUILD 70 T=
   s" error[E-MISMATCH]" ERR-HAS
   s" mixed-main.f:3:44" ERR-HAS
   s" help: state `parses` in the type that keeps it, or keep a word without `parses`" ERR-HAS
   NO-MODULE
   S\" : MAIN ( -- ) .\" x\" ;\n' MAIN drop\n: GO ( -- ) MAIN ;\n" s" main-ticked.f" SOURCE!
   s" a tick of MAIN and a body that calls it build and print x" T-LABEL
   s" main-ticked.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ s" x" T$=
   S\" : MAIN ( -- ) .\" x\" ;\n: GO ( -- ) MAIN ;\n" s" warm-a.f" SOURCE!
   S\" require warm-a.f\n" s" warm-l.f" SOURCE!
   S\" require warm-a.f\nrequire warm-l.f\n" s" warm-main.f" SOURCE!
   s" a reused file's word that calls MAIN keeps the fact in the next build" T-LABEL
   s" warm-main.wasm" BUILD 0 T=
   S\" require warm-a.f\nGO\n" s" warm-l.f" SOURCE!
   S\" require warm-a.f\nrequire warm-l.f\n" s" warm-main.f" SOURCE!
   s" warm-again.wasm" s" warm-l.f:2:1" s" `GO` may run the entry at build time" ENTRY-AT-LOAD
   S\" : REAL ( -- ) .\" x\" ;\ndefer MAIN ( -- )\n: BIND ( -- ) ['] REAL is MAIN ;\nBIND\nMAIN\n"
   s" defer-entry.f" SOURCE!
   s" a top-level call of a defer MAIN is rejected at the call" T-LABEL
   s" defer-entry.wasm" s" defer-entry.f:5:1" s" ^^^^ runs the entry at build time" ENTRY-AT-LOAD
   S\" : PRINTER ( -- ) create does> ( -- ) drop .\" x\" ;\nPRINTER MAIN\nMAIN\n"
   s" created-entry.f" SOURCE!
   s" a top-level call of a created MAIN is rejected at the call" T-LABEL
   s" created-entry.wasm" s" created-entry.f:3:1" s" ^^^^ runs the entry at build time" ENTRY-AT-LOAD
   S\" : MAIN ( -- ) .\" x\" ;\n: DEF ( -- ) create does> ( -- ) drop MAIN ;\nDEF X\n"
   s" does-uncalled.f" SOURCE!
   s" a does> clause that runs MAIN is rejected with no top-level call of its word" T-LABEL
   s" does-uncalled.wasm" s" does-uncalled.f:2:39" DOES-ENTRY
   S\" package P\nglobal\n: MAIN ( -- ) .\" x\" ;\n;package\nMAIN\n" s" global-entry.f" SOURCE!
   s" a top-level call of a MAIN from a package's global section is rejected at the call" T-LABEL
   s" global-entry.wasm" s" global-entry.f:5:1" s" ^^^^ runs the entry at build time" ENTRY-AT-LOAD
   S\" package P\nglobal\n: MAIN ( n -- ) drop ;\n;package\n" s" global-cells.f" SOURCE!
   s" a package's global MAIN that takes a cell is rejected at its effect" T-LABEL
   s" global-cells.wasm" BUILD 70 T=
   s" error[E-MISMATCH]: the entry `MAIN` must be ( -- ); it declares ( n -- )" ERR-HAS
   s" global-cells.f:3:8" ERR-HAS
   NO-MODULE
   s" require src/lib/fs.f" s" native-only.f" SOURCE!
   s" a file that does not build for Wasm stops its load with 70 and no module" T-LABEL
   s" native-only.wasm" BUILD 70 T=
   s" error[E-TARGET]: this file does not build for wasm" ERR-HAS
   s" src/lib/os-file.f:" ERR-HAS
   NO-MODULE
   s" : MAIN ( -- ) ;" s" unwritten.f" SOURCE!
   s" an output path in a missing directory is rejected with 64 and no module" T-LABEL
   s" missing/unwritten.wasm" BUILD 64 T=
   s" hb-build: no such output directory" ERR-HAS
   NO-MODULE
   s" an engine build for Wasm is rejected with 64 and no module" T-LABEL
   s" engine.wasm" BUILD-ENGINE 64 T=
   s" error[E-BUILD-USAGE]: a wasm target builds a program, not an engine or a REPL" ERR-HAS
   s" help: drop `--engine` / `--repl` to build a wasm program" ERR-HAS
   NO-MODULE
   s" : MAIN ( -- ) ;" s" repl.f" SOURCE!
   s" a REPL build for Wasm is rejected with 64 and no module" T-LABEL
   s" repl.wasm" BUILD-REPL 64 T=
   s" error[E-BUILD-USAGE]: a wasm target builds a program, not an engine or a REPL" ERR-HAS
   s" help: drop `--engine` / `--repl` to build a wasm program" ERR-HAS
   NO-MODULE ;

\ A build exits 0 where a target word is only named and rejects one top level runs, a linked file's by its
\ name: target-named.f's build wrote target-tail.f's object, which target-run.f's links. Two builds, since a
\ rejected build ends its hb.
: TARGET-CASE ( -- )
   s" a build that names target words and runs none exits 0" T-LABEL
   s" test/fixtures/file-objects/target-named.f" s" target-named.wasm" FIXTURE-BUILD 0 T=
   s" a top-level run of linked FO-TAIL is rejected by name on target-run.f's line 8 with 70 and no module"
      T-LABEL
   s" test/fixtures/file-objects/target-run.f" s" target-run.wasm" FIXTURE-BUILD 70 T=
   s" error[E-TARGET-WORD]: a build cannot run target word `FO-TAIL`" ERR-HAS
   s" test/fixtures/file-objects/target-run.f:8:" ERR-HAS
   NO-MODULE ;


\ Package X in execute.f: execute of a named word's xt, of a quotation and of a
\ quotation kept in a variable.
: X! ( -- )
   SB-RESET
   S\" package X\nprivate\n" SB-APPEND
   S\" TYPED-VARIABLE HOOK [ n -- n ]\n: DOUBLE ( n -- n ) 2 * ;\npublic\n" SB-APPEND
   S\" : MAIN ( -- )\n   3 ['] DOUBLE execute 6 <> if 1 throw then\n" SB-APPEND
   S\"    4 [: 1 + ;] execute 5 <> if 2 throw then\n" SB-APPEND
   S\"    [: 10 * ;] HOOK !  7 HOOK @ execute 70 <> if 3 throw then ;\n" SB-APPEND
   S\" ;package\n" SB-APPEND
   SB$ s" execute.f" SOURCE! ;

: THROW-CASES ( -- )
   s" : MAIN ( -- ) 9 throw ;" s" throw.f" SOURCE!
   s" an uncaught `9 throw` ends run with status 1 and throw-code 9" T-LABEL
   s" throw.wasm" BUILD 0 T=
   RAN 1 T=
   WASM-HARNESS:THROW-CODE 9 T= ;

false [if] \ off until dot habu-add-the-checks-a49d054d
: THROW-ZERO-CASE ( -- )
   s" : MAIN ( -- ) 0 throw ;" s" throw-zero.f" SOURCE!
   s" `0 throw` ends run with status 1 and throw-code ENGINE-ERROR:THROW-ZERO" T-LABEL
   s" throw-zero.wasm" BUILD 0 T=
   RAN 1 T=
   WASM-HARNESS:THROW-CODE ENGINE-ERROR:THROW-ZERO T= ;

\ A line of catch.f's MAIN, after FIVE.
: CATCH-ZERO+ ( -- )
   S\" [: 0 throw ;] catch 109 4 WANT\n" SB-APPEND ;
[then]

\ run.mjs shows ERR after a trap but not the throw code, which it prints only
\ for status 1.
: DIE-CASE ( -- )
   S\" : MAIN ( -- ) s\" boom\" 3 die ;" s" die.f" SOURCE!
   s" die writes its message to ERR and traps" T-LABEL
   s" die.wasm" BUILD 0 T=
   RAN 2 T=
   WASM-HARNESS:OUT$ STR:LEN 0 T=
   WASM-HARNESS:ERR$ S\" boom\n" T$= ;


\ Package C in catch.f: catch, finally and the depths a caught throw restores,
\ which LEAK and LEAK-R overflow without.
: CATCH! ( -- )
   SB-RESET
   S\" package C\nprivate\nvariable DONE\n" SB-APPEND
   S\" : FAIL ( n -- ) throw ;\n" SB-APPEND
   S\" : WANT ( n n n -- ) {: a:n b:n k:n :} a b <> if k FAIL then ;\n" SB-APPEND
   S\" : DEEP ( -- ) 11 throw ;\n: MID ( -- ) DEEP ;\n: CLEAN ( -- ) 1 DONE ! ;\n" SB-APPEND
   S\" : FIVE ( -- ) 4 [: 1 + ;] catch 0= if 5 3 WANT else drop 2 FAIL then ;\n" SB-APPEND
   S\" : LEAK ( -- ) 100000 0 do [: 10 0 do 1 throw loop ;] catch drop loop ;\n" SB-APPEND
   S\" : LEAK-R ( -- ) 100000 0 do [: 5 >r 1 throw ;] catch drop loop ;\n" SB-APPEND
   S\" : NEST ( -- n ) 0 3 0 do 4 0 do 1 + loop loop ;\n: PARK ( n -- n ) >r 1 r> + ;\n" SB-APPEND
   \ MAIN's lines go unindented to keep the text within SB-CAP.
   S\" public\n: MAIN ( -- )\n" SB-APPEND
   S\" [: 7 throw ;] catch 7 1 WANT  FIVE\n" SB-APPEND
   S\" 1 2 [: MID ;] catch 11 5 WANT  2 6 WANT  1 7 WANT\n" SB-APPEND
   S\" LEAK  LEAK-R  NEST 12 8 WANT  6 PARK 7 9 WANT\n" SB-APPEND
   S\" [: 42 ;] [: CLEAN ;] finally 42 10 WANT  DONE @ 1 11 WANT\n" SB-APPEND
   S\" 0 DONE !  [: [: 7 throw ;] [: CLEAN ;] finally ;] catch 7 12 WANT\n" SB-APPEND
   S\" DONE @ 1 13 WANT  [: [: 7 throw ;] [: 8 throw ;] finally ;] catch 7 14 WANT\n" SB-APPEND
   S\" [: [: 7 throw ;] [: [: 9 throw ;] catch drop ;] finally ;] catch 7 15 WANT ;\n" SB-APPEND
   S\" ;package\n" SB-APPEND
   SB$ s" catch.f" SOURCE! ;


\ An overrun traps on its own access, leaving OUT as it was; bun's call stack
\ running out first would end the run with a RangeError.
: OVERRUN ( -- )
   WASM-HARNESS:OUT$ s" m" T$=
   WASM-HARNESS:TRAP$ s" RuntimeError: Out of bounds memory access" STR:STARTS-WITH? TTRUE ;

\ The frames are wide: a recursion of one cell a level exhausts bun's call
\ stack before a 64 KiB region.
: BOUNDS-CASES ( -- )
   SB-RESET
   S\" : P8 ( n -- n n n n n n n n n ) dup dup dup dup dup dup dup dup ;\n" SB-APPEND
   S\" : D8 ( n n n n n n n n -- ) 2drop 2drop 2drop 2drop ;\n" SB-APPEND
   S\" : DEEP ( n -- ) P8 P8 P8 P8 recurse D8 D8 D8 D8 ;\n: MAIN ( -- ) s\" m\" type 0 DEEP ;\n" SB-APPEND
   SB$ s" sdata.f" SOURCE!
   s" a data stack past its region traps on the access past it" T-LABEL
   s" sdata.wasm" BUILD 0 T=
   RAN 2 T=
   OVERRUN
   SB-RESET
   S\" : DEEP ( n -- ) dup >r dup >r dup >r dup >r dup >r dup >r dup >r dup >r " SB-APPEND
   S\" dup >r dup >r dup >r dup >r dup >r dup >r dup >r dup >r recurse " SB-APPEND
   S\" r> drop r> drop r> drop r> drop r> drop r> drop r> drop r> drop " SB-APPEND
   S\" r> drop r> drop r> drop r> drop r> drop r> drop r> drop r> drop ;\n" SB-APPEND
   S\" : MAIN ( -- ) s\" m\" type 0 DEEP ;\n" SB-APPEND
   SB$ s" sret.f" SOURCE!
   s" a return stack past its region traps on the access past it" T-LABEL
   s" sret.wasm" BUILD 0 T=
   RAN 2 T=
   OVERRUN
   S\" : DEEP ( -- ) 1 0 do recurse loop ;\n: MAIN ( -- ) s\" m\" type DEEP ;\n" s" sloop.f" SOURCE!
   s" a loop stack past its region traps on the access past it" T-LABEL
   s" sloop.wasm" BUILD 0 T=
   RAN 2 T=
   OVERRUN
   SB-RESET
   S\" : DEEP ( n -- ) {: n:n :}\n" SB-APPEND
   S\"    n n n n n n n n {: a:n b:n c:n d:n e:n f:n g:n h:n :}\n" SB-APPEND
   S\"    n 1 + recurse\n" SB-APPEND
   S\"    [: a b + c + d + e + f + g + h + n + drop ;] execute\n" SB-APPEND
   S\"    [: h g + f + e + d + c + b + a + n + drop ;] execute\n" SB-APPEND
   S\"    [: a c + e + g + b + d + f + h + n + drop ;] execute ;\n" SB-APPEND
   S\" : MAIN ( -- ) s\" m\" type 0 DEEP ;\n" SB-APPEND
   SB$ s" srec.f" SOURCE!
   s" a return stack past its region through records traps on the access past it" T-LABEL
   s" srec.wasm" BUILD 0 T=
   RAN 2 T=
   OVERRUN ;


\ Package G in grow.f: a cell array that starts with its own mapping, at
\ memory's end, reserved larger in place; its release frees the run from its
\ first page.
: GROW! ( -- )
   SB-RESET
   S\" package G\nprivate\nDYNAMIC-BUFFER ITEMS n\n" SB-APPEND
   S\" : FAIL ( n -- ) throw ;\n" SB-APPEND
   S\" : WANT ( n n n -- ) {: a:n b:n k:n :} a b <> if k FAIL then ;\n" SB-APPEND
   S\" : AT ( n -- n ) ITEMS NULL-PTR - ;\npublic\n: MAIN ( -- )\n" SB-APPEND
   S\"    8192 ITEMS-RESERVE  11 0 ITEMS !  22 3 ITEMS !  0 AT {: old:n :}\n" SB-APPEND
   S\"    100000 ITEMS-RESERVE  0 ITEMS @ 11 1 WANT  3 ITEMS @ 22 2 WANT  0 AT old 3 WANT\n" SB-APPEND
   S\"    33 99999 ITEMS !  99999 ITEMS @ 33 4 WANT\n" SB-APPEND
   S\"    ITEMS-RELEASE  65536 map-anon 0 5 WANT  NULL-PTR - old 6 WANT ;\n" SB-APPEND
   S\" ;package\n" SB-APPEND
   SB$ s" grow.f" SOURCE! ;


\ Package A in atomics.f: `fence` and the atomic words D does not call.
: ATOMICS! ( -- )
   SB-RESET
   S\" package A\nprivate\nvariable CELL0\n: FAIL ( n -- ) throw ;\n" SB-APPEND
   S\" : HALF ( n -- ^u8 ) CELL0 byte-view + ;\npublic\n: MAIN ( -- )\n" SB-APPEND
   S\"    -1 CELL0 atomic!  fence  $80000006 0 HALF atomic-u32!\n" SB-APPEND
   S\"    CELL0 atomic@ -1 32 lshift $80000006 or <> if 1 FAIL then\n" SB-APPEND
   S\"    0 HALF atomic-u32@ $80000006 <> if 2 FAIL then ;\n;package\n" SB-APPEND
   SB$ s" atomics.f" SOURCE! ;


: PASS-CASE ( -- )
   120 s" k.f" K!  D!  M!  X!  CATCH!  GROW!  ATOMICS!
   0 TEXT-U !
   s" k.f" REQUIRE+  s" d.f" REQUIRE+  s" m.f" REQUIRE+
   s" execute.f" REQUIRE+  s" catch.f" REQUIRE+  s" grow.f" REQUIRE+
   s" atomics.f" REQUIRE+
   S\" : MAIN ( -- ) 75 emit K:MAIN 68 emit D:MAIN 77 emit M:MAIN " TEXT+
   S\" 88 emit X:MAIN 67 emit C:MAIN 71 emit G:MAIN 65 emit A:MAIN ;\n" TEXT+
   TEXT TEXT-U @ >str s" pass.f" SOURCE!
   s" seven programs in one module each run to their end: recursion, a loop, variables and a quotation; division, max, min, invert and rshift, atomics and views; map-anon and munmap; execute; catch and finally; a DYNAMIC-BUFFER reserved larger; the other atomics" T-LABEL
   s" pass.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:THROW-CODE 0 T=
   WASM-HARNESS:OUT$ s" KDMXCGA" T$= ;


: SEGMENTS-CASE ( -- )
   s" create T  : LAY ( -- ) 100001 0 do 1 , 0 , 0 , loop ; LAY  : MAIN ( -- ) T @ . ;"
   s" segments.f" SOURCE!
   s" data of 100001 separated cells builds into a module of at most 100000 segments, which bun loads" T-LABEL
   s" segments.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ S\" 1\n" T$= ;


: UNUSED-CASE ( -- )
   s" : DEAD ( -- ) here drop ; : MAIN ( -- ) 7 . ;" s" unused.f" SOURCE!
   s" an unreachable definition with an unsupported call is omitted" T-LABEL
   s" unused.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ S\" 7\n" T$= ;

: FATAL-CASE ( -- )
   S\" : FATAL ( -- ) s\" fatal\" 77 die ; : TRY ( [ -- ] -- ) catch . ; : MAIN ( -- ) ['] FATAL TRY ;"
   s" fatal.f" SOURCE!
   s" die prints its message and traps through catch, with no continuation" T-LABEL
   s" fatal.wasm" BUILD 0 T=
   RAN 2 T=
   WASM-HARNESS:ERR$ S\" fatal\n" T$= ;

\ ACTION-XT gives execute's own xt, which has no stored effect, as this
\ fixture's type; its table slot is execute's kernel routine.
: EXECUTE-CELL! ( -- )
   SB-RESET
   S\" package PROBE\nprivate\nTYPED-VARIABLE ACTION [ [ -- ] -- ]\n" SB-APPEND
   S\" TRUSTED: ACTION-XT ( -- [ [ -- ] -- ] ) ['] execute ;\npublic\n: TARGET ( -- ) 31 . ;\n" SB-APPEND
   S\" : MAIN ( -- ) ['] TARGET ACTION @ execute ;\nACTION-XT ACTION !\n;package\n" SB-APPEND
   S\" : MAIN ( -- ) PROBE:MAIN ;\n" SB-APPEND
   SB$ s" execute-cell.f" SOURCE! ;

: CATCH-CELL! ( -- )
   SB-RESET
   S\" package PROBE\nprivate\nTYPED-VARIABLE ACTION [ [ -- ] -- n ]\n" SB-APPEND
   S\" TRUSTED: ACTION-XT ( -- [ [ -- ] -- n ] ) ['] catch ;\npublic\n: TARGET ( -- ) -37 throw ;\n" SB-APPEND
   S\" : MAIN ( -- ) ['] TARGET ACTION @ execute . ;\nACTION-XT ACTION !\n;package\n" SB-APPEND
   S\" : MAIN ( -- ) PROBE:MAIN ;\n" SB-APPEND
   SB$ s" catch-cell.f" SOURCE! ;

: WORD-CELL! ( -- )
   SB-RESET
   S\" package PROBE\nprivate\nTYPED-VARIABLE ACTION [ -- ]\n" SB-APPEND
   S\" public\n: TARGET ( -- ) 31 . ;\n" SB-APPEND
   S\" : MAIN ( -- ) ACTION @ execute ;\n' TARGET ACTION !\n;package\n" SB-APPEND
   S\" : MAIN ( -- ) PROBE:MAIN ;\n" SB-APPEND
   SB$ s" word-cell.f" SOURCE! ;

: CELL-CASES ( -- )
   EXECUTE-CELL!
   s" a word run through a code cell holding execute's xt prints 31, as natively" T-LABEL
   s" execute-cell.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ S\" 31\n" T$=
   WORD-CELL!
   s" a word run through a code cell holding its own xt prints 31, as natively" T-LABEL
   s" word-cell.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ S\" 31\n" T$=
   CATCH-CELL!
   s" catch through a code cell holding catch's xt prints the code -37, as natively" T-LABEL
   s" catch-cell.wasm" BUILD 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ S\" -37\n" T$= ;


false [if] \ off until dot habu-add-the-checks-a49d054d
: FETCH! ( -- )
   SB-RESET
   S\" package PROBE\npublic\nENUM shade dark light grey ;ENUM\nTYPED-VARIABLE V shade\n" SB-APPEND
   S\" private\nCAST: >CELL ( ^shade -- ^n )\npublic\n: TONE@ ( ^shade -- shade ) @ ;\n" SB-APPEND
   S\" : CODE ( -- n ) V TONE@ MATCH shade dark OF 0 ENDOF light OF 1 ENDOF grey OF 2 ENDOF ;MATCH ;\n" SB-APPEND
   S\" : MAIN ( -- ) construct shade grey V ! CODE .  7 V >CELL ! CODE . ;\n;package\n" SB-APPEND
   S\" : MAIN ( -- ) PROBE:MAIN ;\n" SB-APPEND
   SB$ s" fetch.f" SOURCE! ;

: FETCH-CASES ( -- )
   FETCH!
   s" an ENUM fetched through a pointer passes its tag check, then a stored 7 fails it" T-LABEL
   s" fetch.wasm" BUILD 0 T=
   RAN 2 T=
   WASM-HARNESS:OUT$ S\" 2\n" T$=
   WASM-HARNESS:ERR$ S\" E-BAD-TAG habu: layout tag 7 outside 0..2\n" T$= ;
[then]


65536 constant PAGE-BYTES
5 constant SEC-MEMORY
variable POS                         \ the byte offset in MODULE read next
DYNAMIC-BUFFER MODULE u8

: ACCESS! ( n bool str -- )
   {: a:n cell:bool name:str :}
   SB-RESET
   S\" package WASM-MEMORY\nprivate\nCAST: >CELL ( n -- ^n )\n" SB-APPEND
   S\" CAST: >BYTE ( n -- ^u8 )\npublic\n: ACCESS ( -- ) " SB-APPEND
   a FMT:SB-U
   cell if s"  >CELL @" else s"  >BYTE c@" then SB-APPEND
   S\"  drop ;\n;package\n: MAIN ( -- ) WASM-MEMORY:ACCESS ;\n" SB-APPEND
   SB$ name SOURCE! ;

: ACCESS ( str -- n )
   BUILD 0 T=
   RAN ;

: U32> ( str -- n )
   {: s:str :}
   s STR:DATA POS @ +  s STR:LEN POS @ - >str WLEB:U32@ POS +! ;

\ The module's memory size in bytes: past the 8-byte header, section by section
\ to the memory section, then its count and limits flag to the minimum pages.
: MEMORY-END ( -- n )
   MOD MOD-U @ >str FS:FILE-SIZE {: u:n :}
   u MODULE-RESERVE
   MOD MOD-U @ >str 0 MODULE u FS:READ-ALL u T=
   0 MODULE u >str {: m:str :}
   8 POS !
   begin m STR:DATA POS @ + c@ SEC-MEMORY <> while
      1 POS +!  m U32> POS +!
   repeat
   1 POS +!  m U32> drop  m U32> drop  1 POS +!
   m U32> PAGE-BYTES * ;

false [if] \ off until dot habu-add-the-checks-a49d054d
: CHECKED-CASES ( -- )
   s" a cell at an upper-bit pointer, $100031000, fails its check and throws" T-LABEL
   $100031000 true s" upper.f" ACCESS!
   s" upper.wasm" ACCESS 1 T=
   WASM-HARNESS:THROW-CODE 110 T=
   s" a byte in the null region, $FFFF, fails its check and throws" T-LABEL
   $FFFF false s" null.f" ACCESS!
   s" null.wasm" ACCESS 1 T=
   WASM-HARNESS:THROW-CODE 110 T= ;
[then]

\ Memory ends at the memory section's minimum pages, not the image; the
\ sources differ only in the access, so they share that end.
: MEMORY-CASES ( -- )
   0 false s" last.f" ACCESS!  s" last.wasm" BUILD 0 T=
   MEMORY-END {: end:n :}
   s" the last byte of the module's memory reads" T-LABEL
   end 1- false s" last.f" ACCESS!
   s" last.wasm" ACCESS 0 T=
   s" a cell whose last byte is one past the memory's end traps in the engine" T-LABEL
   end 7 - true s" past.f" ACCESS!
   s" past.wasm" ACCESS 2 T= ;

\ The section at POS, POS past it: its content, and whether it is the custom
\ section named `name`. The data image holds the bytes `name` and `MAIN`
\ without --names, so only the section tells the builds apart.
: SECTION ( str -- str bool )
   {: m:str :}
   m STR:DATA POS @ + c@ {: id:n :}
   1 POS +!  m U32> {: n:n :}
   m STR:DATA POS @ + n >str {: s:str :}
   n POS +!
   s  id 0=  s STR:DATA s STR:LEN 5 min >str S\" \x04name" STR:= and ;

\ The module's custom section named `name`, else an empty span.
: NAME-SECTION ( str -- str )
   {: m:str :}
   8 POS !
   begin POS @ m STR:LEN < while
      m SECTION if exit then  drop
   repeat
   m STR:DATA 0 >str ;

: NAMES-CASE ( -- )
   LOOPS!
   s" a Wasm build with --names runs as without and its name section names MAIN" T-LABEL
   s" loops-names.wasm" BUILD-NAMES 0 T=
   RAN 0 T=
   WASM-HARNESS:OUT$ LOOPS-HOST$ T$=
   MOD MOD-U @ >str FS:FILE-SIZE {: u:n :}
   u MODULE-RESERVE
   MOD MOD-U @ >str 0 MODULE u FS:READ-ALL u T=
   0 MODULE u >str {: m:str :}
   m NAME-SECTION s" MAIN" STR:CONTAINS? TTRUE
   s" --names on the host target is rejected with 64 and no module" T-LABEL
   s" loops-names" BUILD-HOST-NAMES 64 T=
   s" error[E-BUILD-USAGE]: `--names` applies to Wasm builds only" ERR-HAS
   NO-MODULE ;

public

: RUN ( -- )
   T-RESET
   SETUP
   EMIT-CASE
   FULL-CASE
   ERR-CASE
   PASS-CASE
   PROGRAM-CASES
   FLOAT-CASE
   LOOP-CASE
   SHA-CASE
   ARENA-CASE
   NAN-CASE
   TWICE-CASE
   DEFER-CASE
   DOES-CASE
   REJECTION-CASES
   TARGET-CASE
   THROW-CASES
   DIE-CASE
   BOUNDS-CASES
   SEGMENTS-CASE
   UNUSED-CASE
   FATAL-CASE
   CELL-CASES
   MEMORY-CASES
   NAMES-CASE
   T-REPORT ;

false [if] \ off until dot habu-add-the-checks-a49d054d
\ The engine under test's `--load` of the source; answers its exit status.
: NATIVE ( -- n )
   PROC-ARGV-RESET  s" --load" ARG+  SRC+  DRIVER ;

: NEGATIVE-BYTE-CASE ( -- )
   S\" 8 BUFFER: B : BAD ( -- ) B B -1 BYTE-COPY ; : MAIN ( -- ) ['] BAD catch . ; MAIN"
   s" negative-native.f" SOURCE!
   s" native BYTE-COPY dies through catch on a negative length" T-LABEL
   NATIVE 89 T=
   ERR ERR-U @ >str STR:RTRIM s" byte: negative length" T$=
   S\" 8 BUFFER: B : BAD ( -- ) B B -1 BYTE-COPY ; : MAIN ( -- ) ['] BAD catch . ;"
   s" negative-wasm.f" SOURCE!
   s" Wasm BYTE-COPY prints the same diagnostic and traps through catch" T-LABEL
   s" negative.wasm" BUILD 0 T=
   RAN 2 T=
   WASM-HARNESS:OUT$ STR:LEN 0 T=
   WASM-HARNESS:ERR$ S\" byte: negative length\n" T$= ;

T-RESET SETUP NEGATIVE-BYTE-CASE T-REPORT
[then]

false [if] \ off until dot habu-add-the-checks-a49d054d
: DIV0-CASE ( -- )
   s" : DIV ( n n -- n ) / ;  : MAIN ( -- ) 1 0 DIV drop ;" s" div0.f" SOURCE!
   s" a zero divisor runs to status 1 and throws E-DIV-ZERO" T-LABEL
   s" div0.wasm" BUILD 0 T=
   RAN 1 T=
   WASM-HARNESS:THROW-CODE E-DIV-ZERO T= ;

T-RESET SETUP DIV0-CASE T-REPORT
[then]

;package

WASM-HB-BUILD-TEST:RUN
