\ A breakpoint may interrupt a valid guarded allocation.
\ A word of at most COPY-MAX (src/habu/t0.f) steps, CALL-COPY-MAX when one is a
\ call, is a copy word, compiled into its callers, so a trap at its entry fires
\ only for a call through its xt. Each word these cases break on stays a call:
\ it is marked `keep-call`, or holds a quotation.
require test/engine-stack-lifecycle-lib.f
require src/lib/string.f
require src/lib/test/assert.f

package STACK-LIFECYCLE-TEST

: DEBUGGER-LINES ( -- n )
   0 ERRLEN @ 0 ?do ERR i + c@ 10 = if 1+ then loop ;

: DEBUGGER-HITS ( -- n )
   0 ERRLEN @ 8 - 0 max 0 ?do
      ERR i + 8 >str s" habu-bp:" STR:= if 1+ then
   loop ;

: DEBUGGER-CELLS ( str -- n ) {: cell:str :}
   0 ERRLEN @ 16 - 0 max 0 ?do
      ERR i + 16 >str cell STR:= if 1+ then
   loop ;

: DEBUGGER-VALUES ( -- n ) s" 0000000000000011" DEBUGGER-CELLS ;

\ GO runs its word on `evaluate-closed`'s own stack, so only the live depth
\ above that stack's base at the breakpoint decides what the dump shows.
: DEBUGGER-BOUNDARIES ( -- )
   s" breakpoint on a valid allocation has no top cell" T-LABEL
   S\" require src/habu/debug.f package SBP : EMPTY ( -- ) ; keep-call ' EMPTY DEBUG:BP+ : GO ( -- ) s\" EMPTY\" evaluate-closed ; GO ;package"
   CHILD-RC 0 T=
   OUTLEN @ 0 T=
   ERR ERRLEN @ >str s" habu-bp:" STR:CONTAINS? TTRUE
   ERR ERRLEN @ >str S\" habu-bp-stack:\n" STR:ENDS-WITH? TTRUE
   DEBUGGER-LINES 5 T=
   s" breakpoint on a valid allocation preserves its value" T-LABEL
   S\" require src/habu/debug.f package SBP : KEEP ( n -- n ) ; keep-call ' KEEP DEBUG:BP+ : ONE ( -- ) 17 KEEP drop ; : GO ( -- ) s\" ONE\" evaluate-closed ; GO ;package"
   CHILD-RC 0 T=
   OUTLEN @ 0 T=
   ERR ERRLEN @ >str s" 0000000000000011" STR:CONTAINS? TTRUE
   DEBUGGER-VALUES 2 T=
   DEBUGGER-LINES 7 T=
   s" a fired one-shot's word runs on and its slot serves the next breakpoint" T-LABEL
   s" require src/habu/debug.f package SBP : A ( n -- n ) 1+ ; keep-call : B ( n -- n ) 2 * ; keep-call ' A DEBUG:BP+ : GO1 ( -- ) 16 A . 16 A . ; GO1 ' B DEBUG:BP+ : GO2 ( -- ) 16 A . 8 B . 8 B . ; GO2 ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str S\" 17\n17\n17\n16\n16\n" T$=
   DEBUGGER-HITS 2 T=
   s" 0000000000000010" DEBUGGER-CELLS 2 T=
   s" 0000000000000008" DEBUGGER-CELLS 2 T=
   s" a one-shot breakpoint on a body that begins with a compare and branch" T-LABEL
   s" require src/habu/debug.f package SBP : Z5 ( bool -- n ) if 1 exit then 2 ; keep-call ' Z5 DEBUG:BP+ : GO ( -- ) true Z5 . false Z5 . true Z5 . ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str S\" 1\n2\n1\n" T$=
   DEBUGGER-HITS 1 T=
   s" ffffffffffffffff" DEBUGGER-CELLS 2 T= ;

\ T0 enters KEEP with `ret`, TWICE with a load or `lea rbx,[rbx-8]`, CALLS with
\ `stp x29,x30,[sp,#-16]!` or `call rel32`, QUOT with `adr` or `lea rcx,[rip+d]`,
\ HOP with `b` or `jmp rel32`.
: PERSISTENT-BOUNDARIES ( -- )
   s" persistent breakpoint on a leaf word resumes it" T-LABEL
   s" require src/habu/debug.f package PBP : KEEP ( n -- n ) ; keep-call ' KEEP DEBUG:BP* : GO ( -- ) 17 KEEP . 25 KEEP . ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str s" 17" STR:CONTAINS? TTRUE
   OUT OUTLEN @ >str s" 25" STR:CONTAINS? TTRUE
   DEBUGGER-HITS 2 T=
   s" persistent breakpoint prints the cells a word's body takes in registers" T-LABEL
   s" require src/habu/debug.f package PBP : PAIR ( n n -- n ) + ; keep-call ' PAIR DEBUG:BP* : GO ( -- ) 5 17 PAIR . 5 17 PAIR . ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str S\" 22\n22\n" T$=
   DEBUGGER-HITS 2 T=
   DEBUGGER-VALUES 4 T=
   s" 0000000000000005" DEBUGGER-CELLS 2 T=
   s" a persistent breakpoint on a body that begins with a compare and branch" T-LABEL
   s" require src/habu/debug.f package PBP : Z5 ( bool -- n ) if 1 exit then 2 ; keep-call ' Z5 DEBUG:BP* : GO ( -- ) true Z5 . false Z5 . ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str S\" 1\n2\n" T$=
   DEBUGGER-HITS 2 T=
   s" ffffffffffffffff" DEBUGGER-CELLS 2 T=
   s" 0000000000000000" DEBUGGER-CELLS 2 T=
   s" persistent breakpoint runs an entry out of line and resumes" T-LABEL
   s" require src/habu/debug.f package PBP : TWICE ( n -- n ) dup + ; keep-call ' TWICE DEBUG:BP* : GO ( -- ) 21 TWICE . 3 TWICE . ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str s" 42" STR:CONTAINS? TTRUE
   OUT OUTLEN @ >str s" 6" STR:CONTAINS? TTRUE
   DEBUGGER-HITS 2 T=
   s" persistent breakpoint on a calling word returns" T-LABEL
   s" require src/habu/debug.f package PBP : INC ( n -- n ) 1+ ; keep-call : CALLS ( n -- n ) INC 2 * ; keep-call ' CALLS DEBUG:BP* : GO ( -- ) 20 CALLS . 4 CALLS . ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str s" 42" STR:CONTAINS? TTRUE
   OUT OUTLEN @ >str s" 10" STR:CONTAINS? TTRUE
   DEBUGGER-HITS 2 T=
   s" persistent breakpoint on a leaf that opens with a loop fires once per call" T-LABEL
   s" require src/habu/debug.f package PBP : DOWN ( n -- n ) BEGIN dup 0 > WHILE 1- REPEAT ; keep-call ' DOWN DEBUG:BP* : GO ( -- ) 3 DOWN . 2 DOWN . ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str S\" 0\n0\n" T$=
   DEBUGGER-HITS 2 T=
   s" eight persistent breakpoints, each resuming at its own slot" T-LABEL
   S\" require src/habu/debug.f package PBP : INC ( n -- n ) 1+ ; keep-call : KEEP ( n -- n ) ; keep-call : TWICE ( n -- n ) dup + ; keep-call : CALLS ( n -- n ) INC 2 * ; keep-call : QUOT ( -- [ -- ] ) [: s\" q\" type ;] ; : HOP ( n -- n ) INC ; keep-call : HOP2 ( n -- n ) TWICE ; keep-call : LESS ( n -- n ) 1- ; keep-call : DROPS ( n n -- n ) drop ; keep-call ' QUOT DEBUG:BP* ' HOP DEBUG:BP* ' HOP2 DEBUG:BP* ' TWICE DEBUG:BP* ' CALLS DEBUG:BP* ' KEEP DEBUG:BP* ' LESS DEBUG:BP* 1 ' DROPS DEBUG:BPN : ONCE ( n -- ) KEEP TWICE HOP HOP2 CALLS LESS 0 DROPS . QUOT execute ; : GO ( -- ) 1 ONCE 2 ONCE 3 ONCE ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str S\" 13\nq21\nq29\nq" T$=
   DEBUGGER-HITS 26 T=
   s" a breakpoint on a copy word notes it and fires through its xt" T-LABEL
   s" require src/habu/debug.f package PBP : TINY ( n -- n ) 1+ ; ' TINY DEBUG:BP* : GO ( -- ) 17 ['] TINY execute . 25 TINY . ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str S\" 18\n26\n" T$=
   ERR ERRLEN @ >str s" bp: a mention of TINY compiles its steps into the caller" STR:CONTAINS? TTRUE
   DEBUGGER-HITS 1 T= ;

public
: DEBUGGER-RUN ( -- )
   T-RESET DEBUGGER-BOUNDARIES PERSISTENT-BOUNDARIES T-REPORT ;

;package

STACK-LIFECYCLE-TEST:DEBUGGER-RUN
