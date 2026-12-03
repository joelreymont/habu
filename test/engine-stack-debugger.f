\ A breakpoint may interrupt a valid guarded allocation.
\ A word of at most COPY-MAX (src/habu/t0.f) steps is a copy word, compiled
\ into its callers, so a trap at its entry fires only for a call through its
\ xt. Each word these cases break on stays a call: it ends in `exit`, which no
\ copy word holds, calls a word that does, or holds a quotation.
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

: DEBUGGER-VALUES ( -- n )
   0 ERRLEN @ 16 - 0 max 0 ?do
      ERR i + 16 >str s" 0000000000000011" STR:= if 1+ then
   loop ;

\ GO runs its word on `evaluate-closed`'s own stack, so only the live depth
\ above that stack's base at the breakpoint decides what the dump shows.
: DEBUGGER-BOUNDARIES ( -- )
   s" breakpoint on a valid allocation has no top cell" T-LABEL
   S\" require src/habu/debug.f package SBP : EMPTY ( -- ) exit ; ' EMPTY DEBUG:BP+ : GO ( -- ) s\" EMPTY\" evaluate-closed ; GO ;package"
   CHILD-RC 0 T=
   OUTLEN @ 0 T=
   ERR ERRLEN @ >str s" habu-bp:" STR:CONTAINS? TTRUE
   ERR ERRLEN @ >str S\" habu-bp-stack:\n" STR:ENDS-WITH? TTRUE
   DEBUGGER-LINES 5 T=
   s" breakpoint on a valid allocation preserves its value" T-LABEL
   S\" require src/habu/debug.f package SBP : KEEP ( n -- n ) exit ; ' KEEP DEBUG:BP+ : ONE ( -- ) 17 KEEP drop ; : GO ( -- ) s\" ONE\" evaluate-closed ; GO ;package"
   CHILD-RC 0 T=
   OUTLEN @ 0 T=
   ERR ERRLEN @ >str s" 0000000000000011" STR:CONTAINS? TTRUE
   DEBUGGER-VALUES 2 T=
   DEBUGGER-LINES 7 T= ;

\ T0 enters KEEP with `ret`, TWICE with a load or `lea rbx,[rbx-8]`, CALLS with
\ `str x30,[sp,#-16]!` or `call rel32`, QUOT with `adr` or `lea rcx,[rip+d]`,
\ HOP with `b` or `jmp rel32`.
: PERSISTENT-BOUNDARIES ( -- )
   s" persistent breakpoint on a leaf word resumes it" T-LABEL
   s" require src/habu/debug.f package PBP : KEEP ( n -- n ) exit ; ' KEEP DEBUG:BP* : GO ( -- ) 17 KEEP . 25 KEEP . ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str s" 17" STR:CONTAINS? TTRUE
   OUT OUTLEN @ >str s" 25" STR:CONTAINS? TTRUE
   DEBUGGER-HITS 2 T=
   s" persistent breakpoint runs an entry out of line and resumes" T-LABEL
   s" require src/habu/debug.f package PBP : TWICE ( n -- n ) dup + exit ; ' TWICE DEBUG:BP* : GO ( -- ) 21 TWICE . 3 TWICE . ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str s" 42" STR:CONTAINS? TTRUE
   OUT OUTLEN @ >str s" 6" STR:CONTAINS? TTRUE
   DEBUGGER-HITS 2 T=
   s" persistent breakpoint on a calling word returns" T-LABEL
   s" require src/habu/debug.f package PBP : INC ( n -- n ) 1+ exit ; : CALLS ( n -- n ) INC 2 * ; ' CALLS DEBUG:BP* : GO ( -- ) 20 CALLS . 4 CALLS . ; GO ;package"
   CHILD-RC 0 T=
   OUT OUTLEN @ >str s" 42" STR:CONTAINS? TTRUE
   OUT OUTLEN @ >str s" 10" STR:CONTAINS? TTRUE
   DEBUGGER-HITS 2 T=
   s" eight persistent breakpoints, each resuming at its own slot" T-LABEL
   S\" require src/habu/debug.f package PBP : INC ( n -- n ) 1+ exit ; : KEEP ( n -- n ) exit ; : TWICE ( n -- n ) dup + exit ; : CALLS ( n -- n ) INC 2 * ; : QUOT ( -- [ -- ] ) [: s\" q\" type ;] ; : HOP ( n -- n ) INC ; : HOP2 ( n -- n ) TWICE ; : LESS ( n -- n ) 1- exit ; : DROPS ( n n -- n ) drop exit ; ' QUOT DEBUG:BP* ' HOP DEBUG:BP* ' HOP2 DEBUG:BP* ' TWICE DEBUG:BP* ' CALLS DEBUG:BP* ' KEEP DEBUG:BP* ' LESS DEBUG:BP* 1 ' DROPS DEBUG:BPN : ONCE ( n -- ) KEEP TWICE HOP HOP2 CALLS LESS 0 DROPS . QUOT execute ; : GO ( -- ) 1 ONCE 2 ONCE 3 ONCE ; GO ;package"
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
