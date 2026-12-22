\ tier0-profile.f - where tier-0 compile time goes, as a sampling profile
\ (docs/debugging.md "Sampling profiler"). Prints `P <mode> defs <n> ns <n>
\ ns-per-def <n>`, then the profiler's own report. Measure on a quiet, pinned
\ machine (`taskset -c 8`): this is wall clock.
\ Run: bin/hb --load tools/tier0-profile.f -- corpus <usec> <file.f>...
\      bin/hb --load tools/tier0-profile.f -- trivial <usec> <count>

require src/core/exit-status.f                \ engine-provided: loads nothing
require src/habu/profiler.f                   \ engine-provided: loads nothing

\ Nothing loads before the corpus: src/lib/fmt.f is a corpus entry, and loading
\ it first would hide every word its compile reaches. The decimal writer below
\ is the price.
package TIER0-PROF
private

32 constant DIG-CAP
48 constant ZERO-C
$0A constant LF
$20 constant SP

create DIG DIG-CAP allot
create CHB 1 allot                  \ EMIT-C's own byte; sharing DIG would let it
variable DEC-V                      \ overwrite the digit EMIT-DEC has not read yet
variable DEC-K

\ `: PVn ( n -- n ) 1 + ;` - the same trivial body tools/compile-floor.f times,
\ under names no corpus file can collide with.
: SRC-HEAD$ ( -- str ) s" : PV" ;
: SRC-TAIL$ ( -- str ) s"  ( n -- n ) 1 + ; " ;

\ One definition's text: its head, at most DIG-CAP digits, its tail.
create SRC  SRC-HEAD$ STR:LEN DIG-CAP + SRC-TAIL$ STR:LEN + allot
variable SRC-N

\ ---- output -----------------------------------------------------------------

: EMIT-C ( u8 -- ) {: c :}
   c CHB c!
   CHB 1 >str type ;

: EMIT$ ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ EMIT-C loop ;

: EMIT-DEC ( n -- )
   DEC-V !
   DEC-V @ 0= if ZERO-C EMIT-C exit then
   0 DEC-K !
   begin DEC-V @ 0 > while
      DEC-V @ 10 mod ZERO-C + >U8 DIG DEC-K @ + c!
      DEC-K @ 1 + DEC-K !
      DEC-V @ 10 / DEC-V !
   repeat
   begin DEC-K @ 0 > while
      DEC-K @ 1 - DEC-K !
      DIG DEC-K @ + c@ EMIT-C
   repeat ;

: EMIT-FIELD ( n -- ) SP EMIT-C EMIT-DEC ;

\ ---- the trivial-definition source, built before the clock starts -----------

: SRC-C+ ( u8 -- ) {: c :}
   c SRC SRC-N @ + c!
   SRC-N @ 1 + SRC-N ! ;

: SRC$+ ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ SRC-C+ loop ;

: SRC-DEC+ ( n -- )
   DEC-V !
   DEC-V @ 0= if ZERO-C SRC-C+ exit then
   0 DEC-K !
   begin DEC-V @ 0 > while
      DEC-V @ 10 mod ZERO-C + >U8 DIG DEC-K @ + c!
      DEC-K @ 1 + DEC-K !
      DEC-V @ 10 / DEC-V !
   repeat
   begin DEC-K @ 0 > while
      DEC-K @ 1 - DEC-K !
      DIG DEC-K @ + c@ SRC-C+
   repeat ;

: TRIVIAL-SRC ( n -- ) {: ix :}
   0 SRC-N !
   SRC-HEAD$ SRC$+  ix SRC-DEC+  SRC-TAIL$ SRC$+ ;

\ ---- arguments --------------------------------------------------------------

: USAGE ( -- )
   s" usage: bin/hb --load tools/tier0-profile.f -- corpus|trivial <usec> <arg>..."
   EXIT-STATUS:USAGE die ;

: ARG>N ( str -- n ) {: s:str :}
   s STR:LEN 0= if USAGE then
   0 {: acc :}
   acc s STR:LEN 0 ?do
      s STR:DATA i + c@ {: c :}
      c ZERO-C < c ZERO-C 9 + > or if USAGE then
      10 * c ZERO-C - +
   loop ;

\ ---- the two workloads ------------------------------------------------------

\ `required`, the registry-aware load every program uses: a shared dependency
\ compiles once and a file the engine carries baked contributes nothing.
: LOAD-CORPUS ( -- )
   script-argc 2 ?do i script-argv$ required loop ;

: COMPILE-TRIVIAL ( n -- ) {: n :}
   n 0 ?do i 1 + TRIVIAL-SRC  SRC SRC-N @ >str evaluate-closed loop ;

: REPORT-HEAD ( str n n -- ) {: name:str defs ns :}
   s" P " EMIT$  name EMIT$
   s"  defs" EMIT$  defs EMIT-FIELD
   s"  ns" EMIT$  ns EMIT-FIELD
   s"  ns-per-def" EMIT$  defs 0 > if ns defs / else 0 then EMIT-FIELD
   LF EMIT-C ;

public

: MAIN ( -- )
   script-argc 3 < if USAGE then
   1 script-argv$ ARG>N {: usec :}
   usec 0 > 0= if USAGE then
   0 script-argv$ {: mode:str :}
   usec prof-rate
   mode s" corpus" STR:= if
      ndict@ {: first :}
      \ prof-on indexes the dictionary as it stands: every word the workload
      \ defines, and its top-level code, lands in `new`, so the words it
      \ indexes are the engine's baked compiler, checker and runtime under
      \ measurement.
      0 prof-on
      mono-ns
      LOAD-CORPUS
      mono-ns swap - {: ns :}
      prof-off
      mode ndict@ first - ns REPORT-HEAD
      prof-report
      exit
   then
   mode s" trivial" STR:= 0= if USAGE then
   2 script-argv$ ARG>N {: n :}
   0 prof-on
   mono-ns
   n COMPILE-TRIVIAL
   mono-ns swap - {: ns :}
   prof-off
   mode n ns REPORT-HEAD
   prof-report ;

;package

TIER0-PROF:MAIN
