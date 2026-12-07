\ Gate entry files are execution roots. A suite may share an inert helper, but
\ importing or launching another suite's entry silently runs that suite twice.
\
\ The guard walks the load graph, from every file a running suite loads through
\ every import and launch. A load of another running suite's entry is rejected,
\ naming the file and line that makes it, and so is a preload that is another
\ running suite's entry. A file may name itself; two suites sharing an entry are
\ rejected, naming both.

require src/lib/error.f
require src/lib/fmt.f
require src/lib/test/suite.f
require test/load-graph.f

package ENTRY-GUARD
private

DYNAMIC-BUFFER SUITE-OF n                  \ the suite a file is an entry of
DYNAMIC-BUFFER MARK n                    \ the suite walk that last reached it
DYNAMIC-BUFFER QUEUE n
variable WALK
variable QHEAD
variable QTAIL
variable OWNER
variable ERRORS

: RESET ( -- )
   LOAD-GRAPH:FILE-COUNT {: n:n :}
   n SUITE-OF-RESERVE n MARK-RESERVE n QUEUE-RESERVE
   n 0 ?do -1 i SUITE-OF ! 0 i MARK ! loop
   0 WALK ! -1 OWNER ! 0 ERRORS ! ;

: ENTRY-ADD ( n bool str -- ) {: suite:n entry:bool s:str :}
   s LOAD-GRAPH:FILE-ID {: f:n :}
   entry 0= if exit then
   f SUITE-OF @ {: had:n :}
   had 0 >= had suite <> and if
      s" entry guard: suites " type had TEST:ITEM-NAME$ type
      s"  and " type suite TEST:ITEM-NAME$ type
      s"  share the entry " type f LOAD-GRAPH:FILE$ type cr
      1 ERRORS +! exit
   then
   suite f SUITE-OF ! ;

\ A suite other than the owner that has the file as an entry, else -1.
: OTHER ( n -- n ) {: f:n :}
   f SUITE-OF @ dup OWNER @ = if drop -1 then ;

: REPORT ( n n n -- ) {: src:n e:n suite:n :}
   e LOAD-GRAPH:EDGE-TO {: to:n :}
   s" entry guard: " type src LOAD-GRAPH:FILE$ type
   s" :" type e LOAD-GRAPH:EDGE-LINE@ FMT:.INT
   s" : suite " type OWNER @ TEST:ITEM-NAME$ type
   e LOAD-GRAPH:EDGE-IMPORT? if s"  imports" else s"  launches" then type
   s"  registered entry " type suite TEST:ITEM-NAME$ type
   s"  (" type to LOAD-GRAPH:FILE$ type s" )" type cr
   1 ERRORS +! ;

: CHECK-PRELOAD ( n -- ) {: f:n :}
   f OTHER {: suite:n :}
   suite 0 < if exit then
   s" entry guard: suite " type OWNER @ TEST:ITEM-NAME$ type
   s"  preloads registered entry " type suite TEST:ITEM-NAME$ type
   s"  (" type f LOAD-GRAPH:FILE$ type s" )" type cr
   1 ERRORS +! ;

: REACH ( n -- ) {: f:n :}
   f MARK @ WALK @ = if exit then
   WALK @ f MARK !
   f QTAIL @ QUEUE !
   QTAIL @ 1+ QTAIL ! ;

: FOLLOW ( n n -- ) {: src:n e:n :}
   e LOAD-GRAPH:EDGE-TO {: to:n :}
   to OTHER {: suite:n :}
   to src <> suite 0 >= and if src e suite REPORT then
   to REACH ;

: EXPAND ( n -- ) {: src:n :}
   src LOAD-GRAPH:EDGE-FIRST {: first:n :}
   src LOAD-GRAPH:EDGE-COUNT 0 ?do src first i + FOLLOW loop ;

\ One walk per suite: a file the suite reached from an earlier file is not walked
\ again.
: CHECK-FILE ( n bool str -- ) {: suite:n entry:bool s:str :}
   suite OWNER @ <> if suite OWNER ! WALK @ 1+ WALK ! then
   s LOAD-GRAPH:FILE-ID {: f:n :}
   entry 0= if f CHECK-PRELOAD then
   0 QHEAD ! 0 QTAIL !
   f REACH
   begin QHEAD @ QTAIL @ < while
      QHEAD @ QUEUE @ QHEAD @ 1+ QHEAD ! EXPAND
   repeat ;

public

\ Call it after LOAD-GRAPH:READ read the registry's graph.
: CHECK ( -- )
   RESET
   [: ENTRY-ADD ;] TEST:VISIT-LOAD-FILES
   [: CHECK-FILE ;] TEST:VISIT-LOAD-FILES
   ERRORS @ 0 > if E-SUITE-TEST throw then ;

;package
