\ require-cap-test.f - the require inventory grows past 512 entries and still
\ finds the entries a middle removal shifts. Each case starts a SUBJECT child
\ that resets the require registry, flips DISCOVERY so
\ synthetic paths never touch the filesystem (required then skips the load), and
\ drives `require` to a target count through the real loader's dedup scan and
\ storage path.

require src/core/exit-status.f
require src/lib/test/assert.f
require src/lib/test/ending.f       \ T-TIMED-OUT - the report of a child past its deadline
require src/lib/process.f            \ PROCESS:ending, the child completion
require src/lib/test/subject.f       \ SUBJECT:RUN - isolated evaluation of the subject
require src/lib/time.f

package REQUIRE-CAP

$4000 constant FORGE-CAP

create FORGE-BUF FORGE-CAP allot
variable FORGE-U
variable RC-N
variable EXITED?

\ A child program that fills the require table to K entries.

: FORGE$ ( -- str )  FORGE-BUF FORGE-U @ >str ;

: FORGE-C ( n -- ) {: c:n :}
   FORGE-U @ 1+ FORGE-CAP > if s" require-cap: forge overflow" EXIT-STATUS:FAILURE die then
   c >U8 FORGE-BUF FORGE-U @ + c!
   FORGE-U @ 1+ FORGE-U ! ;

: FORGE-APPEND ( str -- ) {: s:str :}
   FORGE-U @ s STR:LEN + FORGE-CAP > if s" require-cap: forge overflow" EXIT-STATUS:FAILURE die then
   s STR:DATA FORGE-BUF FORGE-U @ + s STR:LEN BYTE-COPY
   FORGE-U @ s STR:LEN + FORGE-U ! ;

: FORGE-LINE ( n -- ) {: i:n :}        \ one fresh require: "require p<a-z><a-z>"
   s" require p" FORGE-APPEND
   $61 i 26 / +   FORGE-C
   $61 i 26 mod + FORGE-C
   10 FORGE-C ;

\ After the last growth, and after the line mid, every file must still be found:
\ requiring them all again leaves the count alone, so each path and length
\ survived the copies.
: FORGE-GEN ( n str -- str ) {: k:n mid:str :}
   0 FORGE-U !
   s" 0 REQUIRE-REG:TRUNCATE SOURCE-EVENT:DISCOVERY-ON" FORGE-APPEND  10 FORGE-C
   0 begin dup k < while dup FORGE-LINE 1+ repeat drop
   S\" : SAME-COUNT ( n -- ) REQUIRE-REG:COUNT <> if s\" require-cap: a file was lost\" 3 die then ;" FORGE-APPEND  10 FORGE-C
   s" REQUIRE-REG:COUNT" FORGE-APPEND  10 FORGE-C
   mid FORGE-APPEND  10 FORGE-C
   0 begin dup k < while dup FORGE-LINE 1+ repeat drop
   s" SAME-COUNT" FORGE-APPEND  10 FORGE-C
   FORGE$ ;

: STORE ( str str PROCESS:ending str -- ) {: out:str err:str oc src:str :}
   oc MATCH PROCESS:ending
     exited OF   RC-N ! -1 EXITED? ! ENDOF
     signaled OF RC-N !  0 EXITED? ! ENDOF
     timeout OF src out err T-TIMED-OUT ENDOF
   ;MATCH ;

: RUN-CHILD ( n str -- )
   FORGE-GEN {: src:str :}
   src
   TIME:FOREVER
   SUBJECT:RUN                          \ -- out err PROCESS:ending
   src STORE ;

: ASSERT-LOADS ( -- )                   \ child accepted every require and exited clean
   EXITED? @ TTRUE
   RC-N @ 0 T= ;

: CASES ( -- )
   s" require inventory grows past 512 entries" T-LABEL
   513 s" " RUN-CHILD ASSERT-LOADS
   s" require finds the entries a middle removal shifted" T-LABEL
   8 s" 3 REQUIRE-REG:REMOVE" RUN-CHILD ASSERT-LOADS ;

: MAIN ( -- )
   T-RESET
   CASES
   T-REPORT
   s" require-cap-test: ok" type cr ;

MAIN

;package
