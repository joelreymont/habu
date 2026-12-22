\ suite-test.f - focused tests for src/lib/test/suite.f: a group's and a test's
\ 300-byte names register, and the runner is offered the test's whole.
\ Run: bin/hb --load src/lib/test/suite-test.f

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/test/suite.f

package SUITE-TEST

300 constant LONG-U
LONG-U BUFFER: LONG
variable RAN                         \ tests offered under the long name

: LONG-FILL ( -- )
   LONG-U 0 ?do  i 26 mod [char] a + >U8  LONG i + c!  loop ;

: LONG$ ( -- str )
   LONG LONG-U >str ;

: RAN-LONG ( str -- )
   LONG$ STR:= if 1 RAN +! then ;

\ A group and a test in it, both named LONG$.
: SRC$ ( -- str )
   SB-RESET
   s" TEST:GROUP SEQ " SB-APPEND LONG$ SB-APPEND
   s"  TEST:SUITE " SB-APPEND LONG$ SB-APPEND
   s"  arg TEST:;SUITE TEST:;GROUP" SB-APPEND
   SB$ ;

: MAIN ( -- )
   T-RESET
   LONG-FILL
   TEST:RESET
   0 RAN !
   SRC$ TEST-EVAL:RC 0 T=
   TEST:ITEMS-REGISTERED 1 T=
   0 TEST:ITEM-NAME$ LONG$ T$=
   [: RAN-LONG ;] TEST:RUNNER!
   TEST:RUN
   RAN @ 1 T=
   T-REPORT ;

MAIN

;package
