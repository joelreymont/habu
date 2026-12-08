\ memory-test.f - focused tests for OS-backed memory buffers.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/memory-children.f
require src/lib/os-task.f
require src/lib/test/ending.f
require src/lib/process.f
require src/lib/time.f
HB-TARGET-WINDOWS? 0= [if]
require src/lib/test/subject.f
[then]
require src/lib/type/deftype.f

64 constant MEMT-BUFS
16 constant MEMT-SPAN-BUFS
32 constant MEMT-SPANS

variable MEMT-HERE

: MEMT-TOTAL ( -- n )
   MEMT-BUFS MEM-64K * ;

: MEMT-SPAN-TOTAL ( -- n )
   MEMT-SPAN-BUFS MEM-64K * ;

: MEMT-END ( str -- ^u8 ) {: s:str :}
   s STR:DATA s STR:LEN 1 - + ;

: MEMT-TOUCH-ENDS ( str -- ) {: s:str :}
   MEMT-MARK-A s STR:DATA c!
   MEMT-MARK-Z s MEMT-END c!
   s STR:DATA c@ MEMT-MARK-A T=
   s MEMT-END c@ MEMT-MARK-Z T= ;

: MEMT-TOUCH-SLOTS ( str n -- ) {: s:str count :}
   count MEM-64K * s STR:LEN T=
   count 0 ?do
      MEMT-MARK-A i + >U8 s STR:DATA i MEM-64K * + c!
      s STR:DATA i MEM-64K * + c@ MEMT-MARK-A i + T=
   loop ;

: MEMT-TOUCH-64K-SLOTS ( str -- )
   MEMT-BUFS MEMT-TOUCH-SLOTS ;

: MEMT-TOUCH-SPAN-SLOTS ( str -- )
   MEMT-SPAN-BUFS MEMT-TOUCH-SLOTS ;

: MEMT-CELL-SPAN ( -- )
   4 >COUNT MEM-ALLOC-CELLS {: a:^ :}
   111 a !
   222 a 1 cells + !
   a @ 111 T=
   a 1 cells + @ 222 T= ;

: MEMT-SINGLE-64K ( -- )
   MEM-ALLOC-64K
   dup STR:LEN MEM-64K T=
   MEMT-TOUCH-ENDS ;

: MEMT-MANY-64K ( -- )
   MEMT-BUFS MEM-ALLOC-64K-BUFFERS
   MEMT-TOUCH-64K-SLOTS ;

: MEMT-DATA-UNCHANGED ( -- )
   here PTR>N MEMT-HERE !
   MEM-ALLOC-64K drop
   here PTR>N MEMT-HERE @ T= ;

: MEMT-LIVE-SPAN-FRAME ( str n -- ) {: s:str remaining :}
   s STR:LEN MEMT-SPAN-TOTAL T=
   s MEMT-TOUCH-SPAN-SLOTS
   remaining 0 > if
      MEMT-SPAN-BUFS MEM-ALLOC-64K-BUFFERS
      remaining 1 - recurse
   then
   s MEMT-TOUCH-SPAN-SLOTS ;

: MEMT-MANY-LIVE-SPANS ( -- )
   here PTR>N MEMT-HERE !
   MEMT-SPAN-BUFS MEM-ALLOC-64K-BUFFERS
   MEMT-SPANS 1 - MEMT-LIVE-SPAN-FRAME
   here PTR>N MEMT-HERE @ T= ;


T-RESET
MEM-64K $10000 T=
MEM-MAP-SHARED 1 T=
1 MEM-64K-BYTES MEM-64K T=
1 MEM-64K-COUNT-FOR 1 T=
MEM-64K MEM-64K-COUNT-FOR 1 T=
MEM-64K 1 + MEM-64K-COUNT-FOR 2 T=
MEM-CELL-BYTES 1 cells T=
1 >COUNT MEM-CELLS>BYTES MEM-CELL-BYTES T=
1 MEM-64K-SPAN-BYTES MEM-64K T=
MEM-64K 1 + MEM-64K-SPAN-BYTES MEM-64K 2 * T=
MEMT-CELL-SPAN
MEMT-SINGLE-64K
MEMT-MANY-64K
MEMT-DATA-UNCHANGED
MEMT-MANY-LIVE-SPANS
T-REPORT

false [if] \ off until dot habu-add-the-checks-a49d054d
: MEMT-ZERO-BYTES ( -- )
   0 MEM-ALLOC-BYTES 2drop ;

: MEMT-NEG-BYTES ( -- )
   -1 MEM-ALLOC-BYTES 2drop ;

: MEMT-ZERO-64K ( -- )
   0 MEM-ALLOC-64K-BUFFERS drop ;

: MEMT-TOO-MANY-64K ( -- )
   MEM-MAX-64K-BUFFERS 1 + MEM-64K-BYTES drop ;

: MEMT-TOO-LARGE-SPAN ( -- )
   MEM-MAX-N MEM-ALLOC-64K-SPAN drop ;

: MEMT-ZERO-CELLS ( -- )
   0 >COUNT MEM-ALLOC-CELLS drop ;

: MEMT-TOO-MANY-CELLS ( -- )
   MEM-MAX-CELLS 1 + >COUNT MEM-CELLS>BYTES drop ;

T-RESET
' MEMT-ZERO-BYTES E-MEM-SIZE TTHROWS
' MEMT-NEG-BYTES E-MEM-SIZE TTHROWS
' MEMT-ZERO-64K E-MEM-SIZE TTHROWS
' MEMT-TOO-MANY-64K E-MEM-SIZE TTHROWS
' MEMT-TOO-LARGE-SPAN E-MEM-SIZE TTHROWS
' MEMT-ZERO-CELLS E-MEM-SIZE TTHROWS
' MEMT-TOO-MANY-CELLS E-MEM-SIZE TTHROWS
T-REPORT
[then]

\ The returned alloc role's raw projection is MEM-private, so the tests touch
\ memory over the KNOWN raw extent and drop the role.
\ The body is a named word because a quotation cannot hold locals.
: MEMT-TYPED-BYTES-BODY ( ^u8 NUM:alloc-byte-len -- ) {: a:^ len :}
   MEMT-MARK-A a c!  MEMT-MARK-Z a MEM-64K 1 - + c!
   a c@ MEMT-MARK-A T=  a MEM-64K 1 - + c@ MEMT-MARK-Z T= ;
: MEMT-TYPED-BYTES ( -- )
   MEM-64K MEM:BYTES-ALLOC-LEN [: MEMT-TYPED-BYTES-BODY ;] MEM:WITH-BYTES ;
: MEMT-TYPED-64K ( -- )
   MEM-64K MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop {: a:^ :}
   MEMT-MARK-A a c!  MEMT-MARK-Z a MEM-64K 1 - + c!
   a c@ MEMT-MARK-A T=  a MEM-64K 1 - + c@ MEMT-MARK-Z T= ;
: MEMT-TYPED-CELLS ( -- )
   4 MEM:CELLS-ALLOC-COUNT MEM:ALLOC-CELLS {: a:^ :}
   111 a !  222 a 1 cells + !
   a @ 111 T=  a 1 cells + @ 222 T= ;

\ ALLOC-ALIGNED's bytes start at the multiple, read zero and take a write at
\ their end.
: MEMT-ALIGNED-ONE ( n -- ) {: bytes:n :}
   bytes MEM:BYTES-ALLOC-LEN MEM:ALLOC-ALIGNED {: a:^ len :}
   a PTR>N MEM-64K mod 0 T=
   true bytes 0 ?do a i + c@ 0<> if drop false then loop TTRUE
   MEMT-MARK-Z a bytes 1 - + c!  a bytes 1 - + c@ MEMT-MARK-Z T=
   a len MEM:RELEASE-BYTES ;
: MEMT-ALIGNED ( -- )
   16384 MEMT-ALIGNED-ONE  32768 MEMT-ALIGNED-ONE  MEM-64K MEMT-ALIGNED-ONE ;

using MEM
package MEMT
private

\ Off on Windows, where src/lib/test/subject.f does not load.
HB-TARGET-WINDOWS? 0= [if]
\ A subject has no package open, so the source reopens this one for its words.
: CHILD$ ( str -- str ) {: name:str :}
   SB-RESET s\" require src/lib/memory-children.f\npackage MEMT " SB-APPEND
   name SB-APPEND s"  ;package" SB-APPEND SB$ ;

\ Runs the source in a subject child and asserts its exit code, leaving the
\ stdout and stderr lengths.
: RBT-EXITS ( str n -- n n ) {: src:str want:n :}
   src TIME:FOREVER SUBJECT:RUN {: out:str err:str oc :}
   src out err oc want T-ENDING-EXITED=
   out STR:LEN err STR:LEN ;

\ A child that touches released memory exits 110 after the fault's line on fd 2.
: RBT-EXPECT-FAULT ( str -- )
   110 RBT-EXITS
   0 > TTRUE
   0 T= ;

\ The child's assertions held and it exited cleanly.
: CHILD-CLEAN ( str -- )
   CHILD$ EXIT-STATUS:SUCCESS RBT-EXITS 2drop ;

\ The child printed `touch` before the touch that ended it, so no earlier fault
\ passes for that one.
: CHILD-TOUCHED ( str n -- ) {: name:str want:n :}
   name CHILD$ want RBT-EXITS 2drop
   SUBJECT:OUT$ s" touch" T$= ;

: CHILD-FAULTS ( str -- )
   110 CHILD-TOUCHED ;

: RBT-EXACT-SPANS ( -- )
   T-RESET
   s" RBT-RELEASE-FIRST" CHILD$ RBT-EXPECT-FAULT
   s" RBT-RELEASE-LAST" CHILD$ RBT-EXPECT-FAULT
   T-REPORT ;
[then]
HB-TARGET-WINDOWS? [if]
: RBT-EXACT-SPANS ( -- ) ;
[then]

: RBT-ACTION ( -- [ -- renders ] )
   [: RBT-EXACT-SPANS ;] ;

: TEST-ALLOC-ROLES ( -- )
   T-RESET
   MEMT-TYPED-BYTES
   MEMT-TYPED-64K
   MEMT-TYPED-CELLS
   MEMT-ALIGNED
   T-REPORT ;

TEST-ALLOC-ROLES

false [if] \ off until dot habu-add-the-checks-a49d054d
: TEST-ALLOC-SIZES ( -- )
   T-RESET
   [: 0 BYTES-ALLOC-LEN drop ;] E-MEM-SIZE TTHROWSQ
   [: -1 BYTES-ALLOC-LEN drop ;] E-MEM-SIZE TTHROWSQ
   [: 0 CELLS-ALLOC-COUNT drop ;] E-MEM-SIZE TTHROWSQ
   [: -1 CELLS-ALLOC-COUNT drop ;] E-MEM-SIZE TTHROWSQ
   [: MEM-MAX-CELLS 1 + CELLS-ALLOC-COUNT drop ;] E-MEM-SIZE TTHROWSQ
   T-REPORT ;

TEST-ALLOC-SIZES
[then]

RBT-ACTION

;package
;using

execute

\ Off on Windows, where src/lib/test/subject.f does not load.
HB-TARGET-WINDOWS? 0= [if]
\ Fatal syscall failures bypass catch and cannot print the survival byte.
package MEM-FATAL-TEST

: EXPECT-FATAL ( str -- ) {: src:str :}
   src TIME:FOREVER SUBJECT:RUN {: out:str err:str oc :}
   src out err oc EXIT-STATUS:SYSTEM T-ENDING-EXITED=
   out STR:LEN 0 T=
   err S\" memory: unmap failed\n" T$= ;   \ die ends the message with one newline

: RELEASE-SRC ( -- str )
   s" package MFR : RUN ( -- ) MEM-64K MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES swap 1 + swap MEM:RELEASE-BYTES ; ' RUN ;package catch $53 emit" ;

public

: RUN ( -- )
   T-RESET
   RELEASE-SRC EXPECT-FATAL
   T-REPORT ;

;package

MEM-FATAL-TEST:RUN
[then]

using MEM
package MEMT
private

\ A record this small is pooled, so its release shows as the next scope
\ taking the same body.
STRUCTURE wrt-pair DERIVE addr
   FIELD a n
   FIELD b n
;STRUCTURE
TYPED-VARIABLE WRT-SAVED ^wrt-pair

: WRT-ZERO ( ^wrt-pair -- )
   {: p:^ :}
   s" a lent record reads 0" T-LABEL
   p WRT-PAIR-A @ 0 T=
   p WRT-PAIR-B @ 0 T= ;

: WRT-FILL ( ^wrt-pair -- )
   {: p:^ :}
   p WRT-ZERO
   p WRT-SAVED !
   7 p WRT-PAIR-A !
   9 p WRT-PAIR-B !
   s" a lent record keeps what is written" T-LABEL
   p WRT-PAIR-A @ 7 T=
   p WRT-PAIR-B @ 9 T= ;

: WRT-SAME ( ^wrt-pair -- )
   {: p:^ :}
   s" a record scope reuses the body the last one left" T-LABEL
   p WRT-SAVED @ = TTRUE
   p WRT-ZERO ;

: WRT-THROW-BODY ( ^wrt-pair -- )
   WRT-FILL E-PRIMARY throw ;

: WRT-THROW ( -- )
   [type] wrt-pair [: WRT-THROW-BODY ;] WITH-RECORD ;

: WRT-REUSE ( -- )
   [type] wrt-pair [: WRT-FILL ;] WITH-RECORD
   [type] wrt-pair [: WRT-SAME ;] WITH-RECORD
   [: WRT-THROW ;] E-PRIMARY TTHROWSQ
   [type] wrt-pair [: WRT-SAME ;] WITH-RECORD ;

\ A size the scope header still fits beside, so what fails is the OS mapping.
: WBT-ALLOC-FAIL ( -- )
   MEM-MAX-N 2 / BYTES-ALLOC-LEN [: 2drop ;] WITH-BYTES ;

: WBT-ALLOC-RETRY ( ^u8 NUM:alloc-byte-len -- )
   drop {: outer:^ :}
   MEMT-MARK-A outer c!
   [: WBT-ALLOC-FAIL ;] E-MEM-MAP TTHROWSQ
   outer c@ MEMT-MARK-A T=
   WBT-RESULT MEMT-MARK-A T= ;

\ Off on Windows, where src/lib/test/subject.f does not load.
HB-TARGET-WINDOWS? 0= [if]
: WBT-CHILDREN ( -- )
   s" WBT-NORMAL-CHILD" CHILD-FAULTS
   s" WBT-THROW-CHILD" CHILD-FAULTS
   s" WBT-INNER-CHILD" CHILD-FAULTS
   s" WBT-OUTER-CHILD" CHILD-FAULTS
   s" WBT-RETAINED-CHILD" EXIT-STATUS:SUCCESS CHILD-TOUCHED
   s" WBT-TWO-TASK-CHILD" CHILD-CLEAN ;

: WBT-HALTED ( -- )
   s" WBT-HALT-CHILD" CHILD-FAULTS ;
[then]
HB-TARGET-WINDOWS? [if]
: WBT-CHILDREN ( -- ) ;
: WBT-HALTED ( -- ) ;
[then]

public

: TEST-WITH-BYTES ( -- )
   T-RESET
   WBT-CHILDREN
   [: WBT-ALLOC-FAIL ;] E-MEM-MAP TTHROWSQ
   WBT-HALTED
   WBT-MAPPED-LEN BYTES-ALLOC-LEN [: WBT-ALLOC-RETRY ;] WITH-BYTES
   WBT-RESULT MEMT-MARK-A T=
   WRT-REUSE
   T-REPORT ;

\ Off on Windows, where src/lib/test/subject.f does not load.
HB-TARGET-WINDOWS? 0= [if]
: TEST-POOLED-BYTES ( -- )
   T-RESET
   s" pooled 1: a body reads 0 on re-entry" T-LABEL
   s" WBP-ZERO-CHILD" CHILD-CLEAN
   s" pooled 2: a scope reuses the body before it" T-LABEL
   s" WBP-REUSE-CHILD" CHILD-CLEAN
   s" pooled 3: deep nests keep each body and leave two chunks" T-LABEL
   s" WBP-DEEP-CHILD" CHILD-FAULTS
   s" WBP-DEEP-AGAIN-CHILD" CHILD-FAULTS
   s" pooled 4: a throw through chunks leaves two and the first body" T-LABEL
   s" WBP-UNWIND-CHILD" CHILD-FAULTS
   s" WBP-UNWIND-AGAIN-CHILD" CHILD-FAULTS
   s" pooled 5: a halt releases the body" T-LABEL
   s" WBP-HALT-CHILD" CHILD-FAULTS
   s" pooled 6: a joined task releases the body" T-LABEL
   s" WBP-JOIN-CHILD" CHILD-FAULTS
   s" pooled 7: two tasks keep separate bodies" T-LABEL
   s" WBP-TWO-TASK-CHILD" CHILD-CLEAN
   s" pooled 8: a near-maximum size is rejected" T-LABEL
   s" WBP-MAX-CHILD" CHILD-CLEAN
   s" pooled 9: a mapped scope between pooled ones keeps both" T-LABEL
   s" WBP-MIXED-CHILD" CHILD-CLEAN
   T-REPORT ;
[then]

;package
;using

MEMT:TEST-WITH-BYTES
HB-TARGET-WINDOWS? 0= [if]
MEMT:TEST-POOLED-BYTES
[then]

\ CHECK-QUIET-CANDIDATE!: -1 accepted, 0 rejected (type error), 1 uncheckable.
package MEMT
private

\ A released guarded stack must leave its neighbours mapped: the kernel's
\ granule puts the page-aligned base up to a page into the span, so a release
\ computed from the span reaches past its end into the next mapping (a task's
\ DATA region).
: GUARDED ( -- )
   T-RESET
   s" releasing a guarded stack leaves its neighbours mapped" T-LABEL
   STACK-ABI:PAGE-BYTES OS-TASK:ALLOC-GUARDED {: a:^ au:n :}
   STACK-ABI:PAGE-BYTES OS-TASK:ALLOC-GUARDED {: b:^ bu:n :}
   STACK-ABI:PAGE-BYTES OS-TASK:ALLOC-GUARDED {: c:^ cu:n :}
   a au OS-TASK:RELEASE-GUARDED
   c cu OS-TASK:RELEASE-GUARDED
   77 b CELL-VIEW !
   88 b bu 8 - + CELL-VIEW !
   b CELL-VIEW @ 77 T=
   b bu 8 - + CELL-VIEW @ 88 T=
   b bu OS-TASK:RELEASE-GUARDED
   T-REPORT ;

false [if] \ off until dot habu-add-the-checks-a49d054d
: GUARDED-SIZE-REJECTION ( -- )
   100 OS-TASK:ALLOC-GUARDED OS-TASK:RELEASE-GUARDED ;

: GUARDED-SIZE ( -- )
   T-RESET
   s" a guarded stack needs a whole-page capacity" T-LABEL
   ['] GUARDED-SIZE-REJECTION catch E-MEM-SIZE T=
   T-REPORT ;

GUARDED-SIZE
[then]

: STAT ( -- )
   T-RESET
   s" G-ALLOC ( NUM:alloc-byte-len -- ^u8 NUM:alloc-byte-len ) MEM:ALLOC-BYTES"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" G-ALLOC-CELLS ( NUM:alloc-cell-count -- ^n ) MEM:ALLOC-CELLS"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" B-ALLOC-CELLS-ANY ( NUM:alloc-cell-count -- ^a ) MEM:ALLOC-CELLS"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" G-BYTES-ALLOC-LEN ( n -- NUM:alloc-byte-len ) MEM:BYTES-ALLOC-LEN"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" G-CELLS-ALLOC-COUNT ( n -- NUM:alloc-cell-count ) MEM:CELLS-ALLOC-COUNT"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" B-ZEROABLE-ALLOC ( NUM:byte-len -- ^u8 NUM:alloc-byte-len ) MEM:ALLOC-BYTES"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" B-CELL-ROLE-BYTES ( NUM:alloc-cell-count -- ^u8 NUM:alloc-byte-len ) MEM:ALLOC-BYTES"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" B-BYTE-ROLE-CELLS ( NUM:alloc-byte-len -- ^a ) MEM:ALLOC-CELLS"
      CHECK-QUIET-CANDIDATE! 0 T=
   \ RELEASE-BYTES admits only the ^u8 + alloc-byte-len ALLOC-BYTES mints, so no
   \ forged address or unvalidated size reaches munmap.
   s" G-RELEASE ( ^u8 NUM:alloc-byte-len -- ) MEM:RELEASE-BYTES"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" B-RELEASE-RAW-PTR ( n NUM:alloc-byte-len -- ) MEM:RELEASE-BYTES"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" B-RELEASE-RAW-LEN ( ^u8 n -- ) MEM:RELEASE-BYTES"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" B-RELEASE-ZEROABLE-LEN ( ^u8 NUM:byte-len -- ) MEM:RELEASE-BYTES"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" B-RELEASE-CELL-LEN ( ^u8 NUM:alloc-cell-count -- ) MEM:RELEASE-BYTES"
      CHECK-QUIET-CANDIDATE! 0 T=
   \ WITH-BYTES types the body row, so a caller cannot scope a mapping over an
   \ unvalidated size or a byte/cell role swap.
   s" G-WITH-BYTES ( R NUM:alloc-byte-len [ R ^u8 NUM:alloc-byte-len -- S ] -- S ) MEM:WITH-BYTES"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" B-WB-RAW-LEN ( R n [ R ^u8 NUM:alloc-byte-len -- S ] -- S ) MEM:WITH-BYTES"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" B-WB-CELL-LEN ( R NUM:alloc-cell-count [ R ^u8 NUM:alloc-cell-count -- S ] -- S ) MEM:WITH-BYTES"
      CHECK-QUIET-CANDIDATE! 0 T=
   T-REPORT ;

DEFTYPE hnd
: GETP ( ^a -- a ) @ ;

: REJECTS ( str -- ) CHECK-QUIET-CANDIDATE! 0 T= ;

: FRESH ( -- )
   T-RESET
   s" fresh memory is bytes or numbers, never a caller's type" T-LABEL
   s" G1 ( -- hnd ) 1 MEM:CELLS-ALLOC-COUNT MEM:ALLOC-CELLS GETP" REJECTS
   s" G2 ( -- ^n ) 1 MEM:CELLS-ALLOC-COUNT MEM:ALLOC-CELLS GETP" REJECTS
   s" G3 ( -- [ -- ] ) 1 MEM:CELLS-ALLOC-COUNT MEM:ALLOC-CELLS GETP" REJECTS
   s" E1 ( ^hnd -- hnd ) 1 MEM:CELLS-ALLOC-COUNT MEM:ALLOC-CELLS tuck = drop @" REJECTS
   s" D1 ( -- hnd ) 1 MEM:CELLS-ALLOC-COUNT MEM:ALLOC-CELLS @" REJECTS
   s" T8 ( -- ^[ -- ] ) 8 MEM-ALLOC-PTR" REJECTS
   s" T9 ( -- ^^n ) 8 MEM-ALLOC-PTR" REJECTS
   s" M1 ( n -- ^a ) map-anon drop" REJECTS
   T-REPORT ;

GUARDED
STAT
FRESH

;package

s" memory-test: ok" type cr
