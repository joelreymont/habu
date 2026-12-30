\ The guard-page contract itself: filling a guarded stack to its real
\ capacity and the three named overflow faults.
require test/engine-stack-lifecycle-lib.f
require src/lib/test/assert.f

package STACK-LIFECYCLE-TEST

\ Top-level literal pushes are interpreted, not checked, so the data stack
\ really holds COUNT cells. The boot data stack is one guarded page [base, base
\ + STACK-ABI:BOOT-BYTES) between inaccessible pages (src/habu/rt.f EMIT-MAP).
\ The interpreter's token loop keeps a few cells above the live depth, so a fill
\ FILL-MARGIN-CELLS short of the page succeeds and a whole-page fill faults
\ (data).
16 constant FILL-MARGIN-CELLS
STACK-ABI:BOOT-BYTES 8 / 2 * constant LIT-SRC-CAP   \ "1 " per cell of the page
create LIT-SRC LIT-SRC-CAP allot

: FILL-LITERALS$ ( n -- str ) {: count:n :}
   count 2 * LIT-SRC-CAP > if E-STR-CAPACITY throw then
   count 0 do
      $31 LIT-SRC i 2 * + c!
      $20 LIT-SRC i 2 * + 1 + c!
   loop
   LIT-SRC count 2 * >str ;

: PAGE-CAPACITY ( -- )
   s" filling the boot stack short of the page by a margin succeeds" T-LABEL
   STACK-ABI:BOOT-BYTES 8 / FILL-MARGIN-CELLS - FILL-LITERALS$ CHILD-RC 0 T=
   s" filling the whole page overflows the data stack" T-LABEL
   STACK-ABI:BOOT-BYTES 8 / FILL-LITERALS$ REJECTED-DATA ;

\ Unbounded recursion goes through RECURSE inside BEGIN...AGAIN: a word is not
\ in the dictionary inside its own definition, and a bare tail call (`1 recurse
\ ;`) is rejected at 'recurse' for its residual. The legacy compiler keeps return
\ and DO frames in the guarded VM stacks.

: OVERFLOW-NAMES ( -- )
   s" unbounded data-stack recursion overflows (data)" T-LABEL
   s" : X ( n -- ) begin dup recurse again ; 0 X" REJECTED-DATA
   s" unbounded return-stack recursion overflows (return)" T-LABEL
   s" : Y ( -- ) 1 >r recurse r> drop ; Y"
   REJECTED-RETURN
   s" unbounded DO-frame recursion overflows (loop)" T-LABEL
   s" : Z ( -- ) 1 0 do recurse loop ; Z"
   REJECTED-LOOP ;

public
: RUN-GUARD ( -- )
   T-RESET
   PAGE-CAPACITY
   OVERFLOW-NAMES
   T-REPORT ;

;package

STACK-LIFECYCLE-TEST:RUN-GUARD
