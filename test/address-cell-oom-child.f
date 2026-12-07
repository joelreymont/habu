\ Fill the inline table, then deny every further mapping (Linux only; the
\ parent test skips elsewhere). The declaration that must grow the table throws
\ E-XTCELL-GROW: caught, the table still takes declarations; uncaught, it ends
\ the child.
require src/core/exit-status.f
require src/lib/os-limit.f
require src/habu/address-cells.f
package ADDRESS-CELL-OOM-CHILD
using ADDRESS-CELLS

BOOT-CAP LIVE-SPAN nip - constant REMAINING
: ROOM ( -- )
   REMAINING 2 < if s" address-cell-oom: no inline room" EXIT-STATUS:FAILURE die then ;
ROOM
defer FIRST-NEW ( -- )
REMAINING 2 - PERSISTED-PTR-U8-TABLE SLOTS
defer LAST-NEW ( -- )

\ RLIMIT_AS {0, 0}: every mapping after SET fails, the allocation under test first.
: LIMIT-AS! ( -- )
   [: 0 0 OS-LIMIT:ADDRESS-SPACE OS-LIMIT:SET ;] catch 0<> if
      s" address-cell-oom: setrlimit failed" EXIT-STATUS:SYSTEM die then ;

\ Exact duplicates need no entry or index allocation at capacity.
: DUPLICATES ( -- )
   [: ;] is FIRST-NEW
   [: ;] is LAST-NEW
   LIVE-SPAN nip BOOT-CAP <> if
      s" address-cell-oom: duplicate changed count" EXIT-STATUS:FAILURE die then
   s" address-cell-oom: duplicate-ok" type cr ;

\ evaluate-closed maps a VM stack before its text runs, so the limit is set
\ inside the text.
: RUN ( -- )
   s" address-cell-oom: ready" type cr
   [: s" LIMIT-AS! DUPLICATES PERSISTED-PTR-VARIABLE PAST-CAP"
      evaluate-closed ;] catch
   s" address-cell-oom: caught " type .
   \ A duplicate takes the table's lock: a lock the throw left held hangs here.
   [: ;] is FIRST-NEW
   s" address-cell-oom: after-catch-ok" type cr ;
RUN
PERSISTED-PTR-VARIABLE PAST-CAP-UNCAUGHT
s" address-cell-oom: unexpected allocation success" EXIT-STATUS:FAILURE die
;using
;package
