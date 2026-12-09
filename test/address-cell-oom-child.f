\ Fill the inline table, then deny every further mapping (Linux only; the
\ parent test skips elsewhere). The mark that must grow the table throws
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

\ RLIMIT_AS {0, 0}: every mapping after SET fails. RUN, compiled before the
\ limit, lays a scratch cell after it: SCRATCH-ALLOT allots in DATA, which the
\ boot reserved whole before any Habu code ran (src/os/fixed-layout.f), so the
\ allot maps nothing, then marks the cell. No definer, bind or checker store
\ runs under the limit, so the table's grow is the only mapping asked for.
\ This covers the failed grow, its catch and the table's lock.
: LIMIT-AS! ( -- )
   [: 0 0 OS-LIMIT:ADDRESS-SPACE OS-LIMIT:SET ;] catch 0<> if
      s" address-cell-oom: setrlimit failed" EXIT-STATUS:SYSTEM die then ;

\ A definer's declaration over the full table, with the soft limit at 0 until
\ it returns: the definer takes its cell's room before `create`, so the failed
\ grow throws before it reads its name. DECLARE reads the name the definer
\ left in the source and finds no word of it; the name then declares a word
\ of another effect, which a word or a checker record left behind rejects.
\ The table is as full after it as before.
: DECLARE ( -- )
   OS-LIMIT:ADDRESS-SPACE OS-LIMIT:GET {: soft:n hard:n :}
   0 hard OS-LIMIT:ADDRESS-SPACE OS-LIMIT:SET
   [: PERSISTED-PTR-VARIABLE ;] catch
   soft hard OS-LIMIT:ADDRESS-SPACE OS-LIMIT:SET
   s" address-cell-oom: definer " type .
   parse-name {: name:str :}
   s" address-cell-oom: unread " type name type cr
   name get-current CHECKER-RESOLVE:WL-PROBE NULLABLE:SOME? if
      s" address-cell-oom: the failed definer left its name"
      EXIT-STATUS:FAILURE die
   then ;
parses: DECLARE 1
DECLARE OOM-NAME
: OOM-NAME ( -- n ) 7 ;
: NAME-FREE ( -- ) s" address-cell-oom: name-free " type OOM-NAME . ;
NAME-FREE

\ Exact duplicates need no entry or index allocation at capacity.
: DUPLICATES ( -- )
   [: ;] is FIRST-NEW
   [: ;] is LAST-NEW
   LIVE-SPAN nip BOOT-CAP <> if
      s" address-cell-oom: duplicate changed count" EXIT-STATUS:FAILURE die then
   s" address-cell-oom: duplicate-ok" type cr ;

: RUN ( -- )
   s" address-cell-oom: ready" type cr
   LIMIT-AS! DUPLICATES
   [: 1 cells SCRATCH-ALLOT ;] catch
   s" address-cell-oom: caught " type .
   \ A duplicate takes the table's lock: a lock the throw left held hangs here.
   [: ;] is FIRST-NEW
   s" address-cell-oom: after-catch-ok" type cr
   1 cells SCRATCH-ALLOT ;
RUN
s" address-cell-oom: unexpected allocation success" EXIT-STATUS:FAILURE die
;using
;package
