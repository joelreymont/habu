\ Loaded inside the child REPL before a line deliberately fails.
require src/habu/address-cells.f
package REPL-CELLS
variable BASE-N
variable BASE-DP
: LIVE-N ( -- n ) ADDRESS-CELLS:LIVE-SPAN nip ;
public
: SAVE ( -- ) LIVE-N BASE-N ! here NULL-PTR - BASE-DP ! ;
\ The failed line's declaration keeps its address cell and its data.
: KEPT ( -- )
   LIVE-N BASE-N @ 1+ = here NULL-PTR - BASE-DP @ > and
   if s" cells-kept-pass" else s" cells-kept-fail" then type cr ;
\ A declaration made after the failed line adds one address cell more.
: ADDED ( -- )
   LIVE-N BASE-N @ 2 + =
   if s" cells-added-pass" else s" cells-added-fail" then type cr ;
;package
