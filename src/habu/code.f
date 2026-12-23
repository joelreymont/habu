\ code.f - the code area's bounds, which every native boot stores in main's header
\ before a word runs; a stripped program maps no code region: its CP is both.

package CODE
private
EXPORT BOOT:MAIN-REGION

$2DF8 constant START-CELL
$2E00 constant END-CELL

public

\ The first address code may occupy.
: START ( -- n ) MAIN-REGION START-CELL + cell-view @ ;

\ The first address code may not reach.
: END ( -- n ) MAIN-REGION END-CELL + cell-view @ ;

;package
