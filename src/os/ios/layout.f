\ The device image's DATA base is chosen at final link; references hold
\ offsets until placement. DATA-SIZE bounds relative address encodings,
\ not a mapping reservation. The linker supplies the actual DATA extent.

$D8 constant IMAGE-TEXT-SIZE-OFF
0 constant IMAGE-TEXT-CONTENT-ADJ
$1000 constant IMAGE-TEXT-TRAILER-ADJ
0 constant DATA-VA
$100000000 constant DATA-SIZE
$1000 constant CODE-OFF
$100000000 constant IMAGE-VA

package BOOT
private
: CHILD-MAIN-BASE ( -- n ) data-base MAIN-BASE-CELL + @ ;
;package
