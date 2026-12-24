\ layout.f -- macos-aarch64 executable/data layout constants. IMAGE-VA is the
\ address the file's first byte maps at.

$D8 constant IMAGE-TEXT-SIZE-OFF
0 constant IMAGE-TEXT-CONTENT-ADJ
$1000 constant IMAGE-TEXT-TRAILER-ADJ
$44000000000 constant DATA-VA
$10000000000 constant DATA-SIZE
$1000 constant CODE-OFF
$100000000 constant IMAGE-VA

package BOOT
private
DATA-VA constant CHILD-MAIN-BASE
;package
