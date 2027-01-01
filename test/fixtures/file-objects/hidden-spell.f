package FILE-OBJECTS-HIDDEN
: FOUND-W ( -- n ) s" W" get-current search-wl 0= if 0 else 1 then ;
FOUND-W constant FOUND-V
public
: FOUND ( -- n ) FOUND-V ;
;package
