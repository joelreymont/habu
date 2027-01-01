package FILE-OBJECTS-RETIRED
: FOUND-RW ( -- n ) s" RW" get-current search-wl 0= if 0 else 1 then ;
FOUND-RW constant FOUND-V
public
: FOUND ( -- n ) FOUND-V ;
;package
