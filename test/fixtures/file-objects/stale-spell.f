\ A compile-time global probe before an unrelated package's same-named word.
: STALE-FOUND ( -- n ) s" V" get-current search-wl 0= if 0 else 1 then ;
STALE-FOUND constant STALE-V
package FILE-OBJECTS-STALE-SPELL public variable V ;package
