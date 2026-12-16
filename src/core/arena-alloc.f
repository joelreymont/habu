\ arena-alloc.f - checker arenas on fresh anonymous pages: allocation and
\ growth.

: ARENA-ALLOC-BYTES ( n -- ^u8 )
   dup map-anon 0 <> IF drop s" a checker arena" REJECTION:MAP-PASS THEN nip ;

: ARENA-ALLOC ( n -- ^n ) ARENA-ALLOC-BYTES CELL-VIEW ;

package ARENA-PAGES
private
\ The caller names a grown table's element type; the grow words are private, so
\ only the engine packages that EXPORT them do.
CAST: >TABLE ( ^u8 -- ^a )

\ An empty store's base may be stale or another store's, and a store in DATA shares
\ its pages; mremap resizes any other, moving its pages where the system can.
: ARENA-BYTES-GROW ( ^a n n -- ^a ) {: base:^ oldbytes:n newbytes:n :}
   oldbytes 0= IF newbytes ARENA-ALLOC-BYTES >TABLE EXIT THEN
   base BYTE-VIEW oldbytes REG-DATA-SPAN? IF
      newbytes ARENA-ALLOC-BYTES >TABLE {: nb:^ :}
      base nb oldbytes CELL + 1- CELL / ARENA-FRESH-COPY
      base oldbytes ARENA-ABANDON
      nb EXIT
   THEN
   base oldbytes newbytes mremap 0 <> IF
      drop newbytes s" a checker arena" REJECTION:MAP-PASS
   THEN ;

\ Fits need bytes in the mapping pv holds; capv holds its byte count, 0 before
\ the first mapping. A grow moves the bytes, so an address into them goes stale.
: ARENA-ROOM ( ^^a ^n n n -- ) {: pv:^ capv:^ first:n need:n :}
   capv @ 0= IF first ARENA-ALLOC-BYTES >TABLE pv !  first capv ! THEN
   capv @ BEGIN dup need < WHILE
      dup -1 1 rshift 2 / > IF drop need ELSE 2 * THEN
   REPEAT {: nc:n :}
   nc capv @ > IF pv @ capv @ nc ARENA-BYTES-GROW pv !  nc capv ! THEN ;
;package
