\ arena-alloc.f - checker arenas on fresh anonymous pages: allocation and
\ growth.

package ARENA-PAGES
private
\ A failed map is rejected as for the store str names.
: ARENA-ALLOC-BYTES-FOR ( n str -- ^u8 ) {: s:str :}
   dup map-anon 0 <> IF drop s REJECTION:MAP-PASS THEN nip ;
global
: ARENA-ALLOC-BYTES ( n -- ^u8 ) s" a checker arena" ARENA-ALLOC-BYTES-FOR ;

: ARENA-ALLOC ( n -- ^n ) ARENA-ALLOC-BYTES CELL-VIEW ;
private
\ The caller names a grown table's element type; the grow words are private, so
\ only the engine packages that EXPORT them do.
CAST: >TABLE ( ^u8 -- ^a )

\ An empty store's base may be stale or another store's, and a store in DATA shares
\ its pages; mremap resizes any other, moving its pages where the system can. A
\ failed map is rejected as for the store str names.
: ARENA-BYTES-GROW-FOR ( ^a n n str -- ^a ) {: base:^ oldbytes:n newbytes:n s:str :}
   oldbytes 0= IF newbytes s ARENA-ALLOC-BYTES-FOR >TABLE EXIT THEN
   base BYTE-VIEW oldbytes REG-DATA-SPAN? IF
      newbytes s ARENA-ALLOC-BYTES-FOR >TABLE {: nb:^ :}
      base nb oldbytes CELL + 1- CELL / ARENA-FRESH-COPY
      base oldbytes ARENA-ABANDON
      nb EXIT
   THEN
   base oldbytes newbytes mremap 0 <> IF
      drop newbytes s REJECTION:MAP-PASS
   THEN ;

: ARENA-BYTES-GROW ( ^a n n -- ^a ) s" a checker arena" ARENA-BYTES-GROW-FOR ;

\ Fits need bytes in the mapping pv holds; capv holds its byte count, 0 before
\ the first mapping. A grow moves the bytes, so an address into them goes stale.
: ARENA-ROOM ( ^^a ^n n n -- ) {: pv:^ capv:^ first:n need:n :}
   capv @ 0= IF first ARENA-ALLOC-BYTES >TABLE pv !  first capv ! THEN
   capv @ BEGIN dup need < WHILE
      dup -1 1 rshift 2 / > IF drop need ELSE 2 * THEN
   REPEAT {: nc:n :}
   nc capv @ > IF pv @ capv @ nc ARENA-BYTES-GROW pv !  nc capv ! THEN ;
;package
