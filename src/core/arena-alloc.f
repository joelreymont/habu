\ arena-alloc.f - checker arenas on fresh anonymous memory: allocation and
\ growth.

package ARENA-PAGES
private
\ A failed map is rejected as for the store str names.
: MAP-BYTES ( n str -- ^u8 ) {: s:str :}
   dup map-anon 0 <> IF drop s REJECTION:MAP-PASS THEN nip ;

\ A block for n bytes: the newest released one of its size, else the chunk's
\ next, from a fresh chunk when the newest chunk has no room for it.
: POOL-TAKE ( n str -- ^u8 ) {: n:n s:str :}
   n POOL-SIZE {: ix:n size:n :}
   ix POOL-LIST @ {: at:n :}
   at 0 <> IF
      at >BLOCK CELL-VIEW @  ix POOL-LIST !
      0  at >BLOCK CELL-VIEW !
      at >BLOCK size block-note
      at >BLOCK EXIT
   THEN
   CHUNK @ 0=  CHUNK-AT @ size + CHUNK-BYTES > or IF
      CHUNK-BYTES s MAP-BYTES {: c:^ :}
      CHUNK @  c CELL-VIEW !
      c PTR>N CHUNK !   POOL-MIN CHUNK-AT !
   THEN
   CHUNK @ CHUNK-AT @ + >BLOCK {: b:^ :}
   CHUNK-AT @ size + CHUNK-AT !
   b size block-note
   b ;

: ARENA-ALLOC-BYTES-FOR ( n str -- ^u8 ) {: n:n s:str :}
   n 0 >  n POOL-MAX <= and IF n s POOL-TAKE EXIT THEN
   n s MAP-BYTES ;
global
\ Its bytes go back only through ARENA-UNMAP, ARENA-ABANDON or a grow word, with
\ the count taken: a block given munmap or another count corrupts its neighbours.
: ARENA-ALLOC-BYTES ( n -- ^u8 ) s" a checker arena" ARENA-ALLOC-BYTES-FOR ;

: ARENA-ALLOC ( n -- ^n ) ARENA-ALLOC-BYTES CELL-VIEW ;
private
\ The caller names a grown table's element type; the grow words are private, so
\ only the engine packages that EXPORT them do.
CAST: >TABLE ( ^u8 -- ^a )

\ An empty store's base may be stale or another store's, and a store in DATA or
\ the pool shares its pages; mremap resizes any other, moving its pages where
\ the system can. A failed map is rejected as for the store str names.
: ARENA-BYTES-GROW-FOR ( ^a n n str -- ^a ) {: base:^ oldbytes:n newbytes:n s:str :}
   oldbytes 0= IF newbytes s ARENA-ALLOC-BYTES-FOR >TABLE EXIT THEN
   base BYTE-VIEW oldbytes REG-DATA-SPAN?  base POOL? or IF
      newbytes s ARENA-ALLOC-BYTES-FOR >TABLE {: nb:^ :}
      base nb oldbytes newbytes min CELL + 1- CELL / ARENA-FRESH-COPY
      base oldbytes ARENA-ABANDON
      nb EXIT
   THEN
   base oldbytes newbytes mremap 0 <> IF
      drop newbytes s REJECTION:MAP-PASS
   THEN ;

: ARENA-BYTES-GROW ( ^a n n -- ^a ) s" a checker arena" ARENA-BYTES-GROW-FOR ;

\ Fits need bytes in the store pv holds; capv holds its byte count, 0 before
\ the first. A grow moves the bytes, so an address into them goes stale.
: ARENA-ROOM ( ^^a ^n n n -- ) {: pv:^ capv:^ first:n need:n :}
   capv @ 0= IF first ARENA-ALLOC-BYTES >TABLE pv !  first capv ! THEN
   capv @ BEGIN dup need < WHILE
      dup -1 1 rshift 2 / > IF drop need ELSE 2 * THEN
   REPEAT {: nc:n :}
   nc capv @ > IF pv @ capv @ nc ARENA-BYTES-GROW pv !  nc capv ! THEN ;
;package
