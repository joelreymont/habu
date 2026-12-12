\ arena-pages.f - growable stores on fresh anonymous pages: copy, zeroing and
\ release.

\ A cell no binding has reached.
-1 constant UNBOUND

\ --- growable checker arenas --------------------------------------------
package ARENA-PAGES
private EXPORT BOOT:data-base
\ An address's DATA offset, measured from the null so neither pointer is viewed.
: DATA-OFF ( ^a -- n ) PTR>N data-base PTR>N - ;
global

: ARENA-COPY ( ^u8 SPAN:span<u8> -- )
   span> {: src:^ dst:^ n:n :}
   0
   begin dup CELL + n <= while
      src over + CELL-VIEW @  over dst swap + CELL-VIEW !
      CELL +
   repeat
   begin dup n < while
      src over + c@  over dst swap + c!
      1 +
   repeat
   drop ;

: ARENA-ZERO ( SPAN:span<u8> -- )
   span> {: dst:^ u:n :}
   u CELL / CELL * {: bulk:n :}
   0
   begin dup bulk < while
      0 over dst + CELL-VIEW ! CELL +
   repeat
   begin dup u < while
      0 over dst + c! 1+
   repeat drop ;

\ A caller of either copy holding a byte count passes it rounded up to cells.
\ The rounded read stays mapped because every source is a page-granular map-anon
\ mapping or lies inside DATA; the rounded write stays inside the destination
\ because that is a fresh map-anon mapping (whole pages) or CHECKER-REG:GROW's
\ whole cells at a build's `here`.
: ARENA-CELLS-COPY ( ^a ^a n -- ) {: src:^ dst:^ n:n :}
   n 0 ?do
      src i cells + BYTE-VIEW CELL-VIEW @  dst i cells + BYTE-VIEW CELL-VIEW !
   loop ;

\ Copies into a fresh map-anon mapping, which reads zero already: no zero cell is
\ written, so a page of zeroes holds no memory.
: ARENA-FRESH-COPY ( ^a ^a n -- ) {: src:^ dst:^ n:n :}
   n 0 ?do
      src i cells + BYTE-VIEW CELL-VIEW @
      dup 0 <> IF dst i cells + BYTE-VIEW CELL-VIEW ! ELSE drop THEN
   loop ;

\ Stores n unless the cell holds n already: a zero stored over a page not
\ written since its map would make the page resident.
: ARENA-CELL! ( n ^n -- ) 2dup @ = IF 2drop EXIT THEN ! ;

: ARENA-CELLS-UNBOUND ( ^n n n -- ) {: base:^ from:n to:n :}
   from begin dup to < while {: i:n :}
      UNBOUND i cells base + !
      i 1 +
   repeat drop ;

\ Zeroes cells from..to-1, storing only over a non-zero cell, so a page no
\ store reached holds no memory.
: ARENA-CELLS-ZERO ( ^n n n -- ) {: base:^ from:n to:n :}
   from begin dup to < while
      dup cells base + dup @ 0 <> IF 0 swap ! ELSE drop THEN
      1 +
   repeat drop ;

\ Validates the allocation capacity, not only the live prefix being copied. The
\ subtraction follows the ordered bounds checks, so the end address cannot wrap.
: REG-DATA-SPAN? ( ^u8 n -- bool ) {: base:^ cap:n :}
   cap 0 < 0=  base data-base < 0= and  base here <= and
   dup IF drop cap here base - <= THEN ;
;package

: ARENA-UNMAP ( ^a n -- )
   {: base:^ bytes:n :}
   bytes 0= IF EXIT THEN
   base bytes munmap 0 <> IF s" checker: arena munmap failed" EXIT-STATUS:SYSTEM die THEN ;

\ A store in image DATA is zeroed: it is still baked, so its bytes do not
\ depend on how writes and the grow interleave, and a stale pointer into it
\ reads zeros.
: ARENA-ABANDON ( ^a n -- ) {: base:^ bytes:n :}
   base BYTE-VIEW bytes REG-DATA-SPAN? IF base BYTE-VIEW bytes >span ARENA-ZERO EXIT THEN
   base bytes ARENA-UNMAP ;
