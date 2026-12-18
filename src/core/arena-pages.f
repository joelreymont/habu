\ arena-pages.f - growable stores on fresh anonymous memory: copy, zeroing and
\ release.
\
\ The pool: a block of at most POOL-MAX bytes is cut from a chunk the stores
\ share, so a store of a few entries takes no page of its own; a larger one is
\ a mapping of its own. A block is the power of two from POOL-MIN up that
\ holds its bytes. A chunk's first cell holds the chunk mapped before it, and
\ no chunk is unmapped. A released block is zeroed, so a block reads as a
\ fresh mapping does, and is listed with its size's through its first cell.
\ STORAGE CLASS. PROCESS-WIDE, with no lock: only the main thread compiles and
\ loads; a task's ARENA-UNMAP releases a mapping, reading the chunks alone.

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
\ mapping, a pool block of whole cells, or lies inside DATA; the rounded write
\ stays inside the destination because that is a fresh map-anon mapping (whole
\ pages), a pool block or CHECKER-REG:GROW's whole cells at a build's `here`.
: ARENA-CELLS-COPY ( ^a ^a n -- ) {: src:^ dst:^ n:n :}
   n 0 ?do
      src i cells + BYTE-VIEW CELL-VIEW @  dst i cells + BYTE-VIEW CELL-VIEW !
   loop ;

\ Copies into a fresh map-anon mapping or pool block, which reads zero already:
\ no zero cell is written, so a page of zeroes holds no memory.
: ARENA-FRESH-COPY ( ^a ^a n -- ) {: src:^ dst:^ n:n :}
   n 0 ?do
      src i cells + BYTE-VIEW CELL-VIEW @
      dup 0 <> IF dst i cells + BYTE-VIEW CELL-VIEW ! ELSE drop THEN
   loop ;

\ Stores n unless the cell holds n already: a zero stored over a page not
\ written since its map would make the page resident.
: ARENA-CELL! ( n ^n -- ) 2dup @ = IF 2drop EXIT THEN ! ;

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
private
EXPORT BOOT:scratch-cell-mark
EXPORT BOOT:block-note
$40 constant POOL-MIN
$2000 constant POOL-MAX
$20000 constant CHUNK-BYTES      \ a multiple of every target's page
variable CHUNK   CHUNK scratch-cell-mark         \ the newest chunk's address, 0 for none
variable CHUNK-AT   CHUNK-AT scratch-cell-mark   \ the bytes of it that blocks hold

CAST: >BLOCK ( n -- ^u8 )

\ The list index and the bytes of the block that holds n bytes.
: POOL-SIZE ( n -- n n ) {: n:n :}
   0 POOL-MIN begin dup n < while 2 * swap 1 + swap repeat ;

POOL-MAX POOL-SIZE drop 1 + constant POOL-SIZES
\ By size, the newest released block's address, 0 for none.
create POOL-LISTS POOL-SIZES cells SCRATCH-ALLOT

: POOL-LIST ( n -- ^n ) cells POOL-LISTS + CELL-VIEW ;

\ Whether the address lies in a chunk.
: POOL? ( ^a -- bool ) PTR>N {: at:n :}
   CHUNK @ begin
      dup 0 <> IF dup at >  over CHUNK-BYTES + at <= or ELSE 0 0 <> THEN
   while >BLOCK CELL-VIEW @ repeat
   0 <> ;

: POOL-GIVE ( ^a n -- ) {: base:^ bytes:n :}
   bytes POOL-SIZE {: ix:n size:n :}
   base 0 block-note
   base BYTE-VIEW CELL-VIEW 0 size CELL / ARENA-CELLS-ZERO
   ix POOL-LIST @  base BYTE-VIEW CELL-VIEW !
   base PTR>N  ix POOL-LIST ! ;
global

\ Gives back the bytes at base: a pool block to its list, a mapping to the
\ system.
: ARENA-UNMAP ( ^a n -- )
   {: base:^ bytes:n :}
   bytes 0= IF EXIT THEN
   base POOL? IF base bytes POOL-GIVE EXIT THEN
   base bytes munmap 0 <> IF s" checker: arena munmap failed" EXIT-STATUS:SYSTEM die THEN ;

\ A store in image DATA is zeroed: it is still baked, so its bytes do not
\ depend on how writes and the grow interleave, and a stale pointer into it
\ reads zeros.
: ARENA-ABANDON ( ^a n -- ) {: base:^ bytes:n :}
   base BYTE-VIEW bytes REG-DATA-SPAN? IF base BYTE-VIEW bytes >span ARENA-ZERO EXIT THEN
   base bytes ARENA-UNMAP ;
;package
