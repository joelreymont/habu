\ map.f - package MAP's INIT, HASH-KEY and SEED, and maps made and grown
\ through an allocator. A target with no OS generator (wasm) requires
\ src/lib/map-core.f, the rest of MAP, and makes its maps with INIT-KEYED.
\ STORAGE CLASS. CALLER-OWNED: the caller's cells. PROCESS-WIDE: SEED's seed,
\ the stream's next index, and whether HASH-KEY draws from the stream.

require src/lib/map-core.f
require src/lib/entropy.f
require src/lib/allocator.f

package MAP

TYPED-VARIABLE SEEDED bool
variable STREAM-SEED
variable STREAM-NEXT

\ The stream's k-th value: splitmix64's output mix of seed + k * its gamma.
: STREAM@ ( n -- n )
   $9E3779B97F4A7C15 * STREAM-SEED @ +
   dup 30 rshift xor $BF58476D1CE4E5B9 *
   dup 27 rshift xor $94D049BB133111EB *
   dup 31 rshift xor ;

public

\ For a run that must repeat its work: HASH-KEY then draws n's stream from its
\ start. Never for keys others craft; call it while no other task draws.
: SEED ( n -- )
   STREAM-SEED !  0 STREAM-NEXT !  true SEEDED ! ;

\ A SipHash-2-4 key pair, secret until SEED, so crafted keys cannot aim at one
\ probe chain; concurrent draws from the stream get distinct pairs.
: HASH-KEY ( -- n n )
   SEEDED @ 0= if ENTROPY:RANDOM ENTROPY:RANDOM exit then
   2 STREAM-NEXT atomic-add {: k:n :}
   k 1 + STREAM@  k 2 + STREAM@ ;

\ The key lives in the map's cells: a map INITed while building an image keeps
\ it in every run, so a map for crafted keys is INITed at run time.
: INIT ( ^a count -- )
   {: m:^ cap :}
   m cap HASH-KEY INIT-KEYED ;

: IN-KEYED ( ^ALLOC:allocator count n n -- ^n )
   {: al:^ cap:count k0 k1 :}
   cap CELL-COUNT COUNT>N cells {: bytes:n :}
   al bytes ALLOC:BYTES drop CELL-VIEW {: m:^ :}
   m cap k0 k1 INIT-KEYED
   m ;

: IN ( ^ALLOC:allocator count -- ^n )
   HASH-KEY IN-KEYED ;

private

: SET-INTO ( str n ^n -- ) {: key:str value:n m:^ :}
   value m key SET ;

public

\ Room for one more entry at mp: a null map is made, and a map that entry
\ would fill past half is doubled and the old one freed. Keys are not copied:
\ they must live as long as the allocator's memory. The doubled map keeps the
\ old map's hash key.
: ROOM ( ^^n ^ALLOC:allocator -- )
   {: mp:^ al:^ :}
   mp @ {: old:^ :}
   old NULL-PTR = if al 8 >COUNT IN mp ! exit then
   old CAP@ COUNT>N {: cap:n :}
   old COUNT@ COUNT>N 1+ 2 * cap <= if exit then
   al cap 2 * >COUNT
      old HASH-K0-OFF HEADER-FIELD @  old HASH-K1-OFF HEADER-FIELD @
      IN-KEYED {: new:^ :}
   old [: new SET-INTO ;] EACH
   new mp !
   al old BYTE-VIEW ALLOC:FREE ;

;package
