\ storage.f - WSTORE, DYNAMIC-BUFFER in a generated module: test/wasm/storage-test.f
\ builds each public word as a module's entry, runs it and checks every line it
\ prints. Each entry starts in a fresh module, its free list empty and its
\ memory ending at its image's last page, P below.
package WSTORE
private

DYNAMIC-BUFFER BYTES u8
DYNAMIC-BUFFER CELLS n
DYNAMIC-BUFFER PTRS ^u8
DYNAMIC-BUFFER A u8
DYNAMIC-BUFFER B u8
DYNAMIC-BUFFER C u8
STRUCTURE triple DERIVE addr FIELD a n FIELD b n FIELD c n ;STRUCTURE
DYNAMIC-BUFFER WIDE triple
PTR-VARIABLE FIRST
PTR-VARIABLE SECOND

STRUCTURE sample OPAQUE DERIVE addr
   FIELD number n
   FIELD value r
;STRUCTURE
2 TYPED-BUFFER SAMPLES sample

: SAME ( ^a ^a -- n )
   = if 1 else 0 then ;

: PAST-MEMORY ( -- )  $100000000 BYTES-RESERVE ;
: PAST-MEMORY32 ( -- )  $1000000000000 BYTES-RESERVE ;

: GROW ( -- )
   100 BYTES-RESERVE
   77 103 BYTES c!
   70000 BYTES-RESERVE
   103 BYTES c@ .
   88 69999 BYTES c!
   69999 BYTES c@ .
   3 CELLS-RESERVE
   312 2 CELLS !
   2 CELLS @ .
   2 PTRS-RESERVE
   0 BYTES 1 PTRS !
   1 PTRS @ 0 BYTES SAME . ;

: REJECT ( -- )
   ['] PAST-MEMORY catch .
   ['] PAST-MEMORY32 catch .
   103 BYTES c@ .
   69999 BYTES c@ . ;

: REUSE ( -- )
   0 BYTES FIRST !
   BYTES-RELEASE
   BYTES-RELEASE
   70000 BYTES-RESERVE
   0 BYTES FIRST @ SAME .
   103 BYTES c@ .
   69999 BYTES c@ . ;

public

: FRACTIONAL ( -- )
   0 WIDE-RESERVE
   1 WIDE-RESERVE
   7 0 WIDE TRIPLE-A byte-view 63 + c!
   1 WIDE drop
   3 WIDE-RESERVE
   0 WIDE TRIPLE-A byte-view 63 + c@ .
   4 WIDE drop ;

: RECORD ( -- )
   23 0 SAMPLES SAMPLE-NUMBER !  1.25 0 SAMPLES SAMPLE-VALUE !
   47 1 SAMPLES SAMPLE-NUMBER !  -2.5 1 SAMPLES SAMPLE-VALUE !
   0 SAMPLES SAMPLE-NUMBER @ .  0 SAMPLES SAMPLE-VALUE @ f.
   1 SAMPLES SAMPLE-NUMBER @ .  1 SAMPLES SAMPLE-VALUE @ f. ;

\ One buffer's life as on the native target. 100 bytes hold index 103: the
\ capacity is the request rounded up to a cell. Growing to 70000 bytes maps two
\ pages past the heap's region, copies the block's bytes and frees the block. A
\ rejected reserve throws its code and keeps the mapping and its capacity:
\ 4 GiB, which memory.grow rejects, and 2^48 bytes, more pages than memory32 has.
\ Reserving a released buffer again takes its two pages back, cleared.
: BUFFER ( -- )
   GROW REJECT REUSE
   BYTES-RELEASE CELLS-RELEASE PTRS-RELEASE ;

\ One-page neighbours A, B, C, freed as A, C, B, join into one run.
: HOLES ( -- )
   65536 A-RESERVE  65536 B-RESERVE  65536 C-RESERVE
   0 A FIRST !  0 B SECOND !
   5 100 B c!
   A-RELEASE  C-RELEASE  B-RELEASE
   196608 A-RESERVE
   0 A FIRST @ SAME .
   65636 A c@ .
   A-RELEASE
   65536 B-RESERVE
   0 B FIRST @ SAME .
   131072 C-RESERVE
   0 C SECOND @ SAME .
   B-RELEASE  C-RELEASE ;

\ TWICE frees a mapped page twice, and INSIDE the second of two neighbouring
\ pages again after both joined one run. Each run then overlaps a free one, so
\ its second free traps, after the lines of the maps and frees before it.
: TWICE ( -- )
   65536 map-anon . {: p:^ :}
   p 65536 munmap .
   p 65536 munmap . ;

: INSIDE ( -- )
   65536 map-anon . {: p:^ :}
   65536 map-anon . {: q:^ :}
   q byte-view p byte-view - .
   p 65536 munmap .
   q 65536 munmap .
   q 65536 munmap . ;

\ Frees a mapped page with a zero length, at an address inside it, with a
\ negative length, and at the address 2^32 past it, which no memory offset is
\ and which wraps to it in 32 bits: each answers -1 and leaves the free list as
\ it was, so the page then frees, maps back whole and frees again.
: REJECTED ( -- )
   65536 map-anon . {: p:^ :}
   p 0 munmap .
   p byte-view 100 + 65536 munmap .
   p -65536 munmap .
   p $100000001 munmap .
   p byte-view $100000000 + 65536 munmap .
   p 65536 munmap .
   65536 map-anon . {: q:^ :}
   q p SAME .
   q 65536 munmap . ;

\ A 64 KiB buffer at memory's end, doubled to 8 MiB, stays and keeps its byte;
\ memory grows by the buffer alone, so the next page maps right past its end.
: DOUBLING ( -- )
   65536 BYTES-RESERVE
   0 BYTES FIRST !
   77 0 BYTES c!
   8 1 do  65536 i lshift BYTES-RESERVE  loop
   0 BYTES FIRST @ SAME .
   0 BYTES c@ .
   65536 map-anon . {: q:^ :}
   q byte-view 0 BYTES - . ;

private

\ A page grows into the first page of the three-page free run after it, cleared
\ of the run's node; the next page maps the first of the two pages left.
: FOLLOWED ( -- )
   65536 map-anon . {: p:^ :}
   196608 map-anon . {: q:^ :}
   5 p byte-view c!
   q 196608 munmap .
   p 65536 131072 mremap .  p SAME .
   p byte-view c@ .
   p byte-view 65544 + c@ .
   65536 map-anon . {: r:^ :}
   r byte-view p byte-view - . ;

\ A page grows to three through the free page after it, which ends memory, and one
\ page grown: it stays, the free page's node cleared, and no free run is left.
: SHORT ( -- )
   65536 map-anon . {: p:^ :}
   65536 map-anon . {: q:^ :}
   5 p byte-view c!
   q 65536 munmap .
   p 65536 196608 mremap .  p SAME .
   p byte-view c@ .
   p byte-view 65544 + c@ .
   6 p byte-view 196607 + c!  p byte-view 196607 + c@ .
   65536 map-anon . {: r:^ :}
   r byte-view p byte-view - . ;

\ A page with a mapped page after it moves to grow, its last byte copied, and
\ its old page maps back.
: MOVED ( -- )
   65536 map-anon . {: p:^ :}
   65536 map-anon . drop
   9 p byte-view 65535 + c!
   p 65536 131072 mremap . {: m:^ :}
   m p SAME .
   m byte-view 65535 + c@ .
   65536 map-anon . {: r:^ :}
   r p SAME . ;

\ Three pages shrunk to 100 bytes keep their first page and its byte; the next
\ page takes the freed tail.
: SHRUNK ( -- )
   196608 map-anon . {: p:^ :}
   3 p byte-view c!
   p 196608 100 mremap .  p SAME .
   p byte-view c@ .
   65536 map-anon . {: q:^ :}
   q byte-view p byte-view - . ;

\ Sizes 0, -65536 and 2^32 (no growth at memory's end or move holds it) answer
\ the page and -1; it keeps its byte, and the next page maps past it.
: UNRESIZED ( -- )
   65536 map-anon . {: p:^ :}
   7 p byte-view c!
   p 65536 0 mremap .  p SAME .
   p 65536 -65536 mremap .  p SAME .
   p 65536 $100000000 mremap .  p SAME .
   p byte-view c@ .
   65536 map-anon . {: q:^ :}
   q byte-view p byte-view - . ;

public

\ The resize cases, ordered so each leaves no free run or one free page ending
\ memory that the next case's first page takes.
: REMAP ( -- )
   FOLLOWED SHORT MOVED SHRUNK UNRESIZED ;

false [if] \ off until dot habu-add-the-checks-a49d054d
: PAST-CAP ( -- )  104 BYTES drop ;
: AT-CAP ( -- )  70000 BYTES drop ;
: NEGATIVE-IDX ( -- )  -1 BYTES drop ;
: RELEASED ( -- )  0 BYTES drop ;
: NEGATIVE-COUNT ( -- )  -1 BYTES-RESERVE ;
: WIDE-COUNT ( -- )  $7FFFFFFFFFFFFFFF PTRS-RESERVE ;
: WIDE-PAST ( -- ) 2 WIDE drop ;
: WIDE-PAST-GROWN ( -- ) 5 WIDE drop ;

\ A buffer rejects an index past its capacity, a negative one and any after
\ release; a reserve rejects a negative count and one whose bytes overflow.
\ The accessor bounds by its declared width.
: BOUNDS ( -- )
   100 BYTES-RESERVE
   ['] PAST-CAP catch .
   ['] NEGATIVE-COUNT catch .
   ['] NEGATIVE-IDX catch .
   ['] WIDE-COUNT catch .
   70000 BYTES-RESERVE
   ['] AT-CAP catch .
   BYTES-RELEASE
   ['] RELEASED catch .
   0 WIDE-RESERVE
   ['] WIDE-PAST catch .
   1 WIDE-RESERVE
   ['] WIDE-PAST catch .
   3 WIDE-RESERVE
   ['] WIDE-PAST-GROWN catch .
   WIDE-RELEASE ;
[then]

;package
