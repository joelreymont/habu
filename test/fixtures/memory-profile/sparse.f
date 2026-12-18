\ Writes every other page of a mapping, then every page of one the kernel lays
\ right below it and merges with it, under `hb --memory-profile`, and prints the
\ dense mapping's bytes; test/memory-profile.f reads whose they are.
require src/core/exit-status.f
require src/lib/memory.f
require src/lib/os-memory.f

package MEMORY-PROFILE-SPARSE
private

\ More one-page runs than PAGEMAP_SCAN's kernel buffer holds at 16 KiB pages
\ (2048), and more than the scan area holds before it doubles past that.
2500 constant RUNS
\ The sparse mapping's pages; the dense one as large, so that no gap above the
\ sparse one fits it and the kernel lays it right below.
RUNS 2 * constant SPAN

: PAGE ( -- n ) OS-MEMORY:PAGE-SIZE ;

: SPARSE-PAGES ( -- ^u8 )
   SPAN PAGE * map-anon drop {: p:^ :}
   RUNS 0 ?do 1  p i 2 * PAGE * +  c! loop
   p ;

\ Its map-anon doubles the live bytes, so the hook takes a snapshot then.
: DENSE-PAGES ( -- ^u8 )
   SPAN PAGE * map-anon drop {: p:^ :}
   SPAN 0 ?do 1  p i PAGE * +  c! loop
   p ;

public

: RUN ( -- )
   SPARSE-PAGES DENSE-PAGES {: sparse:^ dense:^ :}
   dense NULL-PTR - SPAN PAGE * +  sparse NULL-PTR - <> if
      s" memory-profile sparse: the dense mapping is not right below the sparse one"
      EXIT-STATUS:FAILURE die
   then
   SPAN PAGE * . cr ;

;package
MEMORY-PROFILE-SPARSE:RUN
