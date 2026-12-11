\ Marks DATA cells, one per SCRATCH-ALLOT, until (MARK) has replaced both the
\ address-cell index and its entries' mapping, under `hb --memory-profile`;
\ test/memory-profile.f reads which word their mappings are recorded under.
\ BUILD and RELEASE each run FILL, so a return address into one is never left
\ where the other's callers lie, then print the bytes FILL left mapped: the
\ index's and the entries'. The print keeps FILL's call from being a tail call,
\ which would leave the word out of the caller chain.
package MEMORY-PROFILE-INDEX
private

CAST: >CELL ( n -- ^n )

: HEAD ( n -- n ) DATA-VA RELOC:XTCELL-N-CELL + + >CELL @ ;
: INDEX ( -- n ) DATA-VA ADDRESS-CELLS:INDEX-CELL + >CELL @ ;
: BASE ( -- n ) ADDRESS-CELLS:BASE-FIELD HEAD ;

: FILL ( -- ) INDEX BASE {: index:n base:n :}
   begin  1 cells SCRATCH-ALLOT  INDEX index <>  BASE base <> and until ;

\ The index's bytes, its slots and header, and the entries'.
: HELD. ( -- )
   INDEX >CELL @ cells ADDRESS-CELLS:INDEX-HEADER +
   ADDRESS-CELLS:CAP-FIELD HEAD cells +  . cr ;

public
: BUILD ( -- ) FILL HELD. ;
: RELEASE ( -- ) FILL HELD. ;
;package
