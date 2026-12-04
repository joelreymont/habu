\ os-memory-test.f - OS-MEMORY:TOUCHED+ over fresh anonymous mappings of four
\ host pages: the pages a store touched come back as one merged run each,
\ clipped to the range asked.
\ Run: bin/hb --load src/lib/os-memory-test.f

require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/os-memory.f

package OS-MEMORY-TEST

: PS ( -- n ) OS-MEMORY:PAGE-SIZE ;

: MAP ( -- ^u8 ) 4 PS * MEM-ALLOC-BYTES drop ;

: UNMAP ( ^u8 -- ) 4 PS * MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

\ Stores a non-zero byte at offset off.
: TOUCH ( ^u8 n -- ) + 1 swap c! ;

: AT= ( ^VEC:vector<n> n n -- ) {: v:^ k:n want:n :}
   v k VEC:AT @ want T= ;

\ TOUCHED+ over the n bytes at the address answers exactly the run from to.
: ONE-RUN ( ^u8 n n n -- ) {: at:^ len:n from:n to:n :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   at len v OS-MEMORY:TOUCHED+
   v VEC:COUNT 2 T=
   v 0 from AT=  v 1 to AT=
   v VEC:DELETE ;

: ONE-PAGE ( -- )
   s" a store in page 2 answers that page" T-LABEL
   MAP {: m:^ :}
   m 2 PS * 7 + TOUCH
   m 4 PS *  2 PS *  3 PS *  ONE-RUN
   m UNMAP ;

: MERGED ( -- )
   s" stores in pages 0 and 1 answer one run" T-LABEL
   MAP {: m:^ :}
   m 0 TOUCH  m PS TOUCH
   m 4 PS *  0  2 PS *  ONE-RUN
   m UNMAP ;

: FRESH ( -- )
   s" a fresh mapping answers no run" T-LABEL
   MAP {: m:^ :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   m 4 PS * v OS-MEMORY:TOUCHED+
   v VEC:COUNT 0 T=
   v VEC:DELETE
   m UNMAP ;

\ Pages 1 and 2 are touched; the range runs from mid page 1 to mid page 2.
: CLIPPED ( -- )
   s" a range from mid-page clips its run" T-LABEL
   MAP {: m:^ :}
   m PS TOUCH  m 2 PS * TOUCH
   m PS + PS 2 / +  PS  0 PS  ONE-RUN
   m UNMAP ;

public

\ macOS answers the whole range, and so does Windows, whose anonymous mapping
\ is committed whole: only CLIPPED holds there.
: RUN ( -- )
   T-RESET
   HB-TARGET-MACOS? HB-TARGET-WINDOWS? or 0= if ONE-PAGE MERGED FRESH then
   CLIPPED ;

;package

OS-MEMORY-TEST:RUN
T-REPORT
