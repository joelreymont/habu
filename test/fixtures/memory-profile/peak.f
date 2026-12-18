\ Writes every page of a 64 MB mapping, makes two more hooked calls, a small
\ calloc and its free, then unmaps the mapping, under `hb --memory-profile`:
\ the pages are written between two events. test/memory-profile.f reads the
\ file.
require src/lib/memory.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/os-memory.f

package MEMORY-PROFILE-PEAK
private

$4000000 constant BYTES
: PAGE ( -- n ) OS-MEMORY:PAGE-SIZE ;
\ Every page written, the mapping held in no cell: the word's own.
: WRITE-PAGES ( -- ^u8 )
   BYTES map-anon drop {: p:^ :}
   BYTES PAGE / 0 ?do 1  p i PAGE * +  c! loop  p ;
: CALL-HEAP ( -- ) HEAP:ALLOCATOR 16 ALLOC:BYTES drop  HEAP:ALLOCATOR swap ALLOC:FREE ;

public

: RUN ( -- ) WRITE-PAGES CALL-HEAP  BYTES munmap drop ;

;package
MEMORY-PROFILE-PEAK:RUN
