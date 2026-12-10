\ Takes and frees known sizes through named words, under `hb --memory-profile`;
\ test/memory-profile.f reads what each word leaves live. KILL ends the
\ process by SIGKILL with KEEP-PAGES' and KEEP-HEAP's bytes live.
require src/lib/memory.f
require src/lib/allocator.f
require src/lib/heap.f

package MEMORY-PROFILE-TAKES
private

: TAKE-PAGES ( -- ^u8 ) 12288 map-anon drop ;
\ The first page, then the other two: the kernel cuts the mapping.
: CUT-PAGES ( ^u8 -- ) {: p:^ :}
   p 4096 munmap drop
   p 4096 + 8192 munmap drop ;
: KEEP-PAGES ( -- ^u8 ) 4096 map-anon drop ;
: GROW-PAGES ( ^u8 -- ^u8 ) 4096 8192 mremap drop ;
: TAKE-HEAP ( -- ^u8 ) HEAP:ALLOCATOR 1000 ALLOC:BYTES drop ;
: RESIZE-HEAP ( ^u8 -- ^u8 ) HEAP:ALLOCATOR swap 1000 3000 ALLOC:RESIZE drop ;
: FREE-HEAP ( ^u8 -- ) HEAP:ALLOCATOR swap ALLOC:FREE ;
: KEEP-HEAP ( -- ^u8 ) HEAP:ALLOCATOR 500 ALLOC:BYTES drop ;
: MAP-A ( -- ^u8 ) 4096 map-anon drop ;
: MAP-B ( -- ^u8 ) 4096 map-anon drop ;
: MAP-C ( -- ^u8 ) 4096 map-anon drop ;
\ Three pages written, their mapping held in no cell: the word's own.
: TOUCH-PAGES ( -- )
   12288 map-anon drop {: p:^ :}
   3 0 ?do 1  p i 4096 * +  c! loop ;
variable HELD
\ Two pages written, their mapping held in HELD: HELD's table.
: HELD-PAGES ( -- )
   8192 map-anon drop {: p:^ :}
   p NULL-PTR - HELD !
   2 0 ?do 1  p i 4096 * +  c! loop ;
\ Unmapped oldest first, each mapping's span is dropped from before the last.
: UNMAP-OLDEST ( -- )
   MAP-A MAP-B MAP-C {: a:^ b:^ c:^ :}
   a 4096 munmap drop  b 4096 munmap drop  c 4096 munmap drop ;

public

\ Leaves GROW-PAGES 8192 bytes, TOUCH-PAGES 12288, HELD-PAGES 8192 and
\ KEEP-HEAP 500 live, every other word 0.
: RUN ( -- )
   TAKE-PAGES CUT-PAGES
   TAKE-HEAP RESIZE-HEAP FREE-HEAP
   KEEP-PAGES GROW-PAGES drop
   UNMAP-OLDEST
   TOUCH-PAGES HELD-PAGES
   KEEP-HEAP drop ;

\ Dies by SIGKILL with KEEP-PAGES 4096 bytes and KEEP-HEAP 500 live.
: KILL ( -- )
   KEEP-PAGES drop  KEEP-HEAP drop
   getpid 9 kill drop ;

;package
