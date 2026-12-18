\ Takes and frees known sizes through named words, under `hb --memory-profile`;
\ test/memory-profile.f reads what each word leaves live. KILL ends the
\ process by SIGKILL with KEEP-PAGES' and KEEP-HEAP's bytes live.
require src/lib/memory.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/os-memory.f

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
\ A heap block grown through ALLOC:RESIZE and kept: the report names
\ GROW-HEAP, past the library's words, as its caller.
: GROW-HEAP ( -- )
   HEAP:ALLOCATOR  HEAP:ALLOCATOR 100 ALLOC:BYTES drop  100 700 ALLOC:RESIZE 2drop ; keep-call
: MAP-A ( -- ^u8 ) 4096 map-anon drop ;
: MAP-B ( -- ^u8 ) 4096 map-anon drop ;
: MAP-C ( -- ^u8 ) 4096 map-anon drop ;
\ The host's page, the profile's unit of written memory.
: PAGE ( -- n ) OS-MEMORY:PAGE-SIZE ;
\ Three pages written, their mapping held in no cell: the word's own.
: TOUCH-PAGES ( -- )
   3 PAGE * map-anon drop {: p:^ :}
   3 0 ?do 1  p i PAGE * +  c! loop ;
variable HELD
\ Two pages written, their mapping held in HELD: the word's own.
: HELD-PAGES ( -- )
   2 PAGE * map-anon drop {: p:^ :}
   p NULL-PTR - HELD !
   2 0 ?do 1  p i PAGE * +  c! loop ;
variable CURSOR
\ Six pages mapped and the first two written; CURSOR holds where those two end.
: MAKE-SIX ( -- n )
   6 PAGE * map-anon drop {: p:^ :}
   2 0 ?do 1  p i PAGE * +  c! loop
   p NULL-PTR - {: a:n :}
   a 2 PAGE * + CURSOR !  a ;
\ Four pages laid over the last four of MAKE-SIX's mapping and written: their
\ span starts where CURSOR points, yet is LAY-PAGES' own.
: LAY-PAGES ( n -- )
   2 PAGE * +  4 PAGE *  MEM-PROT-RW MEM-MAP-PRIVATE-ANON-FIXED MEM-ANON-FD
      MEM-OFF-ZERO mmap NULL-PTR + {: b:^ :}
   4 0 ?do 1  b i PAGE * +  c! loop ;
\ Two levels of generic words, TAKE-FOR the take's and TAKE-VIA, under its
\ owners: the report names OWN-A for 8192 bytes and OWN-B for 4096, never
\ TAKE-VIA. Its call is not its last, a tail call's jump, so it keeps a frame.
\ TAKE-VIA, OWN-A and OWN-B are marked `keep-call`, so none is copied into its
\ caller.
: TAKE-FOR ( n -- ^u8 ) map-anon drop ;
: TAKE-VIA ( n -- ^u8 ) 0 swap TAKE-FOR nip ; keep-call
: OWN-A ( -- ) 8192 TAKE-VIA drop ; keep-call
: OWN-B ( -- ) 4096 TAKE-VIA drop ; keep-call
\ A buffer mapped past 64 KiB, then grown by an mremap that ENLARGE's quotation
\ runs through ACROSS-FORK's `finally`: the report names BIG-RESERVE.
DYNAMIC-BUFFER BIG u8
: GROW-BIG ( -- ) $100000 BIG-RESERVE  $400000 BIG-RESERVE ;
\ Unmapped oldest first, each mapping's span is dropped from before the last.
: UNMAP-OLDEST ( -- )
   MAP-A MAP-B MAP-C {: a:^ b:^ c:^ :}
   a 4096 munmap drop  b 4096 munmap drop  c 4096 munmap drop ;

public

\ Leaves GROW-PAGES 8192 bytes, TOUCH-PAGES three pages, HELD-PAGES two,
\ MAKE-SIX two, LAY-PAGES four, TAKE-FOR 12288 bytes, KEEP-HEAP 500, GROW-HEAP
\ 700 and BIG's growth live, every other word 0.
: RUN ( -- )
   TAKE-PAGES CUT-PAGES
   TAKE-HEAP RESIZE-HEAP FREE-HEAP
   KEEP-PAGES GROW-PAGES drop
   UNMAP-OLDEST
   TOUCH-PAGES HELD-PAGES
   MAKE-SIX LAY-PAGES
   OWN-A OWN-B
   GROW-BIG
   GROW-HEAP
   KEEP-HEAP drop ;

\ Dies by SIGKILL with KEEP-PAGES 4096 bytes and KEEP-HEAP 500 live.
: KILL ( -- )
   KEEP-PAGES drop  KEEP-HEAP drop
   getpid 9 kill drop ;

;package
