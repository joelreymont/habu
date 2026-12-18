\ Takes a 40 MB heap block, writes every page it touches, takes 256 heap
\ blocks of 1000 bytes on the main thread and writes each, keeps them all live
\ to the exit snapshot, under `hb --memory-profile`, and prints the 40 MB
\ block's bytes; test/memory-profile.f reads whose they are.
require src/lib/memory.f
require src/lib/allocator.f
require src/lib/heap.f
require src/lib/os-memory.f

package MEMORY-PROFILE-BLOCK
private

\ At or above glibc's mmap threshold, so libc maps the block on its own.
$2800000 constant BYTES
: PAGE ( -- n ) OS-MEMORY:PAGE-SIZE ;

\ The block's pages written, a write at most a page from the last.
: KEEP-BLOCK ( -- )
   HEAP:ALLOCATOR BYTES ALLOC:BYTES drop {: p:^ :}
   BYTES 0 ?do 1  p i +  c! PAGE +loop
   1  p BYTES + 1-  c! ;

\ Below the mmap threshold, so the main thread's arena, the brk heap, packs
\ blocks like it into shared pages.
: KEEP-ONE ( -- )
   HEAP:ALLOCATOR 1000 ALLOC:BYTES drop {: p:^ :}
   1  p c!  1  p 999 +  c! ;

: KEEP-SMALL ( -- ) 256 0 ?do KEEP-ONE loop ;

public

: RUN ( -- ) KEEP-BLOCK  KEEP-SMALL  BYTES . cr ;

;package
MEMORY-PROFILE-BLOCK:RUN
