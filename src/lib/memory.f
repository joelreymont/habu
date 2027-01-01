\ memory.f - checked OS-backed mappings for runtime-sized storage; `create ...
\ allot` is for dictionary-sized static storage. A mapping is whole pages, so
\ storage much smaller than STACK-ABI:PAGE-BYTES belongs on HEAP:ALLOCATOR or in
\ an arena; MEM is for page-sized storage, allocator internals and storage below
\ the FFI. A failed mmap throws E-MEM-MAP; a munmap that fails writes
\ "memory: unmap failed" and exits 71, bypassing catch.
\ ALLOC-ALIGNED asks for its bytes at NEXT-ALIGNED, a hint that is not
\ MAP_FIXED, while they end by ALIGNED-END, and takes an answer at a MEM-64K
\ multiple wherever it is. Another answer is released, and the bytes are mapped
\ again SLACK longer and trimmed to the first multiple; ALIGNED-END is that
\ map's end. NEXT-ALIGNED then holds the chunk's end rounded up to MEM-64K.
\ Where a memory limit refuses the SLACK, a map TRIM longer is asked for, and a
\ refusal of that one throws, naming the bytes the caller asked for.
\ Linux's top-down layout places a map at the top of the highest free stretch
\ that fits, so a 64 MiB SLACK puts a realigned chunk at the bottom of one, and
\ the asks after it walk up through the rest; the bound stops the walk at that
\ map's end in the bottom-up layout, whose free space reaches the stack. Other
\ targets map without the hint, and SLACK is TRIM.
\ STORAGE CLASS. CALLER-OWNED: the caller releases every mapping. WITH-BYTES's
\ and WITH-RECORD's scopes are TASK-LOCAL: their chunks hang off one head cell
\ in the MEM-ABI band (src/habu/layout.f), a halted task unwinds its scopes at
\ TASK:PAUSE, and MEM:RELEASE-SCOPES unmaps a freed region's chunks.
\ PROCESS-WIDE: NEXT-ALIGNED and ALIGNED-END, which every task reads and
\ writes without a lock; a raced or stale value costs one realignment.

s" src/lib/error.f" required
require src/lib/number/arithmetic.f
require src/lib/span.f
require src/lib/adt/nullable.f

$10000 constant MEM-64K
$7FFFFFFFFFFFFFFF constant MEM-MAX-N
MEM-MAX-N MEM-64K / constant MEM-MAX-64K-BUFFERS
1 cells constant MEM-CELL-BYTES
MEM-MAX-N MEM-CELL-BYTES / constant MEM-MAX-CELLS

0 constant MEM-ADDR-ANY
0 constant MEM-PROT-NONE
3 constant MEM-PROT-RW
1 constant MEM-MAP-SHARED
$1002 constant MEM-MAP-PRIVATE-ANON
$1012 constant MEM-MAP-PRIVATE-ANON-FIXED   \ the engine's mmap treats $10 as MAP_FIXED on every target
-1 constant MEM-ANON-FD
0 constant MEM-OFF-ZERO

: MEM-64K-BYTES ( n -- n )
   MEM-64K * ;

: MEM-CELLS>BYTES ( count -- n )
   COUNT>N cells ;

: MEM-64K-COUNT-FOR ( n -- n )
   1 - MEM-64K / 1 + ;

: MEM-64K-SPAN-BYTES ( n -- n )
   MEM-64K-COUNT-FOR MEM-64K-BYTES ;

: MEM-ALLOC-PTR ( n -- ^u8 ) {: bytes:n :}
   bytes map-anon 0<> if drop bytes s" " REJECTION:MAP-PASS then ;

: MEM-ALLOC-BYTES ( n -- ^u8 n ) {: bytes :}
   bytes MEM-ALLOC-PTR bytes ;

: MEM-ALLOC-CELLS ( count -- ^n )
   MEM-CELLS>BYTES MEM-ALLOC-PTR CELL-VIEW ;

: MEM-ALLOC-64K-BUFFERS ( n -- str )
   MEM-64K-BYTES MEM-ALLOC-BYTES >str ;

: MEM-ALLOC-64K-SPAN ( n -- str )
   MEM-64K-SPAN-BYTES MEM-ALLOC-BYTES >str ;

: MEM-ALLOC-64K ( -- str )
   1 MEM-ALLOC-64K-BUFFERS ;

\ Package MEM's allocation sinks take only alloc-* roles, so a role swap never
\ reaches mmap.

package MEM
private
EXPORT BOOT:data-base
EXPORT BOOT:page-bytes

\ Private allocation-role erasure for mmap, cells and munmap; no raw value
\ escapes.
CAST: ALLOC-BYTES>N ( NUMBER:alloc-byte-len -- n )
CAST: ALLOC-CELLS>N ( NUMBER:alloc-cell-count -- n )

: RELEASE-RANGE ( ^a n -- )
   munmap 0 < if
      s" memory: unmap failed" EXIT-STATUS:SYSTEM die
   then ;

public

: ALLOC-BYTES ( NUMBER:alloc-byte-len -- ^u8 NUMBER:alloc-byte-len )
   dup ALLOC-BYTES>N MEM-ALLOC-PTR
   swap ;
: ALLOC-CELLS ( NUMBER:alloc-cell-count -- ^n )
   ALLOC-CELLS>N cells MEM-ALLOC-PTR CELL-VIEW ;
\ Takes the count ALLOC-CELLS took.
: RELEASE-CELLS ( ^a NUMBER:alloc-cell-count -- )
   ALLOC-CELLS>N cells RELEASE-RANGE ;

\ Takes the exact extent ALLOC-BYTES or ALLOC-ALIGNED gave.
: RELEASE-BYTES ( ^u8 NUMBER:alloc-byte-len -- )
   ALLOC-BYTES>N RELEASE-RANGE ;

private

SCRATCH-VARIABLE NEXT-ALIGNED
SCRATCH-VARIABLE ALIGNED-END

\ The least a map needs beyond a chunk to hold it at a MEM-64K multiple.
: TRIM ( -- n ) MEM-64K page-bytes - ;

HB-TARGET-LINUX? [if]
\ A successful mmap's answer: the byte pointer of the mapping it just made.
CAST: MAPPED>PTR ( n -- ^u8 )

: ASK ( n n -- ^u8 )
   {: at:n bytes:n :}
   at bytes MEM-PROT-RW MEM-MAP-PRIVATE-ANON MEM-ANON-FD MEM-OFF-ZERO
      mmap {: p:n :}
   p 0 < if bytes s" " REJECTION:MAP-PASS then
   p MAPPED>PTR ;

: SLACK ( -- n ) $4000000 ;
[then]

HB-TARGET-LINUX? 0= [if]
: ASK ( n n -- ^u8 ) nip MEM-ALLOC-PTR ;
: SLACK ( -- n ) TRIM ;
[then]

\ A mapping to trim a chunk of `whole` bytes from, and its extent; `bytes` is
\ what the caller asked for.
: LONGER ( n n -- ^u8 n )
   {: bytes:n whole:n :}
   whole SLACK + {: total:n :}
   total map-anon 0= if total exit then drop
   whole TRIM + {: least:n :}
   least map-anon 0<> if drop bytes s" " REJECTION:MAP-PASS then
   least ;

public

\ The bytes at a multiple of MEM-64K. A build host runs this for every target,
\ so the answer's address, not the target, decides whether it realigns.
: ALLOC-ALIGNED ( NUMBER:alloc-byte-len -- ^u8 NUMBER:alloc-byte-len )
   {: len :}
   len ALLOC-BYTES>N {: bytes:n :}
   NEXT-ALIGNED @ {: next:n :}
   next bytes + ALIGNED-END @ <= if next else MEM-ADDR-ANY then
   bytes ASK {: p:^ :}
   p PTR>N MEM-64K 1- and 0= if p else
      p bytes RELEASE-RANGE
      bytes page-bytes 1- + page-bytes negate and {: whole:n :}
      bytes whole LONGER {: q:^ total:n :}
      q PTR>N negate MEM-64K 1- and {: head:n :}
      total head - whole - {: tail:n :}
      head 0 > if q head RELEASE-RANGE then
      tail 0 > if q head + whole + tail RELEASE-RANGE then
      q PTR>N total + ALIGNED-END !
      q head +
   then {: at:^ :}
   at PTR>N bytes MEM-64K-SPAN-BYTES + NEXT-ALIGNED !
   at len ;

\ Callers name a raw size as the positive alloc role before the allocation
\ sink.
CAST: BYTES-ALLOC-LEN ( n -- NUMBER:alloc-byte-len )
CAST: CELLS-ALLOC-COUNT ( n -- NUMBER:alloc-cell-count )

\ Here and not in src/lib/span.f, because this file owns MEM
\ (docs/forth-card.md § 6); that makes src/lib/span.f a boot-prefix file ahead of
\ this one. The private projection is proof erasure - SPAN:MAKE takes the reach
\ as a raw byte count - and has no public inverse.
private

CAST: SPAN-ALLOC-LEN>N ( NUMBER:alloc-byte-len -- n )

public

: ALLOCATION>SPAN ( ^u8 NUMBER:alloc-byte-len -- SPAN:span<u8> )
   SPAN-ALLOC-LEN>N SPAN:MAKE ;

: ALLOC-SPAN ( NUMBER:alloc-byte-len -- SPAN:span<u8> )
   ALLOC-BYTES ALLOCATION>SPAN ;

\ An empty span has no allocation behind it.
: FREE-SPAN ( SPAN:span<u8> -- ) {: s :}
   s SPAN:LEN 0= if exit then
   s SPAN:$ STR:DATA s SPAN:LEN BYTES-ALLOC-LEN RELEASE-BYTES ;

private

\ A scope's header; the body follows FRAME-BYTES in, 16-aligned. extent is the
\ pooled slot (<= POOL-MAX) or the mapping, and WB-LEAVE routes on it.
STRUCTURE frame DERIVE addr
   FIELD prev ^u8
   FIELD extent n
;STRUCTURE

\ Only the first chunk's inner and cur are read: the innermost frame and the chunk of the
\ innermost pooled slot. CHUNK-BYTES is a multiple of 16, so slot bodies stay 16-aligned.
\ Bytes from high on were never lent, so they read 0.
STRUCTURE chunk DERIVE addr
   FIELD prev nullable<chunk>
   FIELD next nullable<chunk>
   FIELD extent n
   FIELD top n
   FIELD inner ^u8
   FIELD cur ^u8
   FIELD high n
   FIELD pad n
;STRUCTURE

\ The largest pooled slot, a MEM-64K body's: a larger one leaves more mapped in
\ each task. A multiple of 16, so WB-LEAVE's test matches WB-ENTER's.
MEM-64K FRAME-BYTES + constant POOL-MAX
\ The first chunk's extent: the fewest whole pages holding its header and a POOL-MAX slot.
POOL-MAX CHUNK-BYTES + STACK-ABI:PAGE-BYTES 1 - +
   STACK-ABI:PAGE-BYTES negate and constant FIRST-EXTENT

CAST: >HEAD ( ^u8 -- ^nullable<chunk> )
CAST: FRAME>BYTES ( ^frame -- ^u8 )
CAST: >FRAME ( ^u8 -- ^frame )
CAST: CHUNK>BYTES ( ^chunk -- ^u8 )
CAST: >CHUNK ( ^u8 -- ^chunk )

\ The head cell of the DATA region at `base`: its first chunk, none until its
\ first scope.
: REGION-HEAD ( ^u8 -- ^nullable<chunk> )
   MEM-ABI:HEAD-OFF + >HEAD ;

: HEAD ( -- ^nullable<chunk> )
   data-base BYTE-VIEW REGION-HEAD ;

: NEW-FRAME ( n -- ^frame )
   MEM-ALLOC-PTR >FRAME ;

: FRAME>BODY ( ^frame -- ^u8 )
   FRAME>BYTES FRAME-BYTES + ;

\ An empty chunk of `extent` bytes after `prev`; a fresh mapping reads 0, so
\ its next is none and its inner and cur are 0.
: NEW-CHUNK ( n nullable<chunk> -- ^chunk )
   {: extent:n prev :}
   extent MEM-ALLOC-PTR >CHUNK {: c :}
   prev c CHUNK-PREV !
   extent c CHUNK-EXTENT !
   CHUNK-BYTES c CHUNK-TOP !
   CHUNK-BYTES c CHUNK-HIGH !
   c ;

\ The region's first chunk, mapped at its first read.
: FIRST-CHUNK ( -- ^chunk )
   HEAD @ MATCH nullable
      none OF
         FIRST-EXTENT NULLABLE:NONE NEW-CHUNK
         dup CHUNK>BYTES over CHUNK-CUR !
         dup NULLABLE:SOME HEAD !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ The chunk after `cur`: the kept one, empty under LIFO, else a new one twice
\ `cur`'s extent.
: NEXT-CHUNK ( ^chunk -- ^chunk )
   {: cur :}
   cur CHUNK-NEXT @ MATCH nullable
      none OF
         cur CHUNK-EXTENT @ 2 * cur NULLABLE:SOME NEW-CHUNK
         dup NULLABLE:SOME cur CHUNK-NEXT !
      ENDOF
      some OF ENDOF
   ;MATCH ;

: CLEAR ( ^chunk n n -- )
   {: c top:n end:n :}
   c CHUNK-HIGH @ {: high:n :}
   0 c CHUNK>BYTES top + high end min top - SPAN:MAKE SPAN:FILL
   high end max c CHUNK-HIGH ! ;

\ Takes the next `slot` bytes in the chunks of the region whose first chunk is
\ `first`.
: SLOT ( ^chunk n -- ^frame )
   {: first slot:n :}
   first CHUNK-CUR @ >CHUNK
   dup CHUNK-TOP @ slot + over CHUNK-EXTENT @ > if NEXT-CHUNK then {: cur :}
   cur CHUNK>BYTES first CHUNK-CUR !
   cur CHUNK-TOP @ {: top:n :}
   cur top top slot + CLEAR
   top slot + cur CHUNK-TOP !
   cur CHUNK>BYTES top + >FRAME ;

\ The extent for a body of `len` bytes.
: SCOPE-EXTENT ( NUMBER:alloc-byte-len -- n )
   ALLOC-BYTES>N FRAME-BYTES + ;

\ A scope links only once its storage is taken, so a failed mapping links
\ nothing.
: PUSH-FRAME ( ^frame n ^chunk -- )
   {: extent:n first :}
   first CHUNK-INNER @ over FRAME-PREV !
   extent over FRAME-EXTENT !
   FRAME>BYTES first CHUNK-INNER ! ;

: WB-ENTER ( NUMBER:alloc-byte-len -- ^u8 NUMBER:alloc-byte-len )
   dup SCOPE-EXTENT {: extent:n :}
   FIRST-CHUNK {: first :}
   extent POOL-MAX > if
      extent NEW-FRAME extent
   else
      extent 15 + 16 negate and {: slot:n :}
      first slot SLOT slot
   then
   over swap first PUSH-FRAME
   FRAME>BODY swap ;

\ The chunk after `c`, if any, is the last: WB-LEAVE keeps one empty chunk.
: DROP-NEXT ( ^chunk -- )
   {: c :}
   c CHUNK-NEXT @ MATCH nullable
      none OF ENDOF
      some OF {: next :}
         NULLABLE:NONE c CHUNK-NEXT !
         next CHUNK>BYTES next CHUNK-EXTENT @ RELEASE-RANGE
      ENDOF
   ;MATCH ;

\ Inner scopes leave first, also under a throw. One empty chunk stays after cur,
\ so a loop across one chunk's end maps it once.
: WB-LEAVE ( -- )
   FIRST-CHUNK {: first :}
   first CHUNK-INNER @ >FRAME {: frame :}
   frame FRAME-PREV @ first CHUNK-INNER !
   frame FRAME-EXTENT @ {: extent:n :}
   extent POOL-MAX > if frame FRAME>BYTES extent RELEASE-RANGE exit then
   first CHUNK-CUR @ >CHUNK {: cur :}
   frame FRAME>BYTES cur CHUNK>BYTES - cur CHUNK-TOP !
   cur CHUNK-TOP @ CHUNK-BYTES <> if exit then
   cur CHUNK-PREV @ MATCH nullable
      none OF ENDOF
      some OF CHUNK>BYTES first CHUNK-CUR !  cur DROP-NEXT ENDOF
   ;MATCH ;

CAST: >RECORD ( ^u8 -- ^t )

\ Unmaps the chunk, if any, and answers the one after it and whether there was
\ one.
: UNMAP-NEXT ( nullable<chunk> -- nullable<chunk> bool )
   MATCH nullable
      none OF NULLABLE:NONE false ENDOF
      some OF {: c :}
         c CHUNK-NEXT @
         c CHUNK>BYTES c CHUNK-EXTENT @ RELEASE-RANGE
         true
      ENDOF
   ;MATCH ;

public

\ Lends that many zeroed bytes, released on exit and on a throw.
: WITH-BYTES ( R NUMBER:alloc-byte-len [ R &^u8 NUMBER:alloc-byte-len -- S ] -- S )
   {: body :}
   WB-ENTER body [: WB-LEAVE ;] finally ;

\ Lends a zeroed t, released on exit and on a throw.
: WITH-RECORD ( R width<t> [ R &^t -- S ] -- S )
   {: body :}
   width>n BYTES-ALLOC-LEN WB-ENTER drop >RECORD
   body [: WB-LEAVE ;] finally ;

\ Unmaps the scope chunks of the DATA region at `base`, which has no scope
\ open, after clearing its head cell.
: RELEASE-SCOPES ( ^u8 -- )
   REGION-HEAD {: head :}
   head @
   NULLABLE:NONE head !
   begin UNMAP-NEXT 0= until drop ;

;package
