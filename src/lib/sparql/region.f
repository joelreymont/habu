\ region.f - a region: storage for records that end together, taken from
\ blocks of a backing allocator, which go once the region ends on a spare
\ list later regions take blocks from first. A block is a record
\ followed by its payload, at least CHUNK-BYTES. The region's record sits
\ at the start of its first block. Its allocator bumps in the block being
\ filled: a request of CHUNK-BYTES or more takes a block of its own and
\ leaves the block being filled as it is; a smaller one that lacks room
\ makes a new block the one being filled. A block is the first spare whose
\ payload holds the request, else one the backing allocator makes with
\ CHUNK-BYTES payload, or the request's if larger. A resize stays in place
\ when it shrinks, or when the block is the newest allocation in the block
\ being filled and the new size fits there; else it allocates and copies.
\ Free does nothing. END-REGION zeroes each block's payload, the block
\ being filled's up to its top, and puts the block on the spare list:
\ nothing the region held is read again.
\ STORAGE CLASS. CALLER-OWNED: blocks are the backing allocator's; the
\ spare list is the caller's cell.

require src/lib/allocator.f
require src/lib/sparql/statement.f

package SPARQL
private

STRUCTURE block DERIVE addr
   FIELD next ^block
   FIELD size n  \ payload bytes
;STRUCTURE

STRUCTURE region DERIVE addr
   FIELD spare ^^block  \ the spare list's cell
   FIELD blocks ^block  \ newest first
   FIELD fill ^block  \ the block being filled
   FIELD top n  \ the bytes of fill's payload in use
   FIELD backing ^ALLOC:allocator
   FIELD allocator ALLOC:allocator
;STRUCTURE

CAST: >BLOCK ( ^u8 -- ^block )
CAST: >REGION ( ^u8 -- ^region )

\ n rounded up to whole cells.
: CELL-EXTENT ( n -- n ) 1 cells 1- + 1 cells negate and ;

: PAYLOAD ( ^block -- ^u8 ) BYTE-VIEW [type] block width>n + ;

: ZERO-BYTES ( ^u8 n -- ) {: p:^ len:n :} 0 p len SPAN:MAKE SPAN:FILL ;

\ The first spare block of at least n payload bytes, unlinked, else
\ NULL-PTR.
: FIRST-FIT ( ^^block n -- ^block )
   {: cell:^ n:n :}
   cell @ {: b:^ :}
   b NULL-PTR = if NULL-PTR exit then
   b BLOCK-SIZE @ n >= if b BLOCK-NEXT @ cell ! b exit then
   b BLOCK-NEXT n RECURSE ;

\ A block of at least n payload bytes, zeroed.
: TAKE-BLOCK ( ^ALLOC:allocator ^^block n -- ^block )
   {: al:^ cell:^ n:n :}
   cell n FIRST-FIT {: b:^ :}
   b NULL-PTR <> if b exit then
   n CHUNK-BYTES max {: size:n :}
   al size [type] block width>n + ALLOC:BYTES drop >BLOCK {: nb:^ :}
   size nb BLOCK-SIZE ! nb ;

\ A block of at least n payload bytes, the region's newest.
: NEW-BLOCK ( ^region n -- ^block )
   {: rg:^ n:n :}
   rg REGION-BACKING @ rg REGION-SPARE @ n TAKE-BLOCK {: b:^ :}
   rg REGION-BLOCKS @ b BLOCK-NEXT ! b rg REGION-BLOCKS ! b ;

\ The byte after the last in use in the block being filled.
: TOP-END ( ^region -- ^u8 )
   {: rg:^ :} rg REGION-FILL @ PAYLOAD rg REGION-TOP @ + ;

\ n bytes, a cell multiple, at the top of the block being filled.
: BUMP-FILL ( ^region n -- ^u8 )
   {: rg:^ bytes:n :}
   rg TOP-END bytes rg REGION-TOP +! ;

: REGION-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ n:n :}
   st >REGION {: rg:^ :} n CELL-EXTENT {: bytes:n :}
   n CHUNK-BYTES >= if rg bytes NEW-BLOCK PAYLOAD exit then
   rg REGION-FILL @ BLOCK-SIZE @ rg REGION-TOP @ - bytes < if
      rg bytes NEW-BLOCK rg REGION-FILL ! 0 rg REGION-TOP !
   then rg bytes BUMP-FILL ;

\ Whether the block at p, old bytes, is the newest allocation in the block
\ being filled and it holds new bytes from p, all cell multiples.
: GROWS-IN-PLACE? ( ^region ^u8 n n -- bool )
   {: rg:^ p:^ old:n new:n :}
   rg REGION-FILL @ {: b:^ :}
   p old + rg TOP-END =
   p b PAYLOAD - new + b BLOCK-SIZE @ <= and ;

: REGION-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ p:^ old:n new:n :}
   st >REGION {: rg:^ :}
   old CELL-EXTENT {: oe:n :} new CELL-EXTENT {: ne:n :}
   new old < if p new + old new - ZERO-BYTES then
   rg p oe ne GROWS-IN-PLACE? if
      p rg REGION-FILL @ PAYLOAD - ne + rg REGION-TOP ! p exit
   then
   new old < if p exit then
   st new REGION-ALLOC {: q:^ :} p q old BYTE-COPY q ;

: REGION-FREE ( ^u8 ^u8 -- ) drop drop ;

\ Zeroes the blocks from b on, fill up to top and any other whole, and
\ puts each on the spare list in cell.
: SPARE-BLOCKS ( ^^block ^block ^block n -- )
   {: cell:^ b:^ fill:^ top:n :}
   b NULL-PTR = if exit then
   b BLOCK-NEXT @ {: next:^ :}
   b fill = if top else b BLOCK-SIZE @ then {: used:n :}
   b PAYLOAD used ZERO-BYTES
   cell @ b BLOCK-NEXT ! b cell !
   cell next fill top RECURSE ;

: NEW-REGION ( ^ALLOC:allocator ^^block -- ^region )
   {: al:^ cell:^ :}
   al cell CHUNK-BYTES TAKE-BLOCK {: b:^ :}
   b PAYLOAD >REGION {: rg:^ :}
   cell rg REGION-SPARE ! al rg REGION-BACKING !
   NULL-PTR b BLOCK-NEXT ! b rg REGION-BLOCKS ! b rg REGION-FILL !
   [type] region width>n CELL-EXTENT rg REGION-TOP !
   rg BYTE-VIEW [: REGION-ALLOC ;] [: REGION-RESIZE ;] [: REGION-FREE ;]
   rg REGION-ALLOCATOR ALLOC:INIT rg ;

\ Every field is read before the first block, which holds the record, is
\ zeroed.
: END-REGION ( ^region -- )
   {: rg:^ :}
   rg REGION-SPARE @ rg REGION-BLOCKS @
   rg REGION-FILL @ rg REGION-TOP @ SPARE-BLOCKS ;

;package
