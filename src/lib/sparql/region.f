\ region.f - a region: storage for records that end together, taken from
\ blocks of a backing allocator, which go once the region ends on a spare
\ list later regions take blocks from first. A block is a record followed by
\ its payload. A region's allocator bumps in the block being filled: a
\ request of CHUNK-BYTES or more takes a block of its own and leaves the
\ block being filled as it is; a smaller one that lacks room makes the side
\ block, or where that lacks room too a new one of at least CHUNK-BYTES, the
\ block being filled. A block is the first spare whose payload holds the
\ size asked for, else one the backing allocator makes with that payload or,
\ above CHUNK-BYTES and once a spare of that class is too small, the least
\ power of two holding it and its record, so growing requests reuse one
\ block per class. A resize stays in place when it shrinks, or when the
\ block is the newest allocation in the block being filled and the new size
\ fits there; else it allocates and copies. Free does nothing.
\ A region is FILLING, LENT, HELD or REUSING. NEW-REGION makes a FILLING
\ one whose record sits at the start of its first block. SUB-REGION lends:
\ the child's record goes at the top of the block its parent fills, which
\ the child goes on filling from there without owning it, and the parent
\ becomes LENT; without room for the record there or in the side block the
\ child is a NEW-REGION. While LENT a region bumps a request below
\ CHUNK-BYTES in its side block, a new one where that lacks room, which it
\ goes on filling each time it is LENT, and no resize grows in place, so
\ nothing of its own lands above the child's record. A side block asks for
\ 128 bytes, one that follows another for twice that one's up to
\ CHUNK-BYTES, or a larger request's size: each level of a nest may hold
\ one for a few small records. A region has at most one open child, which
\ ends or is kept before it.
\ END-REGION zeroes each block's payload, the block being filled's up to
\ its top, and puts the block on the spare list; a child's end also zeroes
\ the lent block from its record to its top, or to the block's end once it
\ fills another, and leaves its parent FILLING at the top it had: nothing
\ the region held is read again.
\ KEEP-REGION gives a FILLING child's blocks to a region, which goes on
\ filling where the child stopped, and makes the child HELD: its records
\ last as long as that region's, and its allocator passes every request to
\ that region's. A child kept in no region stays open.
\ REUSING-REGION makes a REUSING one, its record from the backing
\ allocator. It takes blocks only from the spare list, and has none being
\ filled until it takes one; a request neither the block being filled nor a
\ spare holds goes to the backing allocator. A resize stays in the region,
\ even of a record the backing allocator holds. It is never lent, kept or
\ ended: the backing allocator's release gives its blocks back.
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

0 constant FILLING
1 constant LENT
2 constant HELD
3 constant REUSING

STRUCTURE region DERIVE addr
   FIELD spare ^^block  \ the spare list's cell
   FIELD blocks ^block  \ newest first, never the lent block
   FIELD fill ^block  \ the block being filled, or NULL-PTR
   FIELD top n  \ the bytes of fill's payload in use
   FIELD side ^block  \ the block filled while LENT, or NULL-PTR
   FIELD side-top n  \ the bytes of side's payload in use
   FIELD backing ^ALLOC:allocator
   FIELD allocator ALLOC:allocator
   FIELD state n  \ FILLING, LENT, HELD or REUSING
   FIELD parent ^region  \ NULL-PTR for NEW-REGION's
;STRUCTURE

CAST: >BLOCK ( ^u8 -- ^block )
CAST: >REGION ( ^u8 -- ^region )

\ n rounded up to whole cells.
: CELL-EXTENT ( n -- n ) 1 cells 1- + 1 cells negate and ;

: PAYLOAD ( ^block -- ^u8 ) BYTE-VIEW [type] block width>n + ;

: ZERO-BYTES ( ^u8 n -- ) {: p:^ len:n :} 0 p len SPAN:MAKE SPAN:FILL ;

\ The least power of two of at least n.
: POWER-OF-TWO ( n -- n ) {: n:n :} 1 begin dup n < while 1 lshift repeat ;

\ Whether c is the least power of two holding a block's record and
\ payload; 0 is no block's.
: OF-CLASS? ( ^block n -- bool )
   {: b:^ c:n :}
   b BLOCK-SIZE @ [type] block width>n + {: whole:n :}
   whole c <= whole c 1 rshift > and ;

\ The first spare block of at least n payload bytes, unlinked, and false,
\ else NULL-PTR and whether passed is true or a spare is of class c.
: FIRST-FIT ( ^^block n n bool -- ^block bool )
   {: cell:^ n:n c:n passed:bool :}
   cell @ {: b:^ :}
   b NULL-PTR = if NULL-PTR passed exit then
   b BLOCK-SIZE @ n >= if b BLOCK-NEXT @ cell ! b false exit then
   b BLOCK-NEXT n c passed b c OF-CLASS? or RECURSE ;

\ A block of at least n payload bytes, zeroed.
: TAKE-BLOCK ( ^ALLOC:allocator ^^block n -- ^block )
   {: al:^ cell:^ n:n :}
   [type] block width>n {: record:n :}
   n CHUNK-BYTES > if n record + POWER-OF-TWO else 0 then {: c:n :}
   cell n c false FIRST-FIT {: b:^ outgrown:bool :}
   b NULL-PTR <> if b exit then
   outgrown if c else n record + then {: whole:n :}
   al whole ALLOC:BYTES drop >BLOCK {: nb:^ :}
   whole record - nb BLOCK-SIZE ! nb ;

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

\ The payload bytes free in the block being filled.
: ROOM ( ^region -- n )
   {: rg:^ :} rg REGION-FILL @ {: b:^ :}
   b NULL-PTR = if 0 exit then b BLOCK-SIZE @ rg REGION-TOP @ - ;

\ The payload bytes free in the side block.
: SIDE-ROOM ( ^region -- n )
   {: rg:^ :} rg REGION-SIDE @ {: s:^ :}
   s NULL-PTR = if 0 exit then s BLOCK-SIZE @ rg REGION-SIDE-TOP @ - ;

\ Whether the block being filled has room for n bytes, the side block, where
\ it alone has, becoming that block; for a FILLING region.
: FILL-HOLDS? ( ^region n -- bool )
   {: rg:^ bytes:n :}
   rg ROOM bytes >= if true exit then
   rg SIDE-ROOM bytes < if false exit then
   rg REGION-SIDE @ rg REGION-FILL ! rg REGION-SIDE-TOP @ rg REGION-TOP !
   NULL-PTR rg REGION-SIDE ! true ;

\ The payload bytes the next side block asks for at least.
: SIDE-LEAST ( ^region -- n )
   REGION-SIDE @ {: s:^ :}
   s NULL-PTR = if 128 exit then s BLOCK-SIZE @ 2 * CHUNK-BYTES min ;

\ n bytes, a cell multiple, at the top of the side block, made anew where
\ it lacks room.
: BUMP-SIDE ( ^region n -- ^u8 )
   {: rg:^ bytes:n :}
   rg SIDE-ROOM bytes < if
      rg bytes rg SIDE-LEAST max NEW-BLOCK rg REGION-SIDE !
      0 rg REGION-SIDE-TOP !
   then
   rg REGION-SIDE @ PAYLOAD rg REGION-SIDE-TOP @ +
   bytes rg REGION-SIDE-TOP +! ;

\ A REUSING region's n bytes, of which bytes is the cell extent.
: REUSE-ALLOC ( ^region n n -- ^u8 )
   {: rg:^ n:n bytes:n :}
   n CHUNK-BYTES < rg ROOM bytes >= and if rg bytes BUMP-FILL exit then
   rg REGION-SPARE @ bytes 0 false FIRST-FIT drop {: b:^ :}
   b NULL-PTR = if rg REGION-BACKING @ n ALLOC:BYTES drop exit then
   n CHUNK-BYTES >= if b PAYLOAD exit then
   b rg REGION-FILL ! 0 rg REGION-TOP ! rg bytes BUMP-FILL ;

: REGION-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ n:n :}
   st >REGION {: rg:^ :}
   rg REGION-STATE @ HELD = if rg REGION-BACKING @ n ALLOC:BYTES drop exit then
   n CELL-EXTENT {: bytes:n :}
   rg REGION-STATE @ REUSING = if rg n bytes REUSE-ALLOC exit then
   n CHUNK-BYTES >= if rg bytes NEW-BLOCK PAYLOAD exit then
   rg REGION-STATE @ LENT = if rg bytes BUMP-SIDE exit then
   rg bytes FILL-HOLDS? 0= if
      rg CHUNK-BYTES NEW-BLOCK rg REGION-FILL ! 0 rg REGION-TOP !
   then rg bytes BUMP-FILL ;

\ Whether the record at p, old bytes, is the newest in the block being
\ filled, with room for new bytes from p, cell multiples.
: GROWS-IN-PLACE? ( ^region ^u8 n n -- bool )
   {: rg:^ p:^ old:n new:n :}
   rg REGION-FILL @ {: b:^ :}
   rg REGION-STATE @ LENT = b NULL-PTR = or if false exit then
   p old + rg TOP-END =
   p b PAYLOAD - new + b BLOCK-SIZE @ <= and ;

: REGION-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ p:^ old:n new:n :}
   st >REGION {: rg:^ :}
   rg REGION-STATE @ HELD = if
      rg REGION-BACKING @ p old new ALLOC:RESIZE drop exit
   then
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

: INIT-REGION ( ^region ^ALLOC:allocator ^^block ^block n -- )
   {: rg:^ al:^ cell:^ fill:^ top:n :}
   cell rg REGION-SPARE ! al rg REGION-BACKING !
   NULL-PTR rg REGION-BLOCKS ! fill rg REGION-FILL ! top rg REGION-TOP !
   NULL-PTR rg REGION-SIDE ! 0 rg REGION-SIDE-TOP !
   FILLING rg REGION-STATE ! NULL-PTR rg REGION-PARENT !
   rg BYTE-VIEW [: REGION-ALLOC ;] [: REGION-RESIZE ;] [: REGION-FREE ;]
   rg REGION-ALLOCATOR ALLOC:INIT ;

: REGION-EXTENT ( -- n ) [type] region width>n CELL-EXTENT ;

: NEW-REGION ( ^ALLOC:allocator ^^block -- ^region )
   {: al:^ cell:^ :}
   al cell CHUNK-BYTES TAKE-BLOCK {: b:^ :}
   b PAYLOAD >REGION {: rg:^ :}
   rg al cell b REGION-EXTENT INIT-REGION
   NULL-PTR b BLOCK-NEXT ! b rg REGION-BLOCKS ! rg ;

: REUSING-REGION ( ^ALLOC:allocator ^^block -- ^region )
   {: al:^ cell:^ :}
   al [type] region ALLOC:NEW {: rg:^ :}
   rg al cell NULL-PTR 0 INIT-REGION REUSING rg REGION-STATE ! rg ;

: SUB-REGION ( ^region -- ^region )
   {: rg:^ :}
   rg REGION-EXTENT FILL-HOLDS? 0= if
      rg REGION-BACKING @ rg REGION-SPARE @ NEW-REGION exit
   then
   rg REGION-FILL @ {: b:^ :} rg REGION-TOP @ {: top:n :}
   rg TOP-END >REGION {: sub:^ :}
   sub rg REGION-BACKING @ rg REGION-SPARE @ b top REGION-EXTENT +
   INIT-REGION
   rg sub REGION-PARENT ! LENT rg REGION-STATE ! sub ;

\ Every field is read before the block holding the record is zeroed.
: END-REGION ( ^region -- )
   {: rg:^ :}
   rg REGION-PARENT @ {: parent:^ :}
   rg REGION-FILL @ {: fill:^ :} rg REGION-TOP @ {: top:n :}
   rg REGION-SPARE @ rg REGION-BLOCKS @ fill top SPARE-BLOCKS
   parent NULL-PTR = if exit then
   parent REGION-FILL @ {: lent:^ :} parent REGION-TOP @ {: start:n :}
   lent fill = if top else lent BLOCK-SIZE @ then {: upto:n :}
   lent PAYLOAD start + upto start - ZERO-BYTES
   FILLING parent REGION-STATE ! ;

\ The last of the blocks from b on.
: LAST-BLOCK ( ^block -- ^block )
   {: b:^ :}
   b BLOCK-NEXT @ NULL-PTR = if b exit then b BLOCK-NEXT @ RECURSE ;

: KEEP-REGION ( ^region ^region -- )
   {: rg:^ into:^ :}
   into NULL-PTR = if exit then
   rg REGION-BLOCKS @ {: bs:^ :}
   bs NULL-PTR <> if
      into REGION-BLOCKS @ bs LAST-BLOCK BLOCK-NEXT !
      bs into REGION-BLOCKS !
   then
   rg REGION-FILL @ into REGION-FILL ! rg REGION-TOP @ into REGION-TOP !
   FILLING into REGION-STATE !
   HELD rg REGION-STATE ! into REGION-ALLOCATOR rg REGION-BACKING ! ;

;package
