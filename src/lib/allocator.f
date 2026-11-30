\ allocator.f - an allocator: a record of functions over bytes and the state
\ they act on, each function taking the state first. A container takes one when
\ made and keeps it, so the same container code runs on any allocator. Every
\ allocator answers zeroed bytes and throws a memory error on a rejected request.
\ Only RESIZE copies bytes, a block's own as it moves: a program writes bytes
\ once, into the storage they live in, and a request to copy them in points at
\ the producer. A region names an allocator, and what is made in it carries its
\ name in its type, so a pointer made in one region does not pass for
\ another's. A region lives as long as its allocator's memory: INIT, a reset or
\ an arena's CUT under it ends what was made in it, so a scratch region takes
\ its own allocator (a child arena).
\ STORAGE CLASS. CALLER-OWNED: the module keeps no state.

require src/lib/error.f
require src/lib/span.f

package ALLOC
public

STRUCTURE allocator OPAQUE DERIVE addr
   FIELD state ^u8
   FIELD allocate [ ^u8 n -- ^u8 ]
   FIELD resize [ ^u8 ^u8 n n -- ^u8 ]
   FIELD free [ ^u8 ^u8 -- ]
;STRUCTURE

\ It holds its allocator's pointer, so a cast that makes one mints a pointer,
\ which only a private section declares.
STRUCTURE region<q> OPAQUE FIELD allocator ^allocator ;STRUCTURE

private

CAST: >ELEM ( ^u8 -- ^t )
CAST: ELEM> ( ^t -- ^u8 )
CAST: ALLOCATE>N ( [ ^u8 n -- ^u8 ] -- n )
CAST: NAME-REGION ( ^allocator -- region<fresh-region-q> )

public

\ Fills a zeroed record once; a filled one is E-ALLOC-STATE, so a
\ container frees through the functions that gave it its bytes.
: INIT ( ^u8 [ ^u8 n -- ^u8 ] [ ^u8 ^u8 n n -- ^u8 ]
         [ ^u8 ^u8 -- ] ^allocator -- )
   {: state:^ alloc resize release al:^ :}
   al ALLOCATOR-ALLOCATE @ ALLOCATE>N 0<> if E-ALLOC-STATE throw then
   state al ALLOCATOR-STATE !
   alloc al ALLOCATOR-ALLOCATE !
   resize al ALLOCATOR-RESIZE !
   release al ALLOCATOR-FREE ! ;


\ Answers n as asked; no bytes are NULL-PTR, taken from no allocator, and a
\ negative n is E-MEM-SIZE, so a function is asked only for more than zero.
: BYTES ( ^allocator n -- ^u8 n )
   {: al:^ len:n :}
   len 0= if NULL-PTR 0 exit then
   len 0 < if E-MEM-SIZE throw then
   al ALLOCATOR-STATE @ len al ALLOCATOR-ALLOCATE @ execute len ;


: FREE ( ^allocator ^u8 -- )
   {: al:^ p:^ :}
   p NULL-PTR = if exit then
   al ALLOCATOR-STATE @ p al ALLOCATOR-FREE @ execute ;


\ Keeps a block's first bytes, up to the smaller count, and zeroes added ones;
\ the block may move, and the old pointer is then dead to the caller.
: RESIZE ( ^allocator ^u8 n n -- ^u8 n )
   {: al:^ block:^ old:n new:n :}
   old 0 < new 0 < or if E-MEM-SIZE throw then
   new 0= if al block FREE NULL-PTR 0 exit then
   block NULL-PTR = if al new BYTES exit then
   new old = if block new exit then
   al ALLOCATOR-STATE @ block old new al ALLOCATOR-RESIZE @ execute new ;



: NEW ( ^allocator width<t> -- ^t ) width>n BYTES drop >ELEM ;
: DELETE ( ^allocator ^t -- ) ELEM> FREE ;

\ Each call names a new region, even over an allocator another region holds.
: >REGION ( ^allocator -- region<fresh-region-q> ) NAME-REGION ;

\ Allocations through the allocator it answers carry no region's name.
: >ALLOCATOR ( region<q> -- ^allocator ) REGION-UNMAKE ;

\ The width names q, so the record is made in that region only.
: NEW-IN ( region<q> width-in<q,t> -- ^t )
   width-in>n {: wn:n :} >ALLOCATOR wn BYTES drop >ELEM ;

private

\ The size header before a wiping block's bytes; 16 keeps the alignment of a
\ base block, which the heap gives 16-aligned.
16 constant HEADER

CAST: >BASE ( ^u8 -- ^allocator )
CAST: BASE> ( ^allocator -- ^u8 )
CAST: >SIZE ( ^u8 -- ^n )

: WIPE-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   st >BASE len HEADER + BYTES drop {: block:^ :}
   len block >SIZE !
   block HEADER + ;


: WIPE-FREE ( ^u8 ^u8 -- )
   {: st:^ p:^ :}
   p HEADER - {: block:^ :}
   0 block  block >SIZE @ HEADER +  SPAN:MAKE SPAN:FILL
   st >BASE block FREE ;


\ Never through the base's resize, which may free the old block or a shrink's
\ cut bytes unwiped. The new block comes first: a rejected request leaves the old.
: WIPE-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ p:^ old:n new:n :}
   st new WIPE-ALLOC {: moved:^ :}
   p moved old new min BYTE-COPY
   st p WIPE-FREE
   moved ;

public

\ Fills a zeroed record as a layer over the base that zeroes each block
\ before it moves or frees it, so a secret's bytes leave no freed copy.
: WIPING ( ^allocator ^allocator -- )
   {: base:^ al:^ :}
   base BASE> [: WIPE-ALLOC ;] [: WIPE-RESIZE ;] [: WIPE-FREE ;] al INIT ;

seal-package
;package
