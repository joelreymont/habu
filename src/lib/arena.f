\ arena.f - an arena a program holds by pointer: zeroed allocations that never
\ move, release actions and child arenas, all released together, or those
\ since a MARK by CUT. An arena chains chunks of pages memory.f maps, as a
\ cross-build runs this file on its host, where only the engine's primitives
\ answer for the host's OS. A chunk is one engine page, the first holding the
\ arena's record; a request that does not fit in one with its chunk record
\ takes whole pages of its own. So neither how many arenas there are nor how
\ large one grows is limited, and the tail a chunk leaves unused stays under a
\ page unless a block larger than a page shrank in it. A child's first chunk is
\ KID-BYTES of its parent's instead, which the parent's next NEW-IN reuses once
\ the child is released, and the parent's CUT below it or RELEASE gives back
\ otherwise. Positions run on from chunk to chunk: the first chunk's bytes after
\ its chunk record start at 0, each later chunk's at the top when it was made,
\ so an unused tail has no position. Every byte above the top in the newest
\ chunk is zero. PEAK is the most chunk bytes the arena and its children have
\ mapped at once, a child's first chunk counted as its parent's. CUT gives back
\ each chunk made at or above its mark but keeps the lowest one-page one,
\ zeroed, for the next growth of a page, and zeroes the bytes above the mark in
\ the chunk left newest; a larger growth or RELEASE gives it back. RELEASE gives
\ back every chunk but the first, which a child leaves to its parent and a root
\ arena zeroes and keeps for the next NEW while fewer than SPARE-N are kept, so
\ a NEW paired with RELEASE maps nothing in steady state. No lock: one task
\ uses an arena at a time. A handle used after RELEASE is undefined. An arena
\ provides an allocator whose free does nothing and whose resize leaves a moved
\ block's old bytes in place.
\ STORAGE CLASS. CALLER-OWNED: the caller releases each arena NEW makes.
\ PROCESS-WIDE: the spare first chunks, a CAS per move; a build leaves them out.

require src/lib/span.f
require src/lib/allocator.f
require src/lib/memory.f
require src/habu/stack-abi.f

package ARENA
private

\ A release action and the allocation it receives, newest first; `born` is the
\ arena's position before its bump.
STRUCTURE action DERIVE addr
   FIELD next ^action
   FIELD born n
   FIELD alloc ^u8
   FIELD run [ ^u8 -- ]
;STRUCTURE

STRUCTURE chunk DERIVE addr
   FIELD older ^chunk
   FIELD base n        \ the position of the first byte after this record
   FIELD size n        \ the chunk's bytes, this record included
;STRUCTURE

public

STRUCTURE arena OPAQUE DERIVE addr
   FIELD top n
   FIELD newest ^chunk \ the chunk the top is in
   FIELD actions ^action
   FIELD parent ^arena
   FIELD kids ^arena
   FIELD older ^arena
   FIELD newer ^arena
   FIELD born n        \ the parent's position before NEW-IN
   FIELD place n       \ its first chunk's position in the parent
   FIELD free ^chunk   \ released children's first chunks, newest first
   FIELD floor n       \ the last MARK's answer or CUT's mark
   FIELD mapped n      \ chunk bytes it and its live children map
   FIELD peak n        \ the most `mapped` has been
   FIELD kept ^chunk   \ a page chunk a CUT gave back, zeroed, for the next GROW
   FIELD allocator ALLOC:allocator
;STRUCTURE

private

STACK-ABI:PAGE-BYTES constant PAGE
ARENA-BYTES constant EMPTY         \ an empty arena's position
4096 constant KID-BYTES

\ Each cell is 0 or a zeroed first chunk no arena holds. A task takes or gives
\ one by a compare-and-swap of its cell, so each kept chunk goes to one NEW.
4 constant SPARE-N
create SPARES SPARE-N cells SCRATCH-ALLOT

\ The records laid in chunk bytes.
CAST: >ARENA ( ^u8 -- ^arena )
CAST: >CHUNK ( ^u8 -- ^chunk )
CAST: SPARE>CHUNK ( n -- ^chunk )
CAST: >ACTION ( ^u8 -- ^action )

: FIRST-ERROR ( n n -- n ) over 0<> if drop else nip then ;
: RETHROW ( n -- ) dup 0= if drop exit then throw ;


: EXTENT ( n -- n )
   CELL 1- + CELL negate and ;


: WHOLE-PAGES ( n -- n )
   PAGE 1- + PAGE negate and ;


\ A mapping arrives zeroed.
: MAP-CHUNK ( n -- ^chunk )
   MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop >CHUNK ;


: UNMAP-CHUNK ( ^chunk -- )
   {: c:^ :}
   c BYTE-VIEW c CHUNK-SIZE @ MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;


\ The address of position `n` in the newest chunk.
: ADDRESS ( ^arena n -- ^u8 )
   {: a:^ n:n :}
   a ARENA-NEWEST @ {: c:^ :}
   c BYTE-VIEW CHUNK-BYTES + n c CHUNK-BASE @ - + ;


\ The bytes past the top the newest chunk holds.
: ROOM ( ^arena -- n )
   {: a:^ :}
   a ARENA-NEWEST @ {: c:^ :}
   c CHUNK-BASE @ c CHUNK-SIZE @ + CHUNK-BYTES - a ARENA-TOP @ - ;


\ Adds `n`, below zero to take bytes away, to `mapped` of the arena and of
\ each arena above it, raising each one's `peak` to its `mapped`.
: ADD-MAPPED ( ^arena n -- )
   {: a:^ n:n :}
   a NULL-PTR = if exit then
   n a ARENA-MAPPED +!
   a ARENA-MAPPED @ a ARENA-PEAK @ max a ARENA-PEAK !
   a ARENA-PARENT @ n RECURSE ;

public

\ Answers the position; until the next MARK or CUT, a block shrunk in place
\ leaves the top at or above it.
: MARK ( ^arena -- n )
   {: a:^ :}
   a ARENA-TOP @ dup a ARENA-FLOOR ! ;


: PEAK ( ^arena -- n ) ARENA-PEAK @ ;

private


\ Unmaps a one-page chunk, its record perhaps zeroed, size included.
: UNMAP-PAGE ( ^chunk -- )
   BYTE-VIEW PAGE MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;


\ Unmaps the kept chunk, which `mapped` counts until then.
: UNMAP-KEPT ( ^arena -- )
   {: a:^ :}
   a ARENA-KEPT @ {: c:^ :}
   c NULL-PTR = if exit then
   NULL-PTR a ARENA-KEPT !
   a PAGE negate ADD-MAPPED
   c UNMAP-PAGE ;


\ A chunk of `size` bytes, counted in `mapped`: the kept one for a page, else a
\ new mapping after the kept one is unmapped; a chunk the OS cannot map throws
\ before a block or the top changes.
: TAKE-CHUNK ( ^arena n -- ^chunk )
   {: a:^ size:n :}
   a ARENA-KEPT @ {: kept:^chunk :}
   size PAGE = kept NULL-PTR <> and if
      NULL-PTR a ARENA-KEPT !
      kept exit
   then
   a UNMAP-KEPT
   size MAP-CHUNK {: c:^chunk :}
   a size ADD-MAPPED
   c ;


\ A new newest chunk with room for `bytes`, a cell multiple.
: GROW ( ^arena n -- )
   {: a:^ bytes:n :}
   bytes CHUNK-BYTES + WHOLE-PAGES {: size:n :}
   a size TAKE-CHUNK {: c:^chunk :}
   a ARENA-NEWEST @ c CHUNK-OLDER !
   a ARENA-TOP @ c CHUNK-BASE !
   size c CHUNK-SIZE !
   c a ARENA-NEWEST ! ;


\ `bytes`, a positive cell multiple, at the top.
: BUMP ( ^arena n -- ^u8 )
   {: a:^ bytes:n :}
   a ROOM bytes < if a bytes GROW then
   a ARENA-TOP @ {: at:n :}
   at bytes + a ARENA-TOP !
   a at ADDRESS ;


\ Answers the code the action threw, 0 when none.
: RUN-ACTION ( ^action -- n )
   {: act:^ :}
   [: act ACTION-ALLOC @ act ACTION-RUN @ execute ;] catch ;


\ The newest action registered at or after `mark`, else NULL-PTR.
: ACTION-SINCE ( ^arena n -- ^action )
   {: a:^ mark:n :}
   a ARENA-ACTIONS @ {: act:^ :}
   act NULL-PTR = if act exit then
   act ACTION-BORN @ mark >= if act exit then
   NULL-PTR ;


\ The newest child made at or after `mark`, else NULL-PTR.
: KID-SINCE ( ^arena n -- ^arena )
   {: a:^ mark:n :}
   a ARENA-KIDS @ {: kid:^ :}
   kid NULL-PTR = if kid exit then
   kid ARENA-BORN @ mark >= if kid exit then
   NULL-PTR ;


\ The actions registered since `mark`. Each leaves the list before it runs,
\ so a run cut short and repeated runs none twice. Answers the first code an
\ action threw, 0 when none.
: RUN-ACTIONS ( ^arena n -- n )
   {: a:^ mark:n :}
   0 begin a mark ACTION-SINCE dup NULL-PTR <> while
      dup ACTION-NEXT @ a ARENA-ACTIONS !
      RUN-ACTION FIRST-ERROR
   repeat drop ;


: UNLINK ( ^arena -- )
   {: a:^ :}
   a ARENA-PARENT @ {: parent:^ :}
   a ARENA-OLDER @ {: older:^ :}
   a ARENA-NEWER @ {: newer:^ :}
   parent NULL-PTR = if exit then
   newer NULL-PTR = if
      older parent ARENA-KIDS !
   else
      older newer ARENA-OLDER !
   then
   older NULL-PTR <> if newer older ARENA-NEWER ! then
   NULL-PTR a ARENA-PARENT ! ;


\ Unmaps the newest chunk and answers its base, where the used bytes of the
\ chunk before it end.
: DROP-NEWEST ( ^arena -- n )
   {: a:^ :}
   a ARENA-NEWEST @ {: c:^ :}
   c CHUNK-BASE @ {: base:n :}
   c CHUNK-OLDER @ a ARENA-NEWEST !
   a c CHUNK-SIZE @ negate ADD-MAPPED
   c UNMAP-CHUNK
   base ;


\ Drops the newest chunk, whose used bytes end at position `end`, and answers
\ its base. One of a page, zeroed, becomes the kept one in place of the old one.
: CUT-NEWEST ( ^arena n -- n )
   {: a:^ end:n :}
   a ARENA-NEWEST @ {: c:^ :}
   c CHUNK-SIZE @ PAGE <> if a DROP-NEWEST exit then
   c CHUNK-BASE @ {: base:n :}
   c CHUNK-OLDER @ a ARENA-NEWEST !
   a UNMAP-KEPT
   0 c BYTE-VIEW end base - CHUNK-BYTES + SPAN:MAKE SPAN:FILL
   c a ARENA-KEPT !
   base ;


\ The first chunk's base, 0, is below every mark, so it stays.
: CHOP ( ^arena n -- )
   {: a:^ mark:n :}
   a ARENA-TOP @
   begin a ARENA-NEWEST @ CHUNK-BASE @ mark >= while a swap CUT-NEWEST repeat
   mark - {: dirty:n :}
   0 a mark ADDRESS dirty SPAN:MAKE SPAN:FILL
   mark a ARENA-TOP ! ;


\ Unmaps the kept chunk and every chunk after the first and answers the first
\ chunk's used bytes, its chunk record included.
: DROP-LATER ( ^arena -- n )
   {: a:^ :}
   a UNMAP-KEPT
   a ARENA-TOP @
   begin a ARENA-NEWEST @ CHUNK-OLDER @ NULL-PTR <> while drop a DROP-NEWEST repeat
   CHUNK-BYTES + ;


: SPARE ( n -- ^n ) cells SPARES + ;


\ A spare first chunk's address, 0 when none is spare.
: TAKE-SPARE ( -- n )
   SPARE-N 0 do
      i SPARE atomic@ dup 0<> if
         dup 0 i SPARE atomic-cas over = if unloop exit then
      then drop
   loop 0 ;


\ True when a free spare cell took the zeroed chunk at `c`.
: KEEP-SPARE ( n -- bool )
   {: c:n :}
   SPARE-N 0 do
      0 c i SPARE atomic-cas 0= if true unloop exit then
   loop false ;


\ The released root arena's first chunk, which holds its record, is zeroed and
\ kept, or unmapped when every spare cell is full.
: GIVE-BACK ( ^arena -- )
   {: a:^ :}
   a DROP-LATER {: used:n :}
   a ARENA-NEWEST @ {: c:^ :}
   0 c BYTE-VIEW used SPAN:MAKE SPAN:FILL
   c NULL-PTR - KEEP-SPARE if exit then
   c UNMAP-PAGE ;


\ A chunk on `free` is zeroed but for its older and base cells.
: HAND-BACK ( ^arena ^arena -- )
   {: a:^ parent:^ :}
   a ARENA-PLACE @ {: place:n :}
   a DROP-LATER {: used:n :}
   a ARENA-NEWEST @ {: c:^ :}
   0 c BYTE-VIEW used SPAN:MAKE SPAN:FILL
   parent ARENA-FREE @ c CHUNK-OLDER !
   place c CHUNK-BASE !
   c parent ARENA-FREE ! ;


\ Unlinks from `free` each chunk at or above `mark`, which CHOP zeroes or
\ unmaps.
: SIFT-FREE ( ^arena n -- )
   {: a:^ mark:n :}
   a ARENA-FREE
   begin dup @ NULL-PTR <> while
      dup @ CHUNK-BASE @ mark >= if
         dup @ CHUNK-OLDER @ over !
      else @ CHUNK-OLDER then
   repeat drop ;


\ Children made since `mark` end before the actions registered since run, so a
\ child's action may use what a parent's action frees. Answers the first code.
: SETTLE ( ^arena n bool -- n )
   {: a:^ mark:n keep:bool :}
   0 begin a mark KID-SINCE dup NULL-PTR <> while
      EMPTY false RECURSE FIRST-ERROR
   repeat drop
   a mark RUN-ACTIONS FIRST-ERROR
   keep if a mark SIFT-FREE a mark CHOP exit then
   a ARENA-PARENT @ {: parent:^ :}
   parent a ARENA-MAPPED @ negate ADD-MAPPED
   a UNLINK
   parent NULL-PTR <> if a parent HAND-BACK exit then
   a GIVE-BACK ;


: WITH-BODY ( R ^arena [ R ^arena -- S ] -- S ) execute ;


\ The arena's allocator: its state is the arena's own record.
: SELF-ALLOC ( ^u8 n -- ^u8 ) swap >ARENA swap EXTENT BUMP ;


\ A shrink zeroes the cut bytes before a later growth reads them or the top
\ block gives them back to the chunk.
: ZERO-TAIL ( ^u8 n n -- )
   {: block:^ old:n new:n :}
   new old < if 0 block new + old new - SPAN:MAKE SPAN:FILL then ;


: IN-PLACE? ( ^arena ^u8 n -- bool )
   {: a:^ block:^ extent:n :}
   block extent + a a ARENA-TOP @ ADDRESS = ;


\ Moves the top by `more`, never below the floor.
: MOVE-TOP ( ^arena n -- )
   {: a:^ more:n :}
   a ARENA-TOP @ more + a ARENA-FLOOR @ max
   a ARENA-TOP ! ;


: SELF-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ block:^ old:n new:n :}
   st >ARENA {: a:^ :}
   old EXTENT {: oe:n :}
   new EXTENT oe - {: more:n :}
   block old new ZERO-TAIL
   a block oe IN-PLACE? if
      more a ROOM <= if a more MOVE-TOP block exit then
   then
   more 0 <= if block exit then
   a oe more + BUMP {: moved:^ :}
   block moved old BYTE-COPY moved ;
\ An arena frees its bytes together, at CUT, RESET or RELEASE.
: SELF-FREE ( ^u8 ^u8 -- ) drop drop ;

: FIRST-CHUNK ( -- ^chunk )
   TAKE-SPARE {: c:n :}
   c 0<> if c SPARE>CHUNK exit then
   PAGE MAP-CHUNK ;

\ An empty arena whose record follows chunk `c`'s, `size` bytes, zeroed; its
\ `mapped` and `peak` stay 0.
: START ( ^chunk n -- ^arena )
   {: c:^chunk size:n :}
   size c CHUNK-SIZE !
   c BYTE-VIEW CHUNK-BYTES + >ARENA {: a:^arena :}
   c a ARENA-NEWEST !
   EMPTY a ARENA-TOP !
   EMPTY a ARENA-FLOOR !
   a BYTE-VIEW [: SELF-ALLOC ;] [: SELF-RESIZE ;] [: SELF-FREE ;]
   a ARENA-ALLOCATOR ALLOC:INIT
   a ;

\ A released child's first chunk, zeroed, after a cell bump, else KID-BYTES
\ bumped, and its position. A CUT to a MARK after either bump keeps the child.
: KID-CHUNK ( ^arena -- ^chunk n )
   {: parent:^ :}
   parent ARENA-TOP @ {: at:n :}
   parent ARENA-FREE @ {: c:^chunk :}
   c NULL-PTR = if parent KID-BYTES BUMP >CHUNK at exit then
   parent CELL BUMP drop
   c CHUNK-OLDER @ parent ARENA-FREE !
   c CHUNK-BASE @ {: place:n :}
   NULL-PTR c CHUNK-OLDER !
   0 c CHUNK-BASE !
   c place ;

public

: NEW ( -- ^arena )
   FIRST-CHUNK PAGE START {: a:^arena :}
   PAGE a ARENA-MAPPED !
   PAGE a ARENA-PEAK !
   a ;


: NEW-IN ( ^arena -- ^arena )
   {: parent:^ :}
   parent ARENA-TOP @ {: at:n :}
   parent KID-CHUNK {: c:^chunk place:n :}
   c KID-BYTES START {: a:^ :}
   at a ARENA-BORN !
   place a ARENA-PLACE !
   parent ARENA-KIDS @ {: older:^ :}
   parent a ARENA-PARENT !
   older a ARENA-OLDER !
   older NULL-PTR <> if a older ARENA-NEWER ! then
   a parent ARENA-KIDS !
   a ;


: ALLOCATOR ( ^arena -- ^ALLOC:allocator ) ARENA-ALLOCATOR ;


\ Answers `len` as asked; the bytes are rounded up to a cell.
: ALLOC ( ^arena n -- ^u8 n )
   {: a:^ len:n :}
   a len EXTENT BUMP len ;


\ The bytes copied into the arena; an empty string allocates nothing.
: COPY ( str ^arena -- str )
   {: s:str a:^ :}
   s STR:LEN 0= if s exit then
   a s STR:LEN ALLOC SPAN:MAKE {: d :}
   s d SPAN:COPY
   d SPAN:$ ;


\ The allocation and its action share one bump, so a chunk the OS cannot map
\ leaves neither. The action runs on this address; it is never resized.
: ALLOC-DISPOSE ( ^arena n [ ^u8 -- ] -- ^u8 n )
   {: a:^ len:n run :}
   len EXTENT {: bytes:n :}
   a ARENA-TOP @ {: at:n :}
   a bytes ACTION-BYTES + BUMP {: p:^ :}
   p bytes + >ACTION {: act:^ :}
   p act ACTION-ALLOC !
   at act ACTION-BORN !
   run act ACTION-RUN !
   a ARENA-ACTIONS @ act ACTION-NEXT !
   act a ARENA-ACTIONS !
   p len ;


\ A block grown across `mark` loses its bytes above it. The first code an
\ action threw is rethrown after the children and actions since it have ended.
: CUT ( ^arena n -- )
   {: a:^ mark:n :}
   mark a ARENA-FLOOR !
   a mark true SETTLE RETHROW ;
: RESET ( ^arena -- ) EMPTY CUT ;
: RELEASE ( ^arena -- )
   dup NULL-PTR = if drop exit then EMPTY false SETTLE RETHROW ;


: WITH ( R [ R ^arena -- S ] -- S )
   {: body :}
   NEW {: a:^ :}
   a body [: WITH-BODY ;] [: a RELEASE ;] finally ;

;package
