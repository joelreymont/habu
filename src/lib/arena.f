\ arena.f - an arena a program holds by pointer: zeroed allocations that never
\ move, release actions and child arenas, all released together, or those
\ since a MARK by CUT. An arena chains chunks memory.f maps, as a cross-build
\ runs this file on its host, where only the engine's primitives answer for
\ the host's OS. Every mapping is whole granules. The first chunk is one
\ granule and holds the arena's record; each next is twice the newest, up to
\ LARGEST, 64 KiB. A request that does not fit in the newest chunk is mapped
\ alone in whole granules when it is ALONE-FROM or more: a granule, or half of
\ LARGEST when that is less. It goes on a list beside the chain; its record is
\ bumped from the newest chunk, so a later MARK is above it, and the newest
\ chunk goes on filling. So neither how many arenas there are nor how large
\ one grows is limited, and the tail a chunk leaves unused stays under
\ ALONE-FROM.
\ Positions run on from chunk to chunk: the first chunk's bytes after its
\ chunk record start at 0, each later chunk's at the top when it was made, so
\ an unused tail has no position. Every byte above the top in the newest
\ chunk is zero. A child is an arena with a chain of its own, linked to its
\ parent only to end with it and to count in its PEAK: PEAK is the most bytes
\ the arena, its blocks alone and its children have mapped at once. CUT
\ leaves children; it unmaps each block alone born at or above its mark and
\ gives back each chunk made at or above it but keeps the lowest, zeroed past
\ its record, for the next growth, which the ladder makes the same size; it
\ zeroes the bytes above the mark in the chunk left newest. RESET is a CUT to
\ the start that ends every child too. RELEASE ends every child and gives back
\ every mapping but the first chunk, which it zeroes and keeps for the next
\ NEW or NEW-IN while fewer than SPARE-N are kept, so a NEW paired with
\ RELEASE maps nothing in steady state. No lock: one task uses an arena at a
\ time. A handle used after RELEASE is undefined. An arena provides an
\ allocator that gives back a block alone at once: its free unmaps it, and its
\ resize grows it within its mapping while that has room, else maps the new
\ size, copies and unmaps the old mapping. The block keeps its record, so it
\ keeps its birth: a CUT to a mark taken after it was made keeps it however it
\ moved since. Any other block's free does nothing, and its resize leaves a
\ moved block's old bytes in place until a CUT, RESET or RELEASE.
\ STORAGE CLASS. CALLER-OWNED: the caller releases each arena NEW makes.
\ PROCESS-WIDE: the spare first chunks, a CAS per move; a build leaves them out.

require src/lib/span.f
require src/lib/allocator.f
require src/lib/memory.f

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

\ A chain chunk's record, at its start.
STRUCTURE chunk DERIVE addr
   FIELD older ^chunk
   FIELD base n        \ the position of the first byte after this record
   FIELD size n        \ the chunk's bytes, this record included
;STRUCTURE

\ A block alone's record, bumped from the newest chunk: `older` the next older
\ block's, `base` the record's position.
STRUCTURE lone DERIVE addr
   FIELD older ^lone
   FIELD base n
   FIELD block ^u8
   FIELD size n        \ the block's mapped bytes
;STRUCTURE

public

STRUCTURE arena OPAQUE DERIVE addr
   FIELD top n
   FIELD newest ^chunk \ the chunk the top is in
   FIELD actions ^action
   FIELD alone ^lone   \ the blocks mapped alone, newest first
   FIELD parent ^arena
   FIELD kids ^arena
   FIELD older ^arena
   FIELD newer ^arena
   FIELD floor n       \ the last MARK's answer or CUT's mark
   FIELD mapped n      \ bytes it, its blocks alone and its live children map
   FIELD peak n        \ the most `mapped` has been
   FIELD kept ^chunk   \ a chunk a CUT gave back, zeroed past its record
   FIELD allocator ALLOC:allocator
;STRUCTURE

private

EXPORT BOOT:page-bytes

\ The running process's page, at least 16 KiB so 4 KiB pages map no more
\ often: PEAK never counts less than the kernel maps.
: GRANULE ( -- n ) page-bytes 16384 max ;
: LARGEST ( -- n ) 65536 ;
: ALONE-FROM ( -- n ) GRANULE LARGEST 2 / min ;
ARENA-BYTES constant EMPTY         \ an empty arena's position

\ Each cell is 0 or a zeroed first chunk no arena holds. A task takes or gives
\ one by a compare-and-swap of its cell, so each kept chunk goes to one arena.
4 constant SPARE-N
create SPARES SPARE-N cells SCRATCH-ALLOT

\ The records laid in chunk bytes.
CAST: >ARENA ( ^u8 -- ^arena )
CAST: >CHUNK ( ^u8 -- ^chunk )
CAST: >LONE ( ^u8 -- ^lone )
CAST: SPARE>CHUNK ( n -- ^chunk )
CAST: >ACTION ( ^u8 -- ^action )

: FIRST-ERROR ( n n -- n ) over 0<> if drop else nip then ;


: EXTENT ( n -- n )
   CELL 1- + CELL negate and ;


: WHOLE-GRANULES ( n -- n )
   GRANULE 1- + GRANULE negate and ;


\ A mapping arrives zeroed.
: MAP ( n -- ^u8 )
   MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop ;


: MAP-CHUNK ( n -- ^chunk ) MAP >CHUNK ;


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


\ Unmaps the kept chunk, which `mapped` counts until then.
: UNMAP-KEPT ( ^arena -- )
   {: a:^ :}
   a ARENA-KEPT @ {: c:^ :}
   c NULL-PTR = if exit then
   NULL-PTR a ARENA-KEPT !
   a c CHUNK-SIZE @ negate ADD-MAPPED
   c UNMAP-CHUNK ;


\ A chunk of `size` bytes, counted in `mapped`: the kept one, which the ladder
\ made that size, else a new one; a failed map throws, changing nothing.
: TAKE-CHUNK ( ^arena n -- ^chunk )
   {: a:^ size:n :}
   a ARENA-KEPT @ {: kept:^chunk :}
   kept NULL-PTR <> if NULL-PTR a ARENA-KEPT ! kept exit then
   size MAP-CHUNK {: c:^chunk :}
   a size ADD-MAPPED
   c ;


\ A new newest chunk twice the newest, up to LARGEST: as the newest is a
\ granule or more, at least twice ALONE-FROM, so any bump under ALONE-FROM fits.
: GROW ( ^arena -- )
   {: a:^ :}
   a ARENA-NEWEST @ {: old:^chunk :}
   old CHUNK-SIZE @ 2 * LARGEST min {: size:n :}
   a size TAKE-CHUNK {: c:^chunk :}
   old c CHUNK-OLDER !
   a ARENA-TOP @ c CHUNK-BASE !
   size c CHUNK-SIZE !
   c a ARENA-NEWEST ! ;


\ `bytes`, a cell multiple of ALONE-FROM or more, mapped alone. Its record comes
\ from the newest chunk, grown first, so a failed map moves no position.
: ALONE ( ^arena n -- ^u8 )
   {: a:^ bytes:n :}
   a ROOM LONE-BYTES < if a GROW then
   bytes WHOLE-GRANULES {: size:n :}
   size MAP {: p:^ :}
   a size ADD-MAPPED
   a ARENA-TOP @ {: at:n :}
   a at ADDRESS >LONE {: r:^lone :}
   at LONE-BYTES + a ARENA-TOP !
   a ARENA-ALONE @ r LONE-OLDER !
   at r LONE-BASE !
   p r LONE-BLOCK !
   size r LONE-SIZE !
   r a ARENA-ALONE !
   p ;


\ `bytes`, a positive cell multiple, at the top or alone.
: BUMP ( ^arena n -- ^u8 )
   {: a:^ bytes:n :}
   a ROOM bytes < if
      bytes ALONE-FROM >= if a bytes ALONE exit then
      a GROW
   then
   a ARENA-TOP @ {: at:n :}
   at bytes + a ARENA-TOP !
   a at ADDRESS ;


: ACT ( ^action -- )
   {: act:^ :}
   act ACTION-ALLOC @ act ACTION-RUN @ execute ;


\ The newest action registered at or after `mark`, else NULL-PTR.
: ACTION-SINCE ( ^arena n -- ^action )
   {: a:^ mark:n :}
   a ARENA-ACTIONS @ {: act:^ :}
   act NULL-PTR = if act exit then
   act ACTION-BORN @ mark >= if act exit then
   NULL-PTR ;


\ The newest block alone born at or after `mark`, else NULL-PTR.
: ALONE-SINCE ( ^arena n -- ^lone )
   {: a:^ mark:n :}
   a ARENA-ALONE @ {: r:^ :}
   r NULL-PTR = if r exit then
   r LONE-BASE @ mark >= if r exit then
   NULL-PTR ;


\ RUN-ACTIONS after an action threw rc: the rest run whatever they throw,
\ then rc is thrown.
: RUN-AFTER ( n ^arena n -- )
   {: rc:n a:^ mark:n :}
   rc begin a mark ACTION-SINCE dup NULL-PTR <> while
      dup ACTION-NEXT @ a ARENA-ACTIONS !
      [: ACT ;] catch FIRST-ERROR
   repeat drop throw ;

\ The actions since `mark`; each leaves the list before it runs, so a repeated
\ run runs none twice. All run; the first code one threw is then thrown.
: RUN-ACTIONS ( ^arena n -- )
   {: a:^ mark:n :}
   begin a mark ACTION-SINCE dup NULL-PTR <> while
      dup ACTION-NEXT @ a ARENA-ACTIONS !
      [: ACT ;] catch dup 0<> if a mark RUN-AFTER then drop
   repeat drop ;


\ Unmaps the block of record `r`, which `mapped` counts until then.
: UNMAP-LONE ( ^arena ^lone -- )
   {: a:^ r:^ :}
   a r LONE-SIZE @ negate ADD-MAPPED
   r LONE-BLOCK @ r LONE-SIZE @ MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;


\ Unmaps the newest block alone.
: DROP-LONE ( ^arena ^lone -- )
   {: a:^ r:^ :}
   r LONE-OLDER @ a ARENA-ALONE !
   a r UNMAP-LONE ;


\ Unmaps the blocks alone born since `mark`, before the chain bytes holding
\ their records are zeroed or unmapped.
: DROP-ALONE ( ^arena n -- )
   {: a:^ mark:n :}
   begin a mark ALONE-SINCE dup NULL-PTR <> while
      a swap DROP-LONE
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


\ Drops the newest chunk, used up to position `end`, for the kept one and
\ answers its base; the last a CUT to `mark` drops is zeroed past its record.
: CUT-NEWEST ( ^arena n n -- n )
   {: a:^ end:n mark:n :}
   a ARENA-NEWEST @ {: c:^ :}
   c CHUNK-BASE @ {: base:n :}
   c CHUNK-OLDER @ a ARENA-NEWEST !
   a UNMAP-KEPT
   a ARENA-NEWEST @ CHUNK-BASE @ mark < if
      0 c BYTE-VIEW CHUNK-BYTES + end base - SPAN:MAKE SPAN:FILL
   then
   c a ARENA-KEPT !
   base ;


\ The first chunk's base, 0, is below every mark, so it stays.
: CHOP ( ^arena n -- )
   {: a:^ mark:n :}
   a mark DROP-ALONE
   a ARENA-TOP @
   begin a ARENA-NEWEST @ CHUNK-BASE @ mark >= while
      a swap mark CUT-NEWEST
   repeat
   mark - {: dirty:n :}
   0 a mark ADDRESS dirty SPAN:MAKE SPAN:FILL
   mark a ARENA-TOP ! ;


\ Unmaps the kept chunk, every block alone and every chunk after the first,
\ and answers the first chunk's used bytes, its chunk record included.
: DROP-LATER ( ^arena -- n )
   {: a:^ :}
   a UNMAP-KEPT
   a EMPTY DROP-ALONE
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


\ The released arena's first chunk, which holds its record, is zeroed and
\ kept, or unmapped when every spare cell is full.
: GIVE-BACK ( ^arena -- )
   {: a:^ :}
   a DROP-LATER {: used:n :}
   a ARENA-NEWEST @ {: c:^ :}
   0 c BYTE-VIEW used SPAN:MAKE SPAN:FILL
   c NULL-PTR - KEEP-SPARE if exit then
   c BYTE-VIEW GRANULE MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;


\ Chops the arena back to `mark`, or unlinks and unmaps it when not kept.
: ENDING ( ^arena n bool -- )
   {: a:^ mark:n keep:bool :}
   keep if a mark CHOP exit then
   a ARENA-PARENT @ a ARENA-MAPPED @ negate ADD-MAPPED
   a UNLINK
   a GIVE-BACK ;

\ SETTLE after a child threw rc: q settles each child left, the actions run
\ and the arena ends, whatever they throw; then rc is thrown.
: SETTLE-AFTER ( n ^arena n bool [ ^arena -- ] -- )
   {: rc:n a:^ mark:n keep:bool q :}
   rc begin a ARENA-KIDS @ dup NULL-PTR <> while
      q catch FIRST-ERROR
   repeat drop
   [: a mark RUN-ACTIONS ;] catch FIRST-ERROR
   a mark keep ENDING
   throw ;

\ Children end before the actions since `mark` run, so a child's action may use
\ what a parent's frees. All run; the first code thrown is then thrown.
: SETTLE ( ^arena n bool bool -- )
   {: a:^ mark:n kids:bool keep:bool :}
   kids if
      begin a ARENA-KIDS @ dup NULL-PTR <> while
         [: EMPTY true false RECURSE ;] catch dup 0<> if
            a mark keep [: EMPTY true false RECURSE ;] SETTLE-AFTER
         then drop
      repeat drop
   then
   [: a mark RUN-ACTIONS ;] catch {: rc:n :}
   a mark keep ENDING
   rc 0<> if rc throw then ;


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


\ The record of the block alone at `block`, else NULL-PTR.
: LONE-OF ( ^arena ^u8 -- ^lone )
   {: a:^ block:^ :}
   a ARENA-ALONE @
   begin dup NULL-PTR <> while
      dup LONE-BLOCK @ block = if exit then
      LONE-OLDER @
   repeat ;


\ Takes record `r` off the list of blocks alone, which keeps its order.
: UNLINK-LONE ( ^arena ^lone -- )
   {: a:^ r:^ :}
   a ARENA-ALONE @ r = if r LONE-OLDER @ a ARENA-ALONE ! exit then
   a ARENA-ALONE @
   begin dup LONE-OLDER @ r <> while LONE-OLDER @ repeat
   r LONE-OLDER @ swap LONE-OLDER ! ;


\ Record `r`'s block, holding `old` bytes, grown to `bytes`, a cell multiple;
\ a failed map changes nothing.
: REGROW-LONE ( ^arena ^lone n n -- ^u8 )
   {: a:^ r:^ old:n bytes:n :}
   r LONE-BLOCK @ {: block:^ :}
   bytes r LONE-SIZE @ <= if block exit then
   bytes WHOLE-GRANULES {: size:n :}
   size MAP {: p:^ :}
   a size ADD-MAPPED
   block p old BYTE-COPY
   a r UNMAP-LONE
   p r LONE-BLOCK !
   size r LONE-SIZE !
   p ;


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
   a block LONE-OF {: r:^ :}
   r NULL-PTR <> if a r old oe more + REGROW-LONE exit then
   a oe more + BUMP {: moved:^ :}
   block moved old BYTE-COPY moved ;

: SELF-FREE ( ^u8 ^u8 -- )
   {: st:^ block:^ :}
   st >ARENA {: a:^ :}
   a block LONE-OF {: r:^ :}
   r NULL-PTR = if exit then
   a r UNLINK-LONE
   a r UNMAP-LONE ;

: FIRST-CHUNK ( -- ^chunk )
   TAKE-SPARE {: c:n :}
   c 0<> if c SPARE>CHUNK exit then
   GRANULE MAP-CHUNK ;

\ An empty arena whose record follows a zeroed first chunk's; `mapped` and
\ `peak` stay 0.
: START ( -- ^arena )
   FIRST-CHUNK {: c:^chunk :}
   GRANULE c CHUNK-SIZE !
   c BYTE-VIEW CHUNK-BYTES + >ARENA {: a:^arena :}
   c a ARENA-NEWEST !
   EMPTY a ARENA-TOP !
   EMPTY a ARENA-FLOOR !
   a BYTE-VIEW [: SELF-ALLOC ;] [: SELF-RESIZE ;] [: SELF-FREE ;]
   a ARENA-ALLOCATOR ALLOC:INIT
   a ;

public

: NEW ( -- ^arena )
   START {: a:^arena :}
   a GRANULE ADD-MAPPED
   a ;


: NEW-IN ( ^arena -- ^arena )
   {: parent:^ :}
   START {: a:^ :}
   parent ARENA-KIDS @ {: older:^ :}
   parent a ARENA-PARENT !
   older a ARENA-OLDER !
   older NULL-PTR <> if a older ARENA-NEWER ! then
   a parent ARENA-KIDS !
   a GRANULE ADD-MAPPED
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
\ leaves neither. The action runs on this address; it is never resized or freed.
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


\ A block grown across `mark` loses its bytes above it; the first code an
\ action threw is rethrown once all have run. Children stay; RESET ends them.
: CUT ( ^arena n -- )
   {: a:^ mark:n :}
   mark a ARENA-FLOOR !
   a mark false true SETTLE ;
: RESET ( ^arena -- )
   {: a:^ :}
   EMPTY a ARENA-FLOOR !
   a EMPTY true true SETTLE ;
: RELEASE ( ^arena -- )
   dup NULL-PTR = if drop exit then EMPTY true false SETTLE ;


: WITH ( R [ R ^arena -- S ] -- S )
   {: body :}
   NEW {: a:^ :}
   a body [: WITH-BODY ;] [: a RELEASE ;] finally ;

;package
