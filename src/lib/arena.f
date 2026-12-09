\ arena.f - an arena a program holds by pointer: zeroed allocations that never
\ move, release actions and child arenas, all released together, or those
\ since a MARK by CUT. An arena chains chunks memory.f maps, as a cross-build
\ runs this file on its host, where only the engine's primitives answer for the
\ host's OS. Every mapping is whole granules. The first chunk is one granule
\ and holds the arena's record; each next is twice the newest, up to LARGEST,
\ 64 KiB. Every mapping starts at a multiple of LARGEST and no chunk is larger,
\ as no target's page is: a chain block's chunk is its address rounded down to
\ LARGEST, and as every chunk starts with its record, a block is alone just
\ when it starts at such a multiple. A request the newest chunk has no room for
\ and no listed span serves grows the chain when it is under ALONE-FROM (a
\ granule, or half of LARGEST when that is less); one of ALONE-FROM or more is
\ mapped alone in whole granules, the chain grown first only when the newest
\ chunk has no room for its record. It goes on a list beside the chain; its
\ record is bumped from the newest chunk, so a later MARK is above it, and the
\ newest chunk goes on filling. So neither how many arenas there are nor how
\ large one grows is limited, and the tail a chunk leaves unused stays under
\ ALONE-FROM.
\ Positions run on from chunk to chunk: the first chunk's bytes after its
\ chunk record start at 0, each later chunk's where the chunk before it ends,
\ so a CUT below a span zeroes or unmaps what it handed out.
\ Every byte above the top in the newest chunk is zero. The list holds spans:
\ free bytes below the top and at or above the floor, in any chunk of the chain,
\ two cells or more and zero but for the first two, which hold the next span and
\ the span's size. A chunk's tail and a moved block's old bytes go on it. The
\ list is one list per size class, each newest first: class k holds the spans of
\ 2^k bytes up to 2^(k+1). A request of n bytes the newest chunk has no room for
\ takes the first span of n's class when that holds n, else the first of the
\ lowest class above n's that has one, which holds n whatever its size. No list
\ is walked: equal blocks leave a tail a chunk, all of their class and too small,
\ so a walk would cost each growth every chunk before it. It is taken from the
\ span's start, and the rest goes on its own class when it is two cells or more;
\ MARK, CUT, RESET and RELEASE empty every class. A child is an arena with a
\ chain of its own, linked to its parent only to end with it and to count in its
\ PEAK: PEAK is the most bytes the arena, its blocks alone and its children have
\ mapped at once. LIMIT! sets the most those may map at once: a mapping that
\ would pass the limit of the arena or of one above it is not made, and the
\ request throws E-LIMIT. CUT leaves children; it unmaps each block alone born
\ at or above its mark and each chunk whose positions start at or above it, and
\ zeroes the bytes above the mark in the chunk left newest. RESET is a CUT to
\ the start that ends every child too. RELEASE ends every child and gives back
\ every mapping. No lock: one task uses an arena at a time. A handle used after
\ RELEASE is undefined.
\ The arena's allocator frees without a size: its free unmaps a block alone and
\ leaves any other. Its resize grows a block alone within its mapping while
\ that has room, else maps the new size, copies and unmaps the old mapping; the
\ block keeps its record, so it keeps its birth: a CUT to a mark taken after it
\ was made keeps it however it moved since. It zeroes and lists a moved block's
\ old bytes when they lie at or above the floor, else leaves them until a CUT,
\ RESET or RELEASE.
\ STORAGE CLASS. CALLER-OWNED: the caller releases each arena NEW makes.

require src/lib/error.f
require src/lib/span.f
require src/lib/allocator.f
require src/lib/memory.f
require src/lib/adt/nullable.f

package ARENA
private

-10210 constant E-FIRST
-10219 constant E-LAST

public

-10210 s" an arena would map more bytes than its limit" ERROR:CODE E-LIMIT

private

\ A release action and the allocation it receives, newest first; `born` is the
\ floor at its bump, below every later MARK even when a span held its bytes.
STRUCTURE action DERIVE addr
   FIELD next nullable<action>
   FIELD born n
   FIELD alloc ^u8
   FIELD run [ ^u8 -- ]
;STRUCTURE

\ A chain chunk's record, at its start.
STRUCTURE chunk DERIVE addr
   FIELD older nullable<chunk>
   FIELD base n        \ the position of the first byte after this record
   FIELD size n        \ the chunk's bytes, this record included
;STRUCTURE

\ A block alone's record, bumped from the newest chunk: `older` the next older
\ block's, `base` the record's position.
STRUCTURE lone DERIVE addr
   FIELD older nullable<lone>
   FIELD base n
   FIELD block ^u8
   FIELD size n        \ the block's mapped bytes
;STRUCTURE

\ A span on the list, at its start.
STRUCTURE free-span DERIVE addr
   FIELD next nullable<free-span>
   FIELD size n        \ the span's bytes, these cells included
;STRUCTURE

\ The classes listed: FREE-SPAN-BYTES's, 4, to LARGEST's, 16.
13 constant CLASSES
CLASSES cells constant HEADS

public

STRUCTURE arena OPAQUE DERIVE addr
   FIELD top n
   FIELD newest ^chunk \ the chunk the top is in
   FIELD actions nullable<action>
   FIELD alone nullable<lone> \ the blocks mapped alone, newest first
   FIELD parent nullable<arena>
   FIELD kids nullable<arena>
   FIELD older nullable<arena>
   FIELD newer nullable<arena>
   FIELD floor n       \ the last MARK's answer or CUT's mark
   FIELD mapped n      \ bytes it, its blocks alone and its live children map
   FIELD peak n        \ the most `mapped` has been
   FIELD limit n       \ the most `mapped` may be, 0 for no limit
   BUFFER spans HEADS  \ each class's first span, if it has one
   FIELD listed bool   \ a span was listed since the classes were last emptied
   FIELD allocator ALLOC:allocator
;STRUCTURE

private

EXPORT BOOT:page-bytes

\ The running process's page, at least 16 KiB so 4 KiB pages map no more
\ often: PEAK never counts less than the kernel maps.
: GRANULE ( -- n ) page-bytes 16384 max ;
: LARGEST ( -- n ) MEM-64K ;
: ALONE-FROM ( -- n ) GRANULE LARGEST 2 / min ;
ARENA-BYTES constant EMPTY         \ an empty arena's position

\ The records laid in chunk bytes.
CAST: >ARENA ( ^u8 -- ^arena )
CAST: >CHUNK ( ^u8 -- ^chunk )
CAST: >LONE ( ^u8 -- ^lone )
CAST: >ACTION ( ^u8 -- ^action )
CAST: >FREE-SPAN ( ^u8 -- ^free-span )
CAST: >HEAD ( ^u8 -- ^nullable<free-span> )

: FIRST-ERROR ( n n -- n ) over 0<> if drop else nip then ;


: EXTENT ( n -- n )
   CELL 1- + CELL negate and ;


: WHOLE-GRANULES ( n -- n )
   GRANULE 1- + GRANULE negate and ;


\ A mapping arrives zeroed.
: MAP ( n -- ^u8 )
   MEM:BYTES-ALLOC-LEN MEM:ALLOC-ALIGNED drop ;


: MAP-CHUNK ( n -- ^chunk ) MAP >CHUNK ;


: UNMAP-CHUNK ( ^chunk -- )
   {: c:^ :}
   c BYTE-VIEW c CHUNK-SIZE @ MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;


: ALONE? ( ^u8 -- bool ) PTR>N LARGEST 1- and 0= ;


: CHUNK-OF ( ^u8 -- ^chunk )
   dup PTR>N LARGEST 1- and - >CHUNK ;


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
   n a ARENA-MAPPED +!
   a ARENA-MAPPED @ a ARENA-PEAK @ max a ARENA-PEAK !
   a ARENA-PARENT @ MATCH nullable
      none OF ENDOF
      some OF n RECURSE ENDOF
   ;MATCH ;


\ Whether `n` more bytes pass the limit of the arena or of one above it.
: PAST-LIMIT? ( ^arena n -- bool )
   {: a:^ n:n :}
   a ARENA-LIMIT @ {: most:n :}
   most 0<>  a ARENA-MAPPED @ n + most >  and if true exit then
   a ARENA-PARENT @ MATCH nullable
      none OF false ENDOF
      some OF n RECURSE ENDOF
   ;MATCH ;


: CHECK-LIMIT ( ^arena n -- ) PAST-LIMIT? if E-LIMIT throw then ;


\ Maps `n` bytes, counted in `mapped`; a throw changes nothing.
: MAP-IN ( ^arena n -- ^u8 )
   {: a:^ n:n :}
   a n CHECK-LIMIT
   n MAP {: p:^ :}
   a n ADD-MAPPED
   p ;


\ The class of `n` bytes, `n` above 0: its highest set bit.
: CLASS ( n -- n ) leading-zeros 63 swap - ;


\ The lowest class listed, and the one past the highest.
: LOWEST ( -- n ) FREE-SPAN-BYTES CLASS ;
: PAST ( -- n ) LOWEST CLASSES + ;


\ The cell holding class `k`'s first span, `k` from LOWEST up to PAST.
: HEAD ( ^arena n -- ^nullable<free-span> )
   LOWEST - cells swap ARENA-SPANS swap SPAN:AT >HEAD ;


\ Lists the zeroed `n` bytes at `p` when they are two cells or more.
: ADD-SPAN ( ^arena ^u8 n -- )
   {: a:^ p:^ n:n :}
   n FREE-SPAN-BYTES < if exit then
   a n CLASS HEAD {: head:^ :}
   p >FREE-SPAN {: s:^free-span :}
   head @ s FREE-SPAN-NEXT !
   n s FREE-SPAN-SIZE !
   s NULLABLE:SOME head !
   true a ARENA-LISTED ! ;


\ The first `n` bytes of span `s`, which `head` links, their two cells zeroed.
: CARVE ( ^arena ^nullable<free-span> ^free-span n -- ^u8 )
   {: a:^ head:^ s:^ n:n :}
   s FREE-SPAN-NEXT @ head !
   s FREE-SPAN-SIZE @ n - {: rest:n :}
   s BYTE-VIEW {: p:^ :}
   0 p FREE-SPAN-BYTES SPAN:MAKE SPAN:FILL
   a p n + rest ADD-SPAN
   p ;


\ `n` bytes from the first span class `k` lists when it holds them, else none.
: FROM-CLASS ( ^arena n n -- nullable<u8> )
   {: a:^ k:n n:n :}
   a k HEAD {: head:^ :}
   head @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: s:^ :}
         s FREE-SPAN-SIZE @ n < if NULLABLE:NONE exit then
         a head s n CARVE NULLABLE:SOME ENDOF
   ;MATCH ;



\ `n` bytes from a listed span, else none.
: FROM-SPANS ( ^arena n -- nullable<u8> )
   {: a:^ n:n :}
   PAST n CLASS LOWEST max PAST min ?do
      a i n FROM-CLASS dup NULLABLE:SOME? if unloop exit then drop
   loop NULLABLE:NONE ;


\ Empties every class. After a MARK its spans' bytes lie below the floor until
\ a CUT below them zeroes or unmaps them; a CUT zeroes or unmaps them itself.
: CLEAR-SPANS ( ^arena -- )
   {: a:^ :}
   a ARENA-LISTED @ 0= if exit then
   PAST LOWEST do NULLABLE:NONE a i HEAD ! loop
   false a ARENA-LISTED ! ;

public

\ Answers the position; until the next MARK or CUT, a block shrunk in place
\ leaves the top at or above it.
: MARK ( ^arena -- n )
   {: a:^ :}
   a CLEAR-SPANS
   a ARENA-TOP @ dup a ARENA-FLOOR ! ;


: PEAK ( ^arena -- n ) ARENA-PEAK @ ;


\ 0 lifts the limit; one below what is mapped stops only further mappings.
: LIMIT! ( ^arena n -- ) swap ARENA-LIMIT ! ;

private


: TAKE-CHUNK ( ^arena n -- ^chunk ) MAP-IN >CHUNK ;


\ A new newest chunk twice the newest, up to LARGEST: as the newest is a
\ granule or more, at least twice ALONE-FROM, so any bump under ALONE-FROM fits.
: GROW ( ^arena -- )
   {: a:^ :}
   a ARENA-NEWEST @ {: old:^chunk :}
   old CHUNK-SIZE @ 2 * LARGEST min {: size:n :}
   a size TAKE-CHUNK {: c:^chunk :}
   a a a ARENA-TOP @ ADDRESS a ROOM ADD-SPAN
   old CHUNK-BASE @ old CHUNK-SIZE @ + CHUNK-BYTES - {: end:n :}
   old NULLABLE:SOME c CHUNK-OLDER !
   end c CHUNK-BASE !
   size c CHUNK-SIZE !
   c a ARENA-NEWEST !
   end a ARENA-TOP ! ;


\ Maps `bytes`, ALONE-FROM or more and a cell multiple, alone, then bumps its
\ record in the room the caller left, so a failed map leaves no record.
: ALONE ( ^arena n -- ^u8 )
   {: a:^ bytes:n :}
   bytes WHOLE-GRANULES {: size:n :}
   a size MAP-IN {: p:^ :}
   a ARENA-TOP @ {: at:n :}
   a at ADDRESS >LONE {: r:^lone :}
   at LONE-BYTES + a ARENA-TOP !
   a ARENA-ALONE @ r LONE-OLDER !
   at r LONE-BASE !
   p r LONE-BLOCK !
   size r LONE-SIZE !
   r NULLABLE:SOME a ARENA-ALONE !
   p ;


\ `bytes`, a positive cell multiple, at the top, from a span or alone.
: BUMP ( ^arena n -- ^u8 )
   {: a:^ bytes:n :}
   a ROOM bytes < if
      a bytes FROM-SPANS MATCH nullable
         none OF ENDOF
         some OF exit ENDOF
      ;MATCH
      bytes ALONE-FROM <  a ROOM LONE-BYTES <  or if a GROW then
      bytes ALONE-FROM >=  a ROOM bytes <  or if a bytes ALONE exit then
   then
   a ARENA-TOP @ {: at:n :}
   at bytes + a ARENA-TOP !
   a at ADDRESS ;


: ACT ( ^action -- )
   {: act:^ :}
   act ACTION-ALLOC @ act ACTION-RUN @ execute ;


\ The newest action registered at or after `mark`, else none.
: ACTION-SINCE ( ^arena n -- nullable<action> )
   {: a:^ mark:n :}
   a ARENA-ACTIONS @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: act:^ :}
         act ACTION-BORN @ mark >= if act NULLABLE:SOME exit then
         NULLABLE:NONE ENDOF
   ;MATCH ;


\ ACTION-SINCE's action, taken off the list.
: NEXT-ACTION ( ^arena n -- nullable<action> )
   {: a:^ mark:n :}
   a mark ACTION-SINCE dup MATCH nullable
      none OF ENDOF
      some OF ACTION-NEXT @ a ARENA-ACTIONS ! ENDOF
   ;MATCH ;


\ The newest block alone born at or after `mark`, else none.
: ALONE-SINCE ( ^arena n -- nullable<lone> )
   {: a:^ mark:n :}
   a ARENA-ALONE @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: r:^ :}
         r LONE-BASE @ mark >= if r NULLABLE:SOME exit then
         NULLABLE:NONE ENDOF
   ;MATCH ;


\ RUN-ACTIONS after an action threw rc: the rest run whatever they throw,
\ then rc is thrown.
: RUN-AFTER ( n ^arena n -- )
   {: rc:n a:^ mark:n :}
   rc begin a mark NEXT-ACTION MATCH nullable
      none OF true ENDOF
      some OF [: ACT ;] catch FIRST-ERROR false ENDOF
   ;MATCH until throw ;

\ The actions since `mark`; each leaves the list before it runs, so a repeated
\ run runs none twice. All run; the first code one threw is then thrown.
: RUN-ACTIONS ( ^arena n -- )
   {: a:^ mark:n :}
   begin a mark NEXT-ACTION MATCH nullable
      none OF true ENDOF
      some OF
         [: ACT ;] catch dup 0<> if a mark RUN-AFTER then drop false
      ENDOF
   ;MATCH until ;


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
   begin a mark ALONE-SINCE MATCH nullable
      none OF true ENDOF
      some OF a swap DROP-LONE false ENDOF
   ;MATCH until ;


: DETACH ( ^arena ^arena -- )
   {: a:^ parent:^ :}
   a ARENA-OLDER @ {: older :}
   a ARENA-NEWER @ MATCH nullable
      none OF older parent ARENA-KIDS ! ENDOF
      some OF older swap ARENA-OLDER ! ENDOF
   ;MATCH
   older MATCH nullable
      none OF ENDOF
      some OF a ARENA-NEWER @ swap ARENA-NEWER ! ENDOF
   ;MATCH
   NULLABLE:NONE a ARENA-PARENT ! ;


: UNLINK ( ^arena -- )
   {: a:^ :}
   a ARENA-PARENT @ MATCH nullable
      none OF ENDOF
      some OF a swap DETACH ENDOF
   ;MATCH ;


\ Unmaps the newest chunk, leaving `older` newest, and answers its base, where
\ `older` ends.
: DROP-NEWEST ( ^arena ^chunk -- n )
   {: a:^ older:^ :}
   a ARENA-NEWEST @ {: c:^ :}
   c CHUNK-BASE @ {: base:n :}
   older a ARENA-NEWEST !
   a c CHUNK-SIZE @ negate ADD-MAPPED
   c UNMAP-CHUNK
   base ;


\ The chunk before the newest when the newest's positions start at or above
\ `mark`, else none.
: OLDER-SINCE ( ^arena n -- nullable<chunk> )
   {: a:^ mark:n :}
   a ARENA-NEWEST @ {: c:^ :}
   c CHUNK-BASE @ mark < if NULLABLE:NONE exit then
   c CHUNK-OLDER @ ;


\ The first chunk's base, 0, is below every mark, so it stays.
: CHOP ( ^arena n -- )
   {: a:^ mark:n :}
   a CLEAR-SPANS
   a mark DROP-ALONE
   a ARENA-TOP @
   begin a mark OLDER-SINCE MATCH nullable
      none OF true ENDOF
      some OF nip a swap DROP-NEWEST false ENDOF
   ;MATCH until
   mark - {: dirty:n :}
   0 a mark ADDRESS dirty SPAN:MAKE SPAN:FILL
   mark a ARENA-TOP ! ;


\ Unmaps every block alone and every chunk after the first.
: DROP-LATER ( ^arena -- )
   {: a:^ :}
   a EMPTY DROP-ALONE
   begin a 0 OLDER-SINCE MATCH nullable
      none OF true ENDOF
      some OF a swap DROP-NEWEST drop false ENDOF
   ;MATCH until ;


\ Unmaps every mapping of the released arena, its first chunk last.
: GIVE-BACK ( ^arena -- )
   {: a:^ :}
   a DROP-LATER
   a ARENA-NEWEST @ {: c:^ :}
   c BYTE-VIEW GRANULE MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;


\ Chops the arena back to `mark`, or unlinks and unmaps it when not kept.
: ENDING ( ^arena n bool -- )
   {: a:^ mark:n keep:bool :}
   keep if a mark CHOP exit then
   a ARENA-PARENT @ MATCH nullable
      none OF ENDOF
      some OF a ARENA-MAPPED @ negate ADD-MAPPED ENDOF
   ;MATCH
   a UNLINK
   a GIVE-BACK ;

\ SETTLE after a child threw rc: q settles each child left, the actions run
\ and the arena ends, whatever they throw; then rc is thrown.
: SETTLE-AFTER ( n ^arena n bool [ ^arena -- ] -- )
   {: rc:n a:^ mark:n keep:bool q :}
   rc begin a ARENA-KIDS @ MATCH nullable
      none OF true ENDOF
      some OF q catch FIRST-ERROR false ENDOF
   ;MATCH until
   [: a mark RUN-ACTIONS ;] catch FIRST-ERROR
   a mark keep ENDING
   throw ;

\ Children end before the actions since `mark` run, so a child's action may use
\ what a parent's frees. All run; the first code thrown is then thrown.
: SETTLE ( ^arena n bool bool -- )
   {: a:^ mark:n kids:bool keep:bool :}
   kids if
      begin a ARENA-KIDS @ MATCH nullable
         none OF true ENDOF
         some OF
            [: EMPTY true false RECURSE ;] catch dup 0<> if
               a mark keep [: EMPTY true false RECURSE ;] SETTLE-AFTER
            then drop false
         ENDOF
      ;MATCH until
   then
   a mark ACTION-SINCE NULLABLE:SOME? 0= if a mark keep ENDING exit then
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


\ The record of the block alone at `block`, else none.
: LONE-OF ( ^arena ^u8 -- nullable<lone> )
   {: a:^ block:^ :}
   a ARENA-ALONE @ begin dup MATCH nullable
      none OF exit ENDOF
      some OF dup LONE-BLOCK @ block = if drop exit then
         LONE-OLDER @ nip ENDOF
   ;MATCH again ;


\ The record of block alone `block`: one this arena's ALONE made stays on its
\ list until freed.
: RECORD-OF ( ^arena ^u8 -- ^lone )
   LONE-OF MATCH nullable
      none OF
         s" arena: a block alone has no record" EXIT-STATUS:INTERNAL die
      ENDOF
      some OF ENDOF
   ;MATCH ;


\ The link holding record `r`: the list's head or an older record's `older`.
: LINK-TO ( ^arena ^lone -- ^nullable<lone> )
   {: a:^ r:^ :}
   r NULLABLE:SOME {: it :}
   a ARENA-ALONE begin dup @ it <> while
      dup @ MATCH nullable
         none OF
            s" arena: a record is off its list" EXIT-STATUS:INTERNAL die
         ENDOF
         some OF nip LONE-OLDER ENDOF
      ;MATCH
   repeat ;


\ Takes record `r` off the list of blocks alone, which keeps its order.
: UNLINK-LONE ( ^arena ^lone -- )
   {: a:^ r:^ :}
   r LONE-OLDER @ a r LINK-TO ! ;


\ Record `r`'s block, holding `old` bytes, grown to `bytes`, a cell multiple;
\ a failed map changes nothing.
: REGROW-LONE ( ^arena ^lone n n -- ^u8 )
   {: a:^ r:^ old:n bytes:n :}
   r LONE-BLOCK @ {: block:^ :}
   bytes r LONE-SIZE @ <= if block exit then
   bytes WHOLE-GRANULES {: size:n :}
   a size MAP-IN {: p:^ :}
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


\ True when chain block `block`'s position is at or above the floor, where a
\ span may hold its bytes.
: SINCE-FLOOR? ( ^arena ^u8 -- bool )
   {: a:^ block:^ :}
   block CHUNK-OF {: c:^chunk :}
   block c BYTE-VIEW CHUNK-BYTES + - c CHUNK-BASE @ +
   a ARENA-FLOOR @ >= ;


\ Zeroes the `n` bytes at `p` and lists them.
: RECLAIM ( ^arena ^u8 n -- )
   {: a:^ p:^ n:n :}
   0 p n SPAN:MAKE SPAN:FILL
   a p n ADD-SPAN ;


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
   block ALONE? if a a block RECORD-OF old oe more + REGROW-LONE exit then
   a block SINCE-FLOOR? {: freed:bool :}
   a oe more + BUMP {: moved:^ :}
   block moved old BYTE-COPY
   freed if a block oe RECLAIM then
   moved ;

: SELF-FREE ( ^u8 ^u8 -- )
   {: st:^ block:^ :}
   block ALONE? 0= if exit then
   st >ARENA {: a:^ :}
   a block RECORD-OF {: r:^ :}
   a r UNLINK-LONE
   a r UNMAP-LONE ;

\ An empty arena whose record follows a zeroed first chunk's; `mapped` and
\ `peak` stay 0.
: START ( -- ^arena )
   GRANULE MAP-CHUNK {: c:^chunk :}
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
   parent GRANULE CHECK-LIMIT
   START {: a:^ :}
   parent ARENA-KIDS @ {: older :}
   parent NULLABLE:SOME a ARENA-PARENT !
   older a ARENA-OLDER !
   older MATCH nullable
      none OF ENDOF
      some OF a NULLABLE:SOME swap ARENA-NEWER ! ENDOF
   ;MATCH
   a NULLABLE:SOME parent ARENA-KIDS !
   a GRANULE ADD-MAPPED
   a ;


: ALLOCATOR ( ^arena -- ^ALLOC:allocator ) ARENA-ALLOCATOR ;


\ Answers `len`, above 0, as asked; the bytes are rounded up to a cell.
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
   a bytes ACTION-BYTES + BUMP {: p:^ :}
   p bytes + >ACTION {: act:^ :}
   p act ACTION-ALLOC !
   a ARENA-FLOOR @ act ACTION-BORN !
   run act ACTION-RUN !
   a ARENA-ACTIONS @ act ACTION-NEXT !
   act NULLABLE:SOME a ARENA-ACTIONS !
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
