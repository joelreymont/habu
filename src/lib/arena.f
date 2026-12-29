\ arena.f - an arena a program holds by pointer: zeroed allocations that never
\ move, release actions and child arenas, all released together, or those
\ since a MARK by CUT, which lists again the spans listed at the MARK. An
\ arena chains chunks memory.f maps, as a cross-build runs this file on its
\ host, where only the engine's primitives answer for the host's OS. Every
\ mapping is whole granules. The first chunk is one granule and holds the
\ arena's record; each next is twice the newest, up to LARGEST,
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
\ so a CUT below a span zeroes or unmaps what it handed out. The arena's `brim`
\ and `origin` restate the newest chunk's record and change only in NEWEST!.
\ Every byte above the top in the newest chunk is zero. The list holds spans:
\ free bytes below the top, in any chunk of the chain, three cells or more, the
\ first two holding the next span and the span's size. A chunk's tail and a
\ moved block's old bytes go on it. The list is one list per size class, each
\ newest first: class k holds the spans serving 2^k bytes up to 2^(k+1) past
\ their two cells, so each serves a request of 2^k bytes, an original too.
\ One span at most is open, taken off its list: a request of n bytes, but an
\ action's, takes the open span's next n bytes while it holds them; else the
\ first span of the lowest class from the least k with 2^k at least n up, which
\ is opened, the open span's rest going on its class; else the top while the
\ newest chunk has room; else, before the chain grows or a block is mapped
\ alone, the first span of n's class when it holds n bytes past two cells.
\ The bytes are zeroed as they are taken. No list is walked: equal blocks
\ leave a tail a chunk, all of their class and too small, so a walk would cost
\ each growth every chunk before it.
\ An epoch runs from a MARK or CUT to the next; its floor names it. The first
\ change of a place, a class or OPEN, the open span, in an epoch whose floor
\ is above EMPTY bumps a record of the place's first span at the top. A bump
\ moves the top, so a record or an action is born below a MARK exactly when
\ made before it, wherever its bytes lie. The open span is fresh while
\ `fresh` is the floor, as when it was opened or renewed then. A request a
\ stale one holds, or one switching from it, first renews it: its two cells
\ are written where it starts, holding none and its bytes, it is recorded as
\ OPEN's first span and goes on past them, so a MARK stores nothing for it. The
\ newest run is the records born at or above the floor: an epoch's, one per
\ place. While `noted` is not UNKNOWN, `recorded` and `records` hold the places
\ of the newest run at the floor `noted` and each one's newest record, so
\ finding a place's is one load. Only a record made and RESTORE taking one
\ off change the newest run: `noted` is UNKNOWN after START and after RESTORE
\ takes a record off, and a lookup at a floor other than `noted` notes the
\ floor anew. A chunk grown for a record leaves the old one's tail, under a
\ record, unlisted, so making one changes no place.
\ A span listed when its class's record was made, an original, is first in
\ its class only below every span listed since; it is opened past its two
\ cells, which keep linking the span recorded. A CUT to a mark above EMPTY
\ takes off the records made at or above it and puts back each place's first
\ span from its oldest of them, the lists and the open span at the mark,
\ before the bytes holding the records are zeroed or unmapped. A CUT to EMPTY,
\ RESET and RELEASE empty every place: a span listed there lies at or above
\ the mark.
\ A child is an arena with a chain of its own, linked to its parent only to
\ end with it and to count in its PEAK: PEAK is the most bytes the arena, its
\ blocks alone and its children have mapped at once.
\ LIMIT! sets the most those may map at once: a mapping that would pass the
\ limit of the arena or of one above it is not made, and the request throws
\ E-LIMIT. CUT leaves children; it unmaps each block alone born at or above its
\ mark and each chunk whose positions start at or above it, and zeroes the bytes
\ above the mark in the chunk left newest; the actions, records, blocks alone
\ and chunks are each newest first by birth, so with every head below the mark
\ and, at EMPTY, no span listed or open, it only zeroes those bytes. RESET is
\ a CUT to the start that ends every child too. RELEASE ends every child and
\ gives back every mapping but the first chunk while the releasing task holds
\ no spare: that chunk, zeroed up to the top, becomes its spare, which the next
\ START on the task takes instead of mapping one. No lock: one task uses an
\ arena at a time. A handle used after RELEASE is undefined.
\ The arena's allocator frees without a size: its free unmaps a block alone and
\ leaves any other. Its resize grows a block alone within its mapping while
\ that has room, else maps the new size, copies and unmaps the old mapping; the
\ block keeps its record, so it keeps its birth: a CUT to a mark taken after it
\ was made keeps it however it moved since. It lists a moved block's old
\ bytes.
\ STORAGE CLASS. CALLER-OWNED: the caller releases each arena NEW makes.
\ TASK-LOCAL: the spare, in the region's ARENA-SPARE-CELL (src/habu/layout.f),
\ which RELEASE-SPARE unmaps when the task's region is released.

require src/lib/error.f
require src/lib/span.f
require src/lib/allocator.f
require src/lib/heap.f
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
\ top before its bump.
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

\ The least span listed: its two cells and a cell it serves.
FREE-SPAN-BYTES CELL + constant LEAST-SPAN

\ The classes listed, by the bytes a span serves past its two cells: CELL's,
\ 3, to 15, as no span reaches LARGEST. A place more holds the open span.
13 constant CLASSES
CLASSES 1+ cells constant HEADS

\ An epoch's record of a place, bumped at the place's first change in it.
STRUCTURE kept DERIVE addr
   FIELD older nullable<kept>
   FIELD born n                    \ the top before its bump
   FIELD place n
   FIELD head nullable<free-span>  \ the place's first span when it was made
   FIELD front nullable<free-span> \ the place's first original still listed
;STRUCTURE

public

STRUCTURE arena OPAQUE DERIVE addr
   FIELD top n
   FIELD newest ^chunk \ the chunk the top is in
   FIELD brim n        \ the position where `newest` ends
   FIELD origin ^u8    \ the address position 0 would have in `newest`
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
   FIELD left n        \ the bytes the open span holds, 0 for none
   FIELD fresh n       \ the floor it was opened or renewed at, else UNKNOWN
   \ The open span's next byte, then each class's first span, if it has one.
   BUFFER spans HEADS
   FIELD listed n \ bit k - OPEN set while place k has a span
   FIELD kept nullable<kept> \ the newest record
   FIELD noted n \ the floor `recorded` and `records` describe, else UNKNOWN
   FIELD recorded n \ bit k - OPEN set while `noted`'s run records place k
   \ SLOT reaches `records` from `recorded`, so it follows that field.
   BUFFER records HEADS \ place k's record while its bit is set
   FIELD allocator ALLOC:allocator
;STRUCTURE

private

EXPORT BOOT:data-base
EXPORT BOOT:page-bytes

\ The running process's page, at least 16 KiB so 4 KiB pages map no more
\ often: PEAK never counts less than the kernel maps.
: GRANULE ( -- n ) page-bytes 16384 max ;
: LARGEST ( -- n ) MEM-64K ;
: ALONE-FROM ( -- n ) GRANULE LARGEST 2 / min ;
ARENA-BYTES constant EMPTY         \ an empty arena's position
0 constant UNKNOWN                 \ a `noted` no floor takes

\ The records laid in chunk bytes.
CAST: >ARENA ( ^u8 -- ^arena )
CAST: >CHUNK ( ^u8 -- ^chunk )
CAST: >LONE ( ^u8 -- ^lone )
CAST: >ACTION ( ^u8 -- ^action )
CAST: >FREE-SPAN ( ^u8 -- ^free-span )
CAST: >HEAD ( ^u8 -- ^nullable<free-span> )
CAST: >KEPT ( ^u8 -- ^kept )
CAST: >RECORD ( ^u8 -- ^nullable<kept> )
CAST: >CURSOR ( ^u8 -- ^^u8 )
CAST: >SPARE ( ^u8 -- ^nullable<chunk> )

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


\ A first chunk is one granule, whatever its record holds.
: UNMAP-FIRST ( ^chunk -- )
   BYTE-VIEW GRANULE MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;


\ The spare cell of the DATA region at `base`.
: REGION-SPARE ( ^u8 -- ^nullable<chunk> )
   ARENA-SPARE-CELL + >SPARE ;


: SPARE ( -- ^nullable<chunk> ) data-base BYTE-VIEW REGION-SPARE ;


: ALONE? ( ^u8 -- bool ) PTR>N LARGEST 1- and 0= ;


\ The address of position `n` in the newest chunk.
: ADDRESS ( ^arena n -- ^u8 )
   swap ARENA-ORIGIN @ + ;


\ The bytes past the top the newest chunk holds.
: ROOM ( ^arena -- n )
   dup ARENA-BRIM @ swap ARENA-TOP @ - ;


\ Makes `c`, whose `base` and `size` are set, the newest chunk.
: NEWEST! ( ^arena ^chunk -- )
   {: a:^ c:^chunk :}
   c a ARENA-NEWEST !
   c CHUNK-BASE @ c CHUNK-SIZE @ + CHUNK-BYTES - a ARENA-BRIM !
   c BYTE-VIEW CHUNK-BYTES + c CHUNK-BASE @ - a ARENA-ORIGIN ! ;


\ n bytes at the top, which has room for them.
: AT-TOP ( ^arena n -- ^u8 )
   over ARENA-TOP @ tuck + rot tuck ARENA-TOP ! swap ADDRESS ;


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


\ The lowest class listed, the place below it, and the one past the highest.
: LOWEST ( -- n ) CELL CLASS ;
: OPEN ( -- n ) LOWEST 1- ;
: PAST ( -- n ) LOWEST CLASSES + ;


\ The class listing a span of `n` bytes, three cells or more.
: SPAN-CLASS ( n -- n ) FREE-SPAN-BYTES - CLASS ;


\ The least class whose every span serves `n` bytes, `n` above 1.
: ASK-CLASS ( n -- n ) 1- CLASS 1+ ;


\ The cell holding place `k`'s first span, `k` from OPEN up to PAST.
: HEAD ( ^arena n -- ^nullable<free-span> )
   OPEN - cells swap ARENA-SPANS swap SPAN:AT >HEAD ;


\ OPEN's head, the open span's next byte.
: CURSOR ( ^arena -- ^^u8 ) ARENA-SPANS span> drop >CURSOR ;


\ Place `k`'s bit in `listed`.
: BIT ( n -- n ) 1 swap OPEN - lshift ;


\ Makes `first` place `k`'s first span, its bit set just when it is one.
: HEAD! ( ^arena n nullable<free-span> -- )
   {: a:^ k:n first :}
   first a k HEAD !
   a ARENA-LISTED @ k BIT invert and
   first NULLABLE:SOME? if k BIT or then
   a ARENA-LISTED ! ;


\ Lists the `n` bytes at `p` when they serve a cell past their two.
: PUSH ( ^arena ^u8 n -- )
   {: a:^ p:^ n:n :}
   n LEAST-SPAN < if exit then
   n SPAN-CLASS {: k:n :}
   p >FREE-SPAN {: s:^free-span :}
   a k HEAD @ s FREE-SPAN-NEXT !
   n s FREE-SPAN-SIZE !
   a k s NULLABLE:SOME HEAD! ;


: TAKE-CHUNK ( ^arena n -- ^chunk ) MAP-IN >CHUNK ;


\ Makes a new newest chunk twice the newest, a granule or more, up to LARGEST,
\ so any bump under ALONE-FROM fits; answers the old one's tail.
: SWITCH ( ^arena -- ^u8 n )
   {: a:^ :}
   a ARENA-NEWEST @ {: old:^chunk :}
   old CHUNK-SIZE @ 2 * LARGEST min {: size:n :}
   a size TAKE-CHUNK {: c:^chunk :}
   a a ARENA-TOP @ ADDRESS a ROOM {: tail:^ left:n :}
   a ARENA-BRIM @ {: end:n :}
   old NULLABLE:SOME c CHUNK-OLDER !
   end c CHUNK-BASE !
   size c CHUNK-SIZE !
   a c NEWEST!
   end a ARENA-TOP !
   tail left ;


\ The cell holding place `k`'s record in `noted`'s run.
: SLOT ( ^arena n -- ^nullable<kept> )
   OPEN 1- - cells swap ARENA-RECORDED BYTE-VIEW + >RECORD ;


\ Makes record `r`, the newest of its place born at or above the floor, its
\ place's record there; `noted` must already be the floor.
: NOTE-KEPT ( ^arena ^kept -- )
   {: a:^ r:^kept :}
   r KEPT-PLACE @ {: k:n :}
   r NULLABLE:SOME a k SLOT !
   a ARENA-RECORDED @ k BIT or a ARENA-RECORDED ! ;


\ Notes the floor's newest run and each place's newest record in it, whose
\ originals include every older one's still listed.
: NOTE-RUN ( ^arena -- )
   {: a:^ :}
   a ARENA-FLOOR @ a ARENA-NOTED !  0 a ARENA-RECORDED !
   a ARENA-KEPT @ begin MATCH nullable
      none OF exit ENDOF
      some OF {: r:^ :}
         r KEPT-BORN @ a ARENA-FLOOR @ < if exit then
         a ARENA-RECORDED @ r KEPT-PLACE @ BIT and 0= if a r NOTE-KEPT then
         r KEPT-OLDER @ ENDOF
   ;MATCH again ;


\ RECORDED after noting the floor.
: NOTE-RECORDED ( ^arena n -- nullable<kept> )
   over NOTE-RUN
   over ARENA-RECORDED @ over BIT and 0= if 2drop NULLABLE:NONE exit then
   SLOT @ ;


\ The newest record of place `k` in the newest run, else none. Where `noted` is
\ the floor, NOTE-RECORDED's test is written out so that path calls nothing.
: RECORDED ( ^arena n -- nullable<kept> )
   over dup ARENA-NOTED @ swap ARENA-FLOOR @ = if
      over ARENA-RECORDED @ over BIT and 0= if 2drop NULLABLE:NONE exit then
      SLOT @ exit
   then
   NOTE-RECORDED ;


\ Whether a change of place `k` must first record it.
: FRESH? ( ^arena n -- bool )
   over dup ARENA-NOTED @ swap ARENA-FLOOR @ <> if over NOTE-RUN then
   over ARENA-FLOOR @ EMPTY = if 2drop false exit then
   BIT swap ARENA-RECORDED @ and 0= ;


\ Bumps the record of place `k`'s first span at the top, which has room.
: NEW-KEPT ( ^arena n -- )
   {: a:^ k:n :}
   a ARENA-TOP @ {: at:n :}
   a KEPT-BYTES AT-TOP >KEPT {: r:^kept :}
   a k HEAD @ {: first :}
   first r KEPT-HEAD !
   first r KEPT-FRONT !
   k r KEPT-PLACE !
   at r KEPT-BORN !
   a ARENA-KEPT @ r KEPT-OLDER !
   r NULLABLE:SOME a ARENA-KEPT !
   a r NOTE-KEPT ;


\ Records place `k`'s first span before the place first changes in a fresh
\ epoch; a throw changes nothing.
: KEEP ( ^arena n -- )
   {: a:^ k:n :}
   a k FRESH? 0= if exit then
   a ROOM KEPT-BYTES < if a SWITCH 2drop then
   a k NEW-KEPT ;


: ADD-SPAN ( ^arena ^u8 n -- )
   {: a:^ p:^ n:n :}
   n LEAST-SPAN < if exit then
   a n SPAN-CLASS KEEP
   a p n PUSH ;


\ The bytes span `s`, first in class `k`, keeps before those it serves: its
\ two cells for an original, as it is above EMPTY while `k` has no record.
: SKIP ( ^arena n ^free-span -- n )
   {: a:^ k:n s:^ :}
   a ARENA-FLOOR @ EMPTY = if 0 exit then
   a k RECORDED MATCH nullable
      none OF FREE-SPAN-BYTES ENDOF
      some OF
         KEPT-FRONT @ s NULLABLE:SOME = if FREE-SPAN-BYTES else 0 then
      ENDOF
   ;MATCH ;


\ Takes an original off its record's front as it leaves its class.
: LEND ( ^arena n ^free-span -- )
   {: a:^ k:n s:^ :}
   a k RECORDED MATCH nullable
      none OF ENDOF
      some OF s FREE-SPAN-NEXT @ swap KEPT-FRONT ! ENDOF
   ;MATCH ;


\ The bits of the classes listed from class `k` up.
: LISTED-FROM ( ^arena n -- n )
   BIT negate swap ARENA-LISTED @ and ;


\ Class `k`'s first span when it serves `n` bytes past two cells.
: FITS ( ^arena n n -- nullable<free-span> )
   {: a:^ k:n n:n :}
   a k HEAD @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: s:^ :}
         s FREE-SPAN-SIZE @ FREE-SPAN-BYTES - n >=
         if s NULLABLE:SOME else NULLABLE:NONE then
      ENDOF
   ;MATCH ;


\ The lowest class from ASK-CLASS's of `n` up that lists a span, and its
\ first span, else none.
: LISTING ( ^arena n -- n nullable<free-span> )
   {: a:^ n:n :}
   a n ASK-CLASS LISTED-FROM {: bits:n :}
   bits 0= if PAST NULLABLE:NONE exit then
   bits trailing-zeros OPEN + {: k:n :}
   k a k HEAD @ ;


\ `n` bytes from the open span's start, zeroed; the open span holds them. One
\ it empties stays OPEN's head, its bit set, until CLOSE.
: IN-OPEN ( ^arena n -- ^u8 )
   over ARENA-LEFT over negate swap +!
   swap CURSOR dup @ rot tuck +
   rot over swap !
   over - swap
   over swap 0 -rot SPAN:MAKE SPAN:FILL ;


\ Makes the stale open span an original and fresh; under two cells it is
\ dropped.
: RENEW ( ^arena -- )
   {: a:^ :}
   a ARENA-LEFT @ {: left:n :}
   left FREE-SPAN-BYTES < if
      0 a ARENA-LEFT !  a ARENA-FLOOR @ a ARENA-FRESH !  exit
   then
   a CURSOR @ >FREE-SPAN {: s:^free-span :}
   NULLABLE:NONE s FREE-SPAN-NEXT !
   left s FREE-SPAN-SIZE !
   a OPEN KEEP
   a ARENA-FLOOR @ a ARENA-FRESH !
   s BYTE-VIEW FREE-SPAN-BYTES + a CURSOR !
   left FREE-SPAN-BYTES - a ARENA-LEFT ! ;


\ Renews a stale open span, records the class its rest goes on and opens
\ none, answering the rest; a throw leaves the rest open.
: CLOSE ( ^arena -- ^u8 n )
   {: a:^ :}
   a ARENA-FRESH @ a ARENA-FLOOR @ <> if a RENEW then
   a ARENA-LEFT @ {: left:n :}
   left LEAST-SPAN >= if a left SPAN-CLASS KEEP then
   a CURSOR @ left
   0 a ARENA-LEFT !  a OPEN NULLABLE:NONE HEAD! ;
: SHUT ( ^arena -- ) dup CLOSE PUSH ;


\ Opens span `s`, first in class `k`, past the bytes it keeps; none is open
\ and KEEP has run for `k`.
: OPEN-SPAN ( ^arena n ^free-span -- )
   {: a:^ k:n s:^ :}
   a k s SKIP {: skip:n :}
   a OPEN KEEP
   skip 0<> if a k s LEND then
   a k s FREE-SPAN-NEXT @ HEAD!
   a OPEN s BYTE-VIEW skip + >FREE-SPAN NULLABLE:SOME HEAD!
   s FREE-SPAN-SIZE @ skip - a ARENA-LEFT !
   a ARENA-FLOOR @ a ARENA-FRESH ! ;


\ Puts back the lists and the open span the arena had at `mark`; an open span
\ put back holds the bytes its renewal wrote.
: RESTORE ( ^arena n -- )
   {: a:^ mark:n :}
   mark EMPTY = if
      UNKNOWN a ARENA-NOTED !
      NULLABLE:NONE a ARENA-KEPT !
      0 a ARENA-SPANS SPAN:FILL \ a head of 0 is none
      0 a ARENA-LISTED !  0 a ARENA-LEFT ! exit
   then
   begin a ARENA-KEPT @ MATCH nullable
      none OF true ENDOF
      some OF {: r:^ :}
         r KEPT-BORN @ mark < if true else
            a r KEPT-PLACE @ r KEPT-HEAD @ HEAD!
            r KEPT-PLACE @ OPEN = if
               r KEPT-HEAD @ MATCH nullable
                  none OF 0 ENDOF
                  some OF FREE-SPAN-SIZE @ ENDOF
               ;MATCH a ARENA-LEFT !
            then
            r KEPT-OLDER @ a ARENA-KEPT !  UNKNOWN a ARENA-NOTED !
            false
         then
      ENDOF
   ;MATCH until ;

public

\ Answers the position; until the next MARK or CUT, a block shrunk in place
\ leaves the top at or above it.
: MARK ( ^arena -- n )
   {: a:^ :}
   a ARENA-TOP @ dup a ARENA-FLOOR ! ;


: PEAK ( ^arena -- n ) ARENA-PEAK @ ;


\ 0 lifts the limit; one below what is mapped stops only further mappings.
: LIMIT! ( ^arena n -- ) swap ARENA-LIMIT ! ;

private


\ Lists the old newest chunk's tail after the switch, so a record it makes
\ goes in the new one.
: GROW ( ^arena -- )
   {: a:^ :}
   a a SWITCH ADD-SPAN ;


\ Maps `bytes`, ALONE-FROM or more and a cell multiple, alone, then bumps its
\ record in the room the caller left, so a failed map leaves no record.
: ALONE ( ^arena n -- ^u8 )
   {: a:^ bytes:n :}
   bytes WHOLE-GRANULES {: size:n :}
   a size MAP-IN {: p:^ :}
   a ARENA-TOP @ {: at:n :}
   a LONE-BYTES AT-TOP >LONE {: r:^lone :}
   a ARENA-ALONE @ r LONE-OLDER !
   at r LONE-BASE !
   p r LONE-BLOCK !
   size r LONE-SIZE !
   r NULLABLE:SOME a ARENA-ALONE !
   p ;


\ `bytes`, a positive cell multiple, at the top or alone.
: TOP-BUMP ( ^arena n -- ^u8 )
   {: a:^ bytes:n :}
   a ROOM bytes < if
      bytes ALONE-FROM <  a ROOM LONE-BYTES <  or if a GROW then
      bytes ALONE-FROM >=  a ROOM bytes <  or if a bytes ALONE exit then
   then
   a bytes AT-TOP ;


\ Whether no class from ASK-CLASS's of `n` up lists a span: the highest
\ place listed is below it.
: SPANLESS? ( ^arena n -- bool )
   1- leading-zeros  swap ARENA-LISTED @ OPEN lshift leading-zeros  <= ;


\ `bytes`, a positive cell multiple, as the header's rule places them, when
\ BUMP does not: an open span holding them is stale.
: PLACE ( ^arena n -- ^u8 )
   {: a:^ bytes:n :}
   a ARENA-LEFT @ bytes >= if
      a RENEW
      a ARENA-LEFT @ bytes >= if a bytes IN-OPEN exit then
   then
   a bytes LISTING MATCH nullable
      none OF drop ENDOF
      some OF {: k:n s:^ :}
         a k KEEP  a SHUT  a k s OPEN-SPAN  a bytes IN-OPEN exit
      ENDOF
   ;MATCH
   a ROOM bytes >= if a bytes AT-TOP exit then
   bytes CLASS {: own:n :}
   own PAST < if
      a own bytes FITS MATCH nullable
         none OF ENDOF
         some OF {: s:^ :}
            a own KEEP  a CLOSE {: p:^ left:n :}
            a own s OPEN-SPAN  a p left PUSH  a bytes IN-OPEN exit
         ENDOF
      ;MATCH
   then
   a bytes TOP-BUMP ;


\ `bytes`, a positive cell multiple. IN-OPEN is written out, a cell at a
\ time: a call, fill-bytes's included, would give BUMP a frame.
: BUMP ( ^arena n -- ^u8 )
   over ARENA-LEFT @ 2dup <= if -rot
      over dup ARENA-FRESH @ swap ARENA-FLOOR @ = if
         rot over - rot tuck ARENA-LEFT ! swap
         swap CURSOR dup @ rot tuck +
         rot over swap !
         swap over swap - tuck
         begin 2dup > while 0 over CELL-VIEW ! CELL + repeat 2drop exit
      then
      rot drop
   else
      drop  2dup SPANLESS? if  over ROOM over >= if AT-TOP exit then  then
   then
   PLACE ;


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
   a older NEWEST!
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


\ The first chunk's base, 0, is below every mark, so it stays. The floor
\ becomes `mark` last, after the actions; the open span put back is stale.
: CHOP ( ^arena n -- )
   {: a:^ mark:n :}
   a mark RESTORE
   UNKNOWN a ARENA-FRESH !
   a mark DROP-ALONE
   a ARENA-TOP @
   begin a mark OLDER-SINCE MATCH nullable
      none OF true ENDOF
      some OF nip a swap DROP-NEWEST false ENDOF
   ;MATCH until
   mark - {: dirty:n :}
   0 a mark ADDRESS dirty SPAN:MAKE SPAN:FILL
   mark a ARENA-TOP !
   mark a ARENA-FLOOR ! ;


\ Unmaps every block alone and every chunk after the first.
: DROP-LATER ( ^arena -- )
   {: a:^ :}
   a EMPTY DROP-ALONE
   begin a 0 OLDER-SINCE MATCH nullable
      none OF true ENDOF
      some OF a swap DROP-NEWEST drop false ENDOF
   ;MATCH until ;


\ Once the chain grew, the top lies past the first chunk: all of it is zeroed.
: GIVE-BACK ( ^arena -- )
   {: a:^ :}
   a DROP-LATER
   a ARENA-NEWEST @ {: c:^ :}
   SPARE {: at:^ :}
   at @ NULLABLE:SOME? if c UNMAP-FIRST exit then
   a ARENA-TOP @ a ARENA-BRIM @ min CHUNK-BYTES + {: used:n :}
   0 c BYTE-VIEW used SPAN:MAKE SPAN:FILL
   c NULLABLE:SOME at ! ;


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


\ The class the old bytes go on is recorded before the move: a throw leaves
\ the block whole and takes no copy.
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
   oe LEAST-SPAN >= if a oe SPAN-CLASS KEEP then
   a oe more + BUMP {: moved:^ :}
   block moved old BYTE-COPY
   a block oe PUSH
   moved ;

: SELF-FREE ( ^u8 ^u8 -- )
   {: st:^ block:^ :}
   block ALONE? 0= if exit then
   st >ARENA {: a:^ :}
   a block RECORD-OF {: r:^ :}
   a r UNLINK-LONE
   a r UNMAP-LONE ;

\ The task's spare, taken, else a new mapping: a zeroed granule either way.
: FIRST-CHUNK ( -- ^chunk )
   SPARE {: at:^ :}
   at @  NULLABLE:NONE at !
   MATCH nullable
      none OF GRANULE MAP-CHUNK ENDOF
      some OF ENDOF
   ;MATCH ;


\ Unmaps the spare of the DATA region at `base`, which runs no arena.
: RELEASE-SPARE ( ^u8 -- )
   REGION-SPARE {: at:^ :}
   at @  NULLABLE:NONE at !
   MATCH nullable
      none OF ENDOF
      some OF UNMAP-FIRST ENDOF
   ;MATCH ;


\ An empty arena whose record follows a zeroed first chunk's; `mapped` and
\ `peak` stay 0.
: START ( -- ^arena )
   FIRST-CHUNK {: c:^chunk :}
   GRANULE c CHUNK-SIZE !
   c BYTE-VIEW CHUNK-BYTES + >ARENA {: a:^arena :}
   a c NEWEST!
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


private
\ A heap block's accounted extent precedes its aligned payload. Unlike the
\ bump allocator, these blocks actually release small allocations. Account
\ both blocks while resizing; the limit is still the arena's existing one.
16 constant HEAP-HEADER
: CHARGED-ALLOC ( ^u8 n -- ^u8 ) {: st:^ len:n :}
   st >ARENA {: a:^ :}
   len MEM-MAX-N HEAP-HEADER - > if E-LIMIT throw then
   len HEAP-HEADER + {: total:n :}
   a total CHECK-LIMIT
   HEAP:ALLOCATOR total ALLOC:BYTES drop {: block:^ :}
   total block CELL-VIEW ! a total ADD-MAPPED block HEAP-HEADER + ;
: CHARGED-FREE ( ^u8 ^u8 -- ) {: st:^ p:^ :}
   p HEAP-HEADER - {: block:^ :} block CELL-VIEW @ {: total:n :}
   HEAP:ALLOCATOR block ALLOC:FREE st >ARENA total negate ADD-MAPPED ;
: CHARGED-RESIZE ( ^u8 ^u8 n n -- ^u8 ) {: st:^ p:^ old:n new:n :}
   st new CHARGED-ALLOC {: moved:^ :}
   p moved old new min BYTE-COPY st p CHARGED-FREE moved ;
public
\ Initialise the caller's allocator record over the system heap, counting
\ its live requested bytes (including its header) in this arena's LIMIT and
\ PEAK. The caller must delete all blocks before ending or resetting the
\ arena; no bump records accumulate. This is the same reading limit, not a
\ separate allowance.
: ACCOUNTED-HEAP ( ^arena ^ALLOC:allocator -- ) {: a:^ al:^ :}
   a BYTE-VIEW [: CHARGED-ALLOC ;] [: CHARGED-RESIZE ;] [: CHARGED-FREE ;] al ALLOC:INIT ;



\ Answers `len`, 0 or more, as asked; the bytes are rounded up to a cell, and
\ no bytes get a block of their own.
: ALLOC ( ^arena n -- ^u8 n )
   {: a:^ len:n :}
   a len 1 max EXTENT BUMP len ;


\ The bytes copied into the arena. An empty string allocates nothing and answers a
\ static empty string, never s, which may be lent for one call (`&str`) and die with it.
: COPY ( str ^arena -- str )
   {: s:str a:^ :}
   s STR:LEN 0= if s" " exit then
   a s STR:LEN ALLOC SPAN:MAKE {: d :}
   s d SPAN:COPY
   d SPAN:$ ;


\ The allocation and its action share one bump, so a chunk the OS cannot map
\ leaves neither. The action runs on this address; it is never resized or freed.
: ALLOC-DISPOSE ( ^arena n [ ^u8 -- ] -- ^u8 n )
   {: a:^ len:n run :}
   len EXTENT {: bytes:n :}
   a ARENA-TOP @ {: at:n :}
   a bytes ACTION-BYTES + TOP-BUMP {: p:^ :}
   p bytes + >ACTION {: act:^ :}
   p act ACTION-ALLOC !
   at act ACTION-BORN !
   run act ACTION-RUN !
   a ARENA-ACTIONS @ act ACTION-NEXT !
   act NULLABLE:SOME a ARENA-ACTIONS !
   p len ;


\ A block grown across `mark` loses its bytes above it; the first code an
\ action threw is rethrown once all have run. Children stay; RESET ends them.
: CUT ( ^arena n -- )
   {: a:^ mark:n :}
   a ARENA-ACTIONS @ MATCH nullable
      none OF true ENDOF  some OF ACTION-BORN @ mark < ENDOF ;MATCH
   a ARENA-KEPT @ MATCH nullable
      none OF true ENDOF  some OF KEPT-BORN @ mark < ENDOF ;MATCH and
   a ARENA-ALONE @ MATCH nullable
      none OF true ENDOF  some OF LONE-BASE @ mark < ENDOF ;MATCH and
   a ARENA-NEWEST @ CHUNK-BASE @ mark < and
   mark EMPTY <>  a ARENA-LISTED @ 0=  or and if
      0 a mark ADDRESS a ARENA-TOP @ mark - SPAN:MAKE SPAN:FILL
      mark a ARENA-TOP !  mark a ARENA-FLOOR ! exit
   then
   a mark false true SETTLE ;
: RESET ( ^arena -- ) EMPTY true true SETTLE ;
: RELEASE ( ^arena -- )
   dup NULL-PTR = if drop exit then EMPTY true false SETTLE ;


: WITH ( R [ R &^arena -- S ] -- S )
   {: body :}
   NEW {: a:^ :}
   a body [: WITH-BODY ;] [: a RELEASE ;] finally ;

;package
