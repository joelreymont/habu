\ arena-test.f - package ARENA through its public words, in one loaded program.
\ The cases catch an arena that: hands out bytes not zeroed, not cell-aligned,
\ overlapping or apart within a chunk; moves or clobbers earlier bytes past a
\ chunk; serves a request larger than a chunk wrongly; skips an action, runs
\ one twice, out of order or on another allocation; leaves bytes behind a
\ RESET; leaks a child, releases one twice, loses a middle sibling or runs its
\ own actions before its children's; leaks under WITH when the body throws;
\ lets a throwing action stop the rest or loses its code; changes when the
\ OS cannot map a chunk; fails on NULL-PTR; cannot be held in a run-time
\ record's field; runs an action twice when a release halted in it resumes;
\ moves a top block it could grow in place, gives back an older block's bytes
\ when it shrinks, or loses a block's bytes or leaves stale ones in it when
\ its allocator resizes it; copies a span's bytes wrongly or outside it,
\ answers an empty string's own address as its copy, or allocates for an
\ empty one; or whose CUT leaves bytes or the position above
\ its mark, runs an action twice or one from before the mark, moves the
\ position off a mark a block shrunk in place under, skips an action
\ registered after that shrink, keeps an action, a moved block's old bytes or
\ a chunk made at its mark and nothing else or, at a CUT to the start, a span
\ listed before it, or ends a child or its bytes, or whose RESET keeps one;
\ or whose PEAK leaves out a child's bytes, keeps a released
\ child's or falls at a CUT; or that starts a chunk before the first is full
\ to its last cell, sizes a chunk off the ladder of twice the newest up to
\ LARGEST, maps a request of ALONE-FROM or more that fits neither the newest
\ chunk nor a span other than alone in the whole granules it needs, bumps
\ other than its record for it or stops filling the newest chunk after it, or
\ bumps one in the chunk grown for its record when the newest chunk has no room
\ for that record, grows the chain by more than that chunk or bumps the record
\ outside it, keeps mapped a chunk a CUT ends, or moves a top block
\ before its chunk is full or loses its bytes when it moves;
\ or that leaves mapped a chunk or block alone its RELEASE, a parent's RELEASE
\ or a CUT gives back or a task's spare once the task is joined, maps a first
\ chunk while the task holds a spare, keeps a second, hands out a spare's bytes
\ not zeroed, or unmaps a block alone born below a CUT's mark, moved
\ since or not; or that moves a block alone its mapping has room to grow in,
\ leaves mapped one it moved or freed, or unmaps a freed one again; or that
\ bumps the top while a chunk's tail or a moved block's old bytes, in any chunk,
\ a MARK above them or not, are listed in a class whose every span holds a
\ request, or maps more while the first span of the request's own class holds
\ it, serves only one of two spans, serves from a span a CUT ended, takes a
\ request the open span holds elsewhere, lists the open span's rest under three
\ cells or other than first in its class when another opens, takes the span
\ behind a first span too small, hands a span's bytes out not zeroed, leaves
\ them written past a CUT to a mark taken before them or runs an action
\ registered while one is listed at a CUT to a MARK taken after it, or whose
\ CUT leaves unlisted a span listed at its mark, one a request after the mark
\ took included, puts back other than as at its mark the open span a request
\ after the mark renewed, hands out a span it lists again not zeroed, or lists
\ again at a CUT to the second of two MARKs a span a request between them took,
\ serves only the first of two spans listed at a MARK after it, lists a class
\ at a CUT to the first of two MARKs other than as at that MARK, or keeps
\ listed at a CUT a rest a take after its mark listed, or whose CUT's action
\ takes other than in the arena's epoch, past an original's two cells and
\ recording its places at the top: at a later MARK after a CUT to it, or after
\ an action that CUTs to a later MARK and back; or whose CUT leaves the epoch
\ at a later MARK its action CUT to; or whose CUT to a MARK a RESET brought
\ the position back to keeps listed the old bytes of a block moved after it;
\ or that lists a place other than as at a later MARK when a CUT's or a RESET's
\ action takes from a span and CUTs to it, or runs other than once, at that
\ CUT, an action registered in a CUT's action that then CUTs to a later MARK,
\ or puts back with its two cells overwritten a span a later MARK's record
\ lists, taken by a CUT's action that then CUTs to that MARK; or whose child
\ takes bytes of its parent or
\ maps more than its first chunk while its blocks fit in it; or that maps past
\ its limit or its parent's, or is unusable after; or that takes from the open
\ span, or closes it with bytes left, when its limit stops a request or a
\ resize; or whose parent maps more for children it opens and releases one at
\ a time than one first chunk; or
\ that maps a chunk or a block alone off a multiple of LARGEST; or that, in
\ random op lists checked against MODEL,
\ changes a live block's bytes, a child's included across its parent's CUT,
\ hands out or grows one with bytes not zeroed, not cell-aligned or shared with
\ another live block, leaves a moved block's old bytes unlisted, moves the
\ position by other than the records of the places a step changes while the
\ old bytes of a move, listed or listed again by a CUT, serve twice the
\ request's bytes past their two cells, runs an action twice, before the CUT,
\ RESET or RELEASE that ends it or out of order, lets NEW-IN move its parent's
\ position, or whose PEAK falls, stays below the bytes its blocks hold or
\ passes the most the chunk rule lets its pieces and open arenas map.
\ MODEL stamps each block, old copy, action, child and mark it makes with a
\ clock, so a CUT to a mark drops from the model what the mark's arena gained
\ after the mark's stamp; a RESET or RELEASE drops all of it and its children.
\ It knows a chain block's old bytes of three cells or more listed from its
\ move until a request takes any of them; a CUT knows again what was known at
\ its mark's stamp, and a RESET or RELEASE forgets all. It marks before a
\ request it knows a span for, so the open span is stale and every span is
\ listed before the epoch and lent past its two cells: a known span serving
\ twice the request's bytes is in a class whose every span holds it, and the
\ position moves only by the records of the places the step changes, at least
\ KEPT-RECORD and under STEP-KEPT + 1 times it when a chunk is grown for one.
\ It counts the records a step that may change the places can make,
\ STEP-KEPT, but no more than CLASSES in an epoch, as a piece.
\ An arena maps at most twice its pieces' stuck bytes + pieces × (RECORD + 2 ×
\ ALONE-RECORD + LISTED) + LARGEST + RECORD + HEAD: a span lent keeps LISTED
\ bytes before the piece it serves; a block alone of b bytes maps at
\ most 2b, a granule being at most twice ALONE-FROM, and bumps an
\ ALONE-RECORD; each chain chunk past the first holds a RECORD and starts
\ with a live piece's bump b or a record, and the chunk before leaves a tail
\ under b; the newest chunk is at most LARGEST; each position below the top
\ but a record's or a tail's is in a piece.
\ CHECK-PEAK's BOUND is the most, over the steps, of that sum over the open
\ arenas.

require src/lib/test/assert.f
require src/lib/span.f
require src/lib/allocator.f
require src/lib/arena.f
require src/lib/memory.f
require src/lib/os-memory.f
require src/lib/task.f
require src/lib/adt/result.f                 \ a halted task's join answer is MATCHed
require src/lib/test/wait.f
require src/lib/property.f
require src/lib/fmt.f
require src/lib/test/mapped.f
require src/lib/reason.f

package ARENA-TEST

variable BAD                       \ failed checks inside a loop
variable ORDER                     \ the ids actions saw in run order, a digit each

\ A granule, the host's page but 16 KiB at least: a first chunk's bytes.
: FIRST ( -- n ) OS-MEMORY:PAGE-SIZE 16384 max ;
: LARGEST ( -- n ) 65536 ;
: SECOND-CHUNK ( -- n ) FIRST 2 * LARGEST min ;
: ALONE-FROM ( -- n ) FIRST LARGEST 2 / min ;
3 cells constant RECORD            \ a chunk's record
4 cells constant ALONE-RECORD      \ the record a block alone bumps
2 cells constant LISTED            \ the cells that list a free span
5 cells constant KEPT-RECORD       \ a place's first change in an epoch bumps it
LISTED CELL + constant LEAST-SPAN  \ the least listed: serving a cell past them
: BIG ( -- n ) FIRST 5 * ;         \ a request past the first chunk
: BIGGER ( -- n ) FIRST 10 * ;     \ a request past the first chunk and BIG

: CHECK ( bool -- ) 0= if 1 BAD +! then ;
: ALIGNED? ( ^u8 -- bool ) PTR>N CELL mod 0= ;

: FILL-FF ( str -- ) {: s:str :}
   s STR:DATA s STR:LEN SPAN:MAKE $FF swap SPAN:FILL ;


: ZEROED? ( str -- bool )
   {: p:str :}
   true p STR:LEN 0 ?do p STR:DATA i + c@ 0<> if drop false then loop ;


: ALL-FF? ( str -- bool )
   {: p:str :}
   true p STR:LEN 0 ?do p STR:DATA i + c@ $FF <> if drop false then loop ;


: NOTE ( ^u8 -- ) c@ ORDER @ 10 * + ORDER ! ;

: TAGGED ( ^ARENA:arena u8 -- )
   {: a:^ id:u8 :}
   a 8 [: NOTE ;] ARENA:ALLOC-DISPOSE drop id swap c! ;


: NEXT-ALLOC ( ^ARENA:arena n ^u8 -- n ^u8 )
   {: a:^ jumps:n prev:^ :}
   a 1000 ARENA:ALLOC {: q:^ qn:n :}
   q qn >str ZEROED? CHECK
   q ALIGNED? CHECK
   q qn >str FILL-FF
   q prev - 1000 = if jumps else jumps 1+ then q ;


\ 1. Allocations are zeroed, aligned, distinct and adjacent within a chunk:
\ 1000-byte blocks, more than the first three chunks hold, fill them and start
\ a fourth, each when the newest is full.
: MANY ( -- )
   s" many" T-LABEL
   0 BAD !
   ARENA:NEW {: a:^ :}
   a 5 ARENA:ALLOC {: first:^ fn:n :}
   fn 5 T=
   first fn >str ZEROED? TTRUE
   first ALIGNED? TTRUE
   5 0 do i 1+ >U8 first i + c! loop
   a 1000 ARENA:ALLOC {: prev:^ pn:n :}
   prev first - 8 T=
   prev pn >str FILL-FF
   FIRST SECOND-CHUNK + LARGEST + 1000 / 6 + {: n:n :}
   0 prev n 0 do a -rot NEXT-ALLOC loop drop
   3 T=
   BAD @ 0 T=
   first c@ 1 T=  first 4 + c@ 5 T=
   a ARENA:RELEASE ;


\ 2. RESET keeps the handle and zeroes what was written.
: RESET-ZEROES ( -- )
   s" reset-zeroes" T-LABEL
   ARENA:NEW {: a:^ :}
   a 64 ARENA:ALLOC {: p:^ pn:n :}
   p pn >str FILL-FF
   a BIGGER ARENA:ALLOC >str FILL-FF
   a ARENA:RESET
   a 64 ARENA:ALLOC {: q:^ qn:n :}
   q p = TTRUE
   q qn >str ZEROED? TTRUE
   a ARENA:RELEASE ;


\ 3. WITH releases on return and when the body throws.
: WITH-RELEASES ( -- )
   s" with" T-LABEL
   0 ORDER !
   [: 6 TAGGED 42 ;] ARENA:WITH 42 T=
   ORDER @ 6 T=
   0 ORDER !
   [: [: 7 TAGGED E-DIV-ZERO throw ;] ARENA:WITH ;] E-DIV-ZERO TTHROWSQ
   ORDER @ 7 T= ;


: THROW-SIZE ( ^u8 -- ) drop E-MEM-SIZE throw ;
: THROW-DIV ( ^u8 -- ) drop E-DIV-ZERO throw ;

\ 4. A throwing action stops none of the others; RESET rethrows the first code.
: ACTION-THROWS ( -- )
   s" action-throws" T-LABEL
   0 ORDER !
   ARENA:NEW {: a:^ :}
   a 1 TAGGED
   a 8 [: THROW-SIZE ;] ARENA:ALLOC-DISPOSE 2drop
   a 3 TAGGED
   a 8 [: THROW-DIV ;] ARENA:ALLOC-DISPOSE 2drop
   [: a ARENA:RESET ;] E-DIV-ZERO TTHROWSQ
   ORDER @ 31 T=
   a ARENA:RELEASE
   ORDER @ 31 T= ;


: THROW-STATED ( ^u8 -- ) drop s" the action failed" E-MEM-SIZE REASON:THROW ;

\ 4b. An action's stated text reaches the catch of RELEASE, from a child arena
\ and past the action after it.
: ACTION-TEXT ( -- )
   s" action-text" T-LABEL
   0 ORDER !
   ARENA:NEW {: a:^ :}
   a ARENA:NEW-IN {: kid:^ :}
   kid 1 TAGGED
   kid 8 [: THROW-STATED ;] ARENA:ALLOC-DISPOSE 2drop
   [: a ARENA:RELEASE ;] E-MEM-SIZE TTHROWSQ
   E-MEM-SIZE REASON:TEXT$ s" the action failed" T$=
   ORDER @ 1 T= ;


\ 5. A chunk the OS cannot map and RELEASE of NULL-PTR.
: EDGES ( -- )
   s" edges" T-LABEL
   NULL-PTR ARENA:RELEASE
   ARENA:NEW {: a:^ :}
   a 8 ARENA:ALLOC drop {: p:^ :}
   [: a MEM-MAX-N 2 / ARENA:ALLOC 2drop ;] E-MEM-MAP TTHROWSQ
   a 8 ARENA:ALLOC drop p - 8 T=
   a ARENA:RELEASE ;


\ A request for no bytes gets a block, in an arena with no span open.
: EMPTY-ALLOC ( -- )
   s" empty alloc" T-LABEL
   ARENA:NEW {: a:^ :}
   a 0 ARENA:ALLOC 0 T=  NULL-PTR = TFALSE
   a ARENA:RELEASE ;


\ 6. A run-time record holds an arena in a field, and an action typed for a
\ record runs through a private cast to `[ ^u8 -- ]`.
STRUCTURE root DERIVE addr FIELD store ^ARENA:arena FIELD id n ;STRUCTURE
STRUCTURE item DERIVE addr FIELD id n ;STRUCTURE
HEAP ROOTS root

private

CAST: >ITEM ( ^u8 -- ^item )
CAST: ERASE-ITEM ( [ ^item -- ] -- [ ^u8 -- ] )

: ITEM-NOTE ( ^item -- ) ITEM-ID @ ORDER @ 10 * + ORDER ! ;

public

: HELD ( -- )
   s" held" T-LABEL
   0 ORDER !
   ROOTS-NEW {: r:^ :}
   r ROOT-STORE @ ARENA:RELEASE
   ARENA:NEW r ROOT-STORE !
   r ROOT-STORE @ ITEM-BYTES [: ITEM-NOTE ;] ERASE-ITEM ARENA:ALLOC-DISPOSE drop
   >ITEM 9 swap ITEM-ID !
   r ROOT-STORE @ 100 ARENA:ALLOC >str FILL-FF
   r ROOT-STORE @ BIGGER ARENA:ALLOC >str FILL-FF
   r ROOT-STORE @ ARENA:RELEASE
   ORDER @ 9 T=
   ARENA:NEW r ROOT-STORE !
   r ROOT-STORE @ 200 ARENA:ALLOC >str ZEROED? TTRUE
   r ROOT-STORE @ ARENA:RELEASE
   ORDER @ 9 T=
   r ROOTS-RELEASE ;


private


\ 7. A RESET halted inside an action leaves that action out of the RELEASE
\ after it: the halt unwinds past every catch.
variable HALT-READY
variable HALT-SEEN                 \ the halting action has run once
TYPED-VARIABLE HALT-ARENA ^ARENA:arena
TASK:MIN-STACK TASK:TASK HALT-TASK

: HALT-NOTE ( ^u8 -- )
   NOTE
   HALT-SEEN @ 0<> if exit then
   1 HALT-SEEN !
   1 HALT-READY atomic!
   begin TASK:PAUSE again ;

: HALT-WORK ( -- ) HALT-ARENA @ ARENA:RESET ;


: HALTED ( -- )
   s" halted" T-LABEL
   0 ORDER !  0 HALT-SEEN !  0 HALT-READY atomic!
   ARENA:NEW {: a:^ :}
   a 1 TAGGED a 2 TAGGED
   a 8 [: HALT-NOTE ;] ARENA:ALLOC-DISPOSE drop 3 swap c!
   a HALT-ARENA !
   ['] HALT-WORK HALT-TASK TASK:ACTIVATE
   HALT-READY 1 HALT-TASK TEST-WAIT:FOR-CELL
   HALT-TASK TASK:HALT
   HALT-TASK TASK:JOIN
   MATCH result
      ok OF drop false TTRUE ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   a ARENA:RELEASE
   ORDER @ 321 T= ;


\ The newest block grows in place; an older one moves.
: RESIZE-MOVES ( ^ALLOC:allocator -- ^u8 )
   {: al:^ :}
   al 16 ALLOC:BYTES drop {: block:^ :}
   block 16 >str FILL-FF
   al block 16 40 ALLOC:RESIZE 40 T= {: grown:^ :}
   grown block = TTRUE
   al 16 ALLOC:BYTES drop {: mid:^ :}
   al grown 40 64 ALLOC:RESIZE 64 T= {: moved:^ :}
   moved grown <> TTRUE  moved 15 + c@ $FF T=
   moved 16 + 48 >str ZEROED? TTRUE
   al mid 16 8 ALLOC:RESIZE 8 T= mid = TTRUE
   moved ;


\ A shrunk newest block regrows in place past its old extent and reads zeros
\ there; a growth past the newest chunk moves and keeps its bytes.
: RESIZE-REGROWS ( ^ALLOC:allocator ^u8 -- )
   {: al:^ block:^ :}
   block 64 >str FILL-FF
   al block 64 20 ALLOC:RESIZE 20 T= block = TTRUE
   al block 20 128 ALLOC:RESIZE 128 T= block = TTRUE
   block 19 + c@ $FF T=  block 20 + 108 >str ZEROED? TTRUE
   al block 128 BIG ALLOC:RESIZE BIG T= {: far:^ :}
   far block <> TTRUE
   far c@ $FF T=  far 19 + c@ $FF T=
   far 20 + BIG 20 - >str ZEROED? TTRUE ;


\ 8. ALLOC:RESIZE through an arena's allocator: in place, by a move, after a
\ shrink and past a chunk.
: RESIZES ( -- )
   s" resize" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al al RESIZE-MOVES RESIZE-REGROWS
   a ARENA:RELEASE ;


\ 9. COPY answers the bytes at a new address bumped from the arena; an empty
\ string answers an empty string, never its input, which may be lent for one
\ call, and leaves the next allocation in place.
: COPIES ( -- )
   s" copy" T-LABEL
   ARENA:NEW {: a:^ :}
   a 8 ARENA:ALLOC drop {: first:^ :}
   s" spanned" {: src:str :}
   src a ARENA:COPY {: c:str :}
   c src T$=
   c STR:DATA src STR:DATA <> TTRUE
   c STR:DATA first - 8 T=
   s" " a ARENA:COPY STR:LEN 0 T=
   src STR:DATA 0 >str a ARENA:COPY STR:DATA src STR:DATA <> TTRUE
   a 1 ARENA:ALLOC drop c STR:DATA - 8 T=
   a ARENA:RELEASE ;


\ 10. CUT back: the position is the mark's, the action since it ran once, the
\ bytes before it kept and those after zeroed.
: CUTS ( -- )
   s" cut" T-LABEL
   0 ORDER !
   ARENA:NEW {: a:^ :}
   a 1 TAGGED
   a 8 ARENA:ALLOC >str FILL-FF
   a ARENA:MARK {: mark:n :}
   a 64 ARENA:ALLOC {: p:^ pn:n :}
   p pn >str FILL-FF
   a BIG ARENA:ALLOC >str FILL-FF
   a BIGGER ARENA:ALLOC >str FILL-FF
   a 2 TAGGED
   a mark ARENA:CUT
   a ARENA:MARK mark T=
   ORDER @ 2 T=
   p 8 - c@ $FF T=
   a 64 ARENA:ALLOC {: q:^ qn:n :}
   q p = TTRUE
   q qn >str ZEROED? TTRUE
   a ARENA:RELEASE
   ORDER @ 21 T= ;


\ 10b. A CUT runs an action registered at its MARK, nothing else made since.
: CUT-ACTION ( -- )
   s" cut action" T-LABEL
   0 ORDER !
   ARENA:NEW {: a:^ :}
   a ARENA:MARK {: mark:n :}
   a 3 TAGGED
   a mark ARENA:CUT
   ORDER @ 3 T=
   a ARENA:MARK mark T=
   a ARENA:RELEASE
   ORDER @ 3 T= ;


\ 10c. A CUT unlists the old bytes of a block moved at its MARK, nothing else
\ made since: a request they would hold is served at the mark.
: CUT-KEPT ( -- )
   s" cut kept" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al 1000 ALLOC:BYTES drop {: one:^ :}
   a 8 ARENA:ALLOC drop {: p:^ :}
   a ARENA:MARK {: mark:n :}
   al one 1000 2000 ALLOC:RESIZE 2drop
   a mark ARENA:CUT
   a 512 ARENA:ALLOC drop p 8 + = TTRUE
   a ARENA:RELEASE ;


\ 10d. A CUT unmaps a chunk grown at its MARK, the first chunk full.
: CUT-CHUNK ( -- )
   s" cut chunk" T-LABEL
   ARENA:NEW {: a:^ :}
   a FIRST RECORD - a ARENA:MARK - ARENA:ALLOC 2drop
   a ARENA:MARK {: mark:n :}
   a 16 ARENA:ALLOC drop {: up:^ :}
   a mark ARENA:CUT
   up MAPPED:LIVE? TFALSE
   a ARENA:MARK mark T=
   a ARENA:RELEASE ;


\ 10e. A CUT to the start unlists a moved block's old bytes: the top hands them
\ out again, filled with ones so a stale size would serve any request.
: CUT-START ( -- )
   s" cut start" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:MARK {: start:n :}
   a ARENA:ALLOCATOR {: al:^ :}
   al 1000 ALLOC:BYTES drop {: one:^ :}
   a 8 ARENA:ALLOC 2drop
   al one 1000 2000 ALLOC:RESIZE 2drop
   a start ARENA:CUT
   a 1000 ARENA:ALLOC {: t:^ tn:n :}
   t one = TTRUE
   1 t tn SPAN:MAKE SPAN:FILL
   a 16 ARENA:ALLOC drop t tn + = TTRUE
   t c@ 1 = TTRUE
   a ARENA:RELEASE ;


\ A new arena's 64-byte block, the MARK above it, then the block shrunk in
\ place by 16.
: SHRUNK ( -- ^ARENA:arena ^u8 n )
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al 64 ALLOC:BYTES drop {: block:^ :}
   a ARENA:MARK {: mark:n :}
   al block 64 48 ALLOC:RESIZE 2drop
   a block mark ;


\ 11. After a CUT to a MARK a block then shrank in place under, MARK answers
\ it, the next bytes sit at it and an action registered since the shrink runs.
: CUT-SHRUNK ( -- )
   s" cut-shrunk" T-LABEL
   0 ORDER !
   SHRUNK {: a:^ block:^ mark:n :}
   a BIG ARENA:ALLOC >str FILL-FF
   a mark ARENA:CUT
   a ARENA:MARK mark T=
   a 8 ARENA:ALLOC {: p:^ pn:n :}
   p block 64 + = TTRUE
   p pn >str ZEROED? TTRUE
   a ARENA:MARK mark 8 + T=
   a ARENA:RELEASE
   SHRUNK nip {: b:^ bmark:n :}
   b 1 TAGGED
   b BIG ARENA:ALLOC >str FILL-FF
   b bmark ARENA:CUT
   ORDER @ 1 T=
   b ARENA:RELEASE
   ORDER @ 1 T= ;


\ 12. CUT leaves every child, made before its mark or after, its bytes and
\ its blocks alone; RESET ends them, the newer first.
: CUT-KIDS ( -- )
   s" cut-kids" T-LABEL
   0 ORDER !
   ARENA:NEW {: a:^ :}
   a ARENA:NEW-IN 1 TAGGED
   a ARENA:MARK {: mark:n :}
   a 16 ARENA:ALLOC 2drop
   a ARENA:NEW-IN {: kid:^ :}
   kid 2 TAGGED
   kid 100 ARENA:ALLOC {: p:^ pn:n :}
   p pn >str FILL-FF
   kid BIG ARENA:ALLOC drop {: bulk:^ :}
   bulk MAPPED:LIVE? TTRUE
   a mark ARENA:CUT
   ORDER @ 0 T=
   p pn >str ALL-FF? TTRUE
   bulk MAPPED:LIVE? TTRUE
   kid 8 ARENA:ALLOC >str ZEROED? TTRUE
   a ARENA:RESET
   ORDER @ 21 T=
   bulk MAPPED:LIVE? TFALSE
   a ARENA:RELEASE
   ORDER @ 21 T= ;


\ 13. PEAK counts a child's bytes in its parent, a released child's no more,
\ and stays at a CUT.
: PEAKS ( -- )
   s" peak" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:PEAK FIRST T=
   a ARENA:NEW-IN {: kid:^ :}
   kid BIG ARENA:ALLOC 2drop
   kid ARENA:PEAK {: kid-peak:n :}
   kid-peak BIG > TTRUE
   a ARENA:PEAK FIRST kid-peak + T=
   kid ARENA:RELEASE
   a ARENA:PEAK FIRST kid-peak + T=
   a ARENA:NEW-IN BIG ARENA:ALLOC 2drop
   a ARENA:PEAK FIRST kid-peak + T=
   a ARENA:MARK {: mark:n :}
   a BIG ARENA:ALLOC 2drop
   a ARENA:PEAK {: most:n :}
   most kid-peak BIG + > TTRUE
   a mark ARENA:CUT
   a ARENA:PEAK most T=
   a ARENA:RELEASE ;


\ 14. Blocks fill the first chunk to its last cell, adjacent; one cell more
\ starts the second chunk, and every earlier block keeps its bytes.
: FILLS ( -- )
   s" fill" T-LABEL
   ARENA:NEW {: a:^ :}
   FIRST RECORD - a ARENA:MARK - {: room:n :}
   a room 8 - ARENA:ALLOC {: p:^ pn:n :}
   p pn >str FILL-FF
   a 8 ARENA:ALLOC {: q:^ qn:n :}
   q p - pn T=
   q qn >str FILL-FF
   a ARENA:PEAK FIRST T=
   a 8 ARENA:ALLOC {: r:^ rn:n :}
   a ARENA:PEAK FIRST SECOND-CHUNK + T=
   r rn >str ZEROED? TTRUE
   p pn >str ALL-FF? TTRUE
   q qn >str ALL-FF? TTRUE
   a ARENA:RELEASE ;


\ The PEAK rise of the first 1000-byte block that raises it.
: NEXT-STEP ( ^ARENA:arena -- n )
   {: a:^ :}
   a ARENA:PEAK {: before:n :}
   begin a 1000 ARENA:ALLOC 2drop a ARENA:PEAK before <> until
   a ARENA:PEAK before - ;


\ 14a. An arena maps up to its limit; a chunk, a block alone or a block alone's
\ growth past it throws, the arena usable after, and 0 lifts the limit.
: LIMITS ( -- )
   s" limit" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   a FIRST SECOND-CHUNK + ARENA:LIMIT!
   a NEXT-STEP SECOND-CHUNK T=
   [: a NEXT-STEP drop ;] ARENA:E-LIMIT TTHROWSQ
   [: a BIG ARENA:ALLOC 2drop ;] ARENA:E-LIMIT TTHROWSQ
   a ARENA:PEAK FIRST SECOND-CHUNK + T=
   a 8 ARENA:ALLOC >str ZEROED? TTRUE
   a 0 ARENA:LIMIT!
   al BIG ALLOC:BYTES drop {: block:^ :}
   block BIG >str FILL-FF
   a ARENA:PEAK {: most:n :}
   a most ARENA:LIMIT!
   [: al block BIG BIGGER ALLOC:RESIZE 2drop ;] ARENA:E-LIMIT TTHROWSQ
   block BIG >str ALL-FF? TTRUE
   a ARENA:PEAK most T=
   a ARENA:RELEASE ;


\ 14b. A child's bytes, its first chunk's too, count against its parent's limit.
: KID-LIMIT ( -- )
   s" kid limit" T-LABEL
   ARENA:NEW {: a:^ :}
   a FIRST 2 * ARENA:LIMIT!
   a ARENA:NEW-IN {: kid:^ :}
   [: a ARENA:NEW-IN drop ;] ARENA:E-LIMIT TTHROWSQ
   [: kid BIG ARENA:ALLOC 2drop ;] ARENA:E-LIMIT TTHROWSQ
   a ARENA:PEAK FIRST 2 * T=
   kid 8 ARENA:ALLOC >str ZEROED? TTRUE
   a 0 ARENA:LIMIT!
   kid BIG ARENA:ALLOC >str ZEROED? TTRUE
   a ARENA:RELEASE ;


\ 15. Each next chunk is twice the newest, up to LARGEST.
: GROWTH ( -- )
   s" growth" T-LABEL
   ARENA:NEW {: a:^ :}
   a NEXT-STEP SECOND-CHUNK T=
   4 0 do a NEXT-STEP LARGEST T= loop
   a ARENA:RELEASE ;


\ 16. A request of ALONE-FROM or more that misses the newest chunk, which holds
\ its record, is mapped alone in whole granules; one that fits is bumped.
: ALONE ( -- )
   s" alone" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:PEAK {: before:n :}
   a ARENA:MARK {: at:n :}
   a FIRST 1+ ARENA:ALLOC {: p:^ pn:n :}
   p pn >str ZEROED? TTRUE
   p pn >str FILL-FF
   a ARENA:PEAK before - FIRST 2 * T=
   a ARENA:MARK at ALONE-RECORD + T=
   a 8 ARENA:ALLOC >str ZEROED? TTRUE
   a ARENA:PEAK before - FIRST 2 * T=
   a ARENA:MARK at ALONE-RECORD + CELL + T=
   a NEXT-STEP SECOND-CHUNK T=
   a ARENA:MARK {: inside:n :}
   a ALONE-FROM ARENA:ALLOC >str ZEROED? TTRUE
   a ARENA:MARK inside ALONE-FROM + T=
   a ARENA:PEAK before - FIRST 2 * SECOND-CHUNK + T=
   a ALONE-FROM ARENA:ALLOC >str ZEROED? TTRUE
   a ARENA:MARK inside ALONE-FROM + ALONE-RECORD + T=
   a ARENA:PEAK {: whole:n :}
   a FIRST 3 * ARENA:ALLOC 2drop
   a ARENA:PEAK whole - FIRST 3 * T=
   p pn >str ALL-FF? TTRUE
   a ARENA:RELEASE ;


\ 16b. With no room for a block alone's record, the chain grows by one chunk
\ that takes the record, and ALONE-FROM and LARGEST are each mapped alone.
: GROWN-HOLDS ( -- )
   s" grown holds" T-LABEL
   ARENA:NEW {: a:^ :}
   a FIRST RECORD - a ARENA:MARK - CELL - ARENA:ALLOC 2drop
   a ARENA:MARK CELL + {: start:n :}
   a ARENA:PEAK {: before:n :}
   a ALONE-FROM ARENA:ALLOC {: p:^ pn:n :}
   p pn >str ZEROED? TTRUE
   p PTR>N LARGEST mod 0 T=
   a ARENA:MARK start ALONE-RECORD + T=
   a 8 ARENA:ALLOC 2drop
   a ARENA:PEAK before - SECOND-CHUNK FIRST + T=
   a FIRST SECOND-CHUNK + RECORD 2 * - a ARENA:MARK - CELL - ARENA:ALLOC 2drop
   a ARENA:MARK CELL + {: end:n :}
   a ARENA:PEAK {: grown:n :}
   a LARGEST ARENA:ALLOC drop PTR>N LARGEST mod 0 T=
   a ARENA:PEAK grown - SECOND-CHUNK 2 * LARGEST min LARGEST + T=
   a ARENA:MARK end ALONE-RECORD + T=
   a ARENA:RELEASE ;


: FRESH ( ^ARENA:arena n -- )
   {: a:^ n:n :}
   a n ARENA:ALLOC >str {: s:str :}
   s ZEROED? CHECK
   s FILL-FF ;


\ Two blocks in the first chunk, then two alone.
: CUT-ROUND ( ^ARENA:arena -- )
   {: a:^ :}
   a 1000 FRESH  a 1000 FRESH  a $11000 FRESH  a $12000 FRESH ;


\ 17. The same sizes after a CUT to a mark in the first chunk, below the blocks
\ alone, leave PEAK as it was and read zero; a CUT above a block alone keeps
\ it and its bytes and unmaps the one born above the mark.
: CUT-CHUNKS ( -- )
   s" cut chunks" T-LABEL
   0 BAD !
   ARENA:NEW {: a:^ :}
   a 8 ARENA:ALLOC >str FILL-FF
   a ARENA:MARK {: mark:n :}
   a CUT-ROUND
   a ARENA:PEAK {: most:n :}
   a mark ARENA:CUT
   a CUT-ROUND
   a ARENA:PEAK most T=
   BAD @ 0 T=
   a ARENA:RELEASE
   ARENA:NEW {: b:^ :}
   b $11000 ARENA:ALLOC drop {: big:^ :}
   big $11000 >str FILL-FF
   b ARENA:MARK {: inside:n :}
   b 8 ARENA:ALLOC drop {: next:^ :}
   next 8 >str FILL-FF
   b $12000 ARENA:ALLOC drop {: later:^ :}
   big MAPPED:LIVE? TTRUE
   b inside ARENA:CUT
   big $11000 >str ALL-FF? TTRUE
   later MAPPED:LIVE? TFALSE
   b 8 ARENA:ALLOC {: again:^ gn:n :}
   again next = TTRUE
   again gn >str ZEROED? TTRUE
   b ARENA:RELEASE ;


\ 18. The top block grows in place up to the newest chunk's end, then moves
\ keeping its bytes, the grown bytes zero.
: RESIZE-CHUNK ( -- )
   s" resize chunk" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   FIRST RECORD - a ARENA:MARK - {: room:n :}
   al 16 ALLOC:BYTES drop {: block:^ :}
   block 16 >str FILL-FF
   al block 16 room ALLOC:RESIZE drop {: full:^ :}
   full block = TTRUE
   a ARENA:PEAK FIRST T=
   full 16 + room 16 - >str ZEROED? TTRUE
   al full room room 8 + ALLOC:RESIZE drop {: moved:^ :}
   moved full <> TTRUE
   moved 16 >str ALL-FF? TTRUE
   moved 16 + room 8 + 16 - >str ZEROED? TTRUE
   a ARENA:RELEASE ;


\ Leaves this task holding a spare, so a RELEASE after it unmaps its first
\ chunk.
: HOLD-SPARE ( -- ) ARENA:NEW ARENA:RELEASE ;


\ 19. A chunk a RELEASE, a parent's RELEASE or a CUT gives back is unmapped to
\ its last page; `home`'s LIVE? runs before any give-back, so no check maps.
: GIVEN-BACK ( -- )
   s" given back" T-LABEL
   ARENA:NEW {: p:^ :}
   p 8 ARENA:ALLOC drop {: home:^ :}
   home MAPPED:LIVE? TTRUE
   p ARENA:NEW-IN {: kid:^ :}
   kid 8 ARENA:ALLOC drop {: kin:^ :}
   kid BIG ARENA:ALLOC drop {: bulk:^ :}
   HOLD-SPARE
   p ARENA:RELEASE
   home MAPPED:LIVE? TFALSE  kin MAPPED:LIVE? TFALSE
   bulk MAPPED:LIVE? TFALSE  bulk BIG + 1- MAPPED:LIVE? TFALSE
   ARENA:NEW {: a:^ :}
   a ARENA:MARK {: mark:n :}
   a BIG ARENA:ALLOC drop {: since:^ :}
   a mark ARENA:CUT
   since MAPPED:LIVE? TFALSE  since BIG + 1- MAPPED:LIVE? TFALSE
   a ARENA:NEW-IN {: son:^ :}
   son FIRST ARENA:ALLOC drop {: own:^ :}
   son ARENA:RELEASE
   own MAPPED:LIVE? TFALSE
   a ARENA:RELEASE ;


\ 20. A child takes none of its parent's bytes: NEW-IN and RELEASE leave the
\ parent's position as it was, and its PEAK rises by the child's first chunk
\ alone while the child's blocks fit in it.
: KID-INSIDE ( -- )
   s" kid inside" T-LABEL
   ARENA:NEW {: a:^ :}
   a 8 ARENA:ALLOC 2drop
   a ARENA:MARK {: at:n :}
   a ARENA:PEAK {: before:n :}
   a ARENA:NEW-IN {: kid:^ :}
   a ARENA:MARK at T=
   kid 1000 ARENA:ALLOC >str FILL-FF
   kid ARENA:PEAK FIRST T=
   a ARENA:PEAK before FIRST + T=
   kid ARENA:RELEASE
   a 8 ARENA:ALLOC 2drop a ARENA:MARK at - CELL T=
   a ARENA:RELEASE ;


: KID-TURN ( ^ARENA:arena -- )
   {: a:^ :}
   a ARENA:NEW-IN {: kid:^ :}
   a 16 ARENA:ALLOC 2drop
   kid ARENA:RELEASE ;


\ The PEAK of an arena that makes the 16-byte blocks of 1,000 KID-TURNs.
: TURNS-ALONE ( -- n )
   ARENA:NEW {: a:^ :}
   1000 0 do a 16 ARENA:ALLOC 2drop loop
   a ARENA:PEAK  a ARENA:RELEASE ;


\ 21. A parent that opens a child, allocates in itself and releases the child,
\ 1,000 times, maps no more than its blocks and one first chunk.
: KID-TURNS ( -- )
   s" kid turns" T-LABEL
   ARENA:NEW {: a:^ :}
   1000 0 do a KID-TURN loop
   a ARENA:PEAK TURNS-ALONE FIRST + <= TTRUE
   a ARENA:RELEASE ;


\ The bytes of a new arena's first chunk past its records.
: FIRST-ROOM ( ^ARENA:arena -- n ) ARENA:MARK FIRST RECORD - swap - ;


\ 21a. A RELEASE keeps the first chunk as the task's spare while it holds
\ none, and the next NEW takes it instead of mapping; one spare at most.
: SPARE-TAKEN ( -- )
   s" spare taken" T-LABEL
   ARENA:NEW {: x:^ :}
   ARENA:NEW {: a:^ :}
   a ARENA:RELEASE
   a BYTE-VIEW MAPPED:LIVE? TTRUE
   ARENA:NEW {: b:^ :}
   b a = TTRUE
   x ARENA:RELEASE
   b ARENA:RELEASE
   b BYTE-VIEW MAPPED:LIVE? TFALSE
   x BYTE-VIEW MAPPED:LIVE? TTRUE ;


\ Fills the room of `a`'s first chunk, or all but 64 bytes of it.
: FILL-FIRST ( ^ARENA:arena bool -- )
   {: a:^ all:bool :}
   a FIRST-ROOM all if 0 else 64 then -
   a swap ARENA:ALLOC >str FILL-FF ;


\ Fills `a`'s first chunk, and past it when `past`, and releases it: the next
\ NEW is `a` again, from the spare, its first chunk's room zero.
: REFILLED ( ^ARENA:arena bool -- )
   {: a:^ past:bool :}
   a true FILL-FIRST
   past if a 8 ARENA:ALLOC >str FILL-FF then
   a ARENA:RELEASE
   ARENA:NEW {: b:^ :}
   b a = TTRUE
   b b FIRST-ROOM ARENA:ALLOC >str ZEROED? TTRUE
   b ARENA:RELEASE ;


\ 21b. An arena from the spare hands out zeroed bytes after the last one wrote
\ every byte it could in that chunk, its top in the chunk or past it.
: SPARE-ZEROED ( -- )
   s" spare zeroed" T-LABEL
   ARENA:NEW {: x:^ :}
   ARENA:NEW false REFILLED
   ARENA:NEW true REFILLED
   ARENA:NEW {: a:^ :}
   a false FILL-FIRST
   a ARENA:RELEASE
   ARENA:NEW {: b:^ :}
   b a = TTRUE
   b b FIRST-ROOM ARENA:ALLOC >str ZEROED? TTRUE
   b ARENA:RELEASE
   x ARENA:RELEASE ;


\ 21c. A task that ends holding a spare gives it back once joined.
PTR-VARIABLE SPARE-AT              \ the task's spare
variable SPARE-LIVE                \ whether it stayed mapped in the task
TASK:MIN-STACK TASK:TASK SPARE-TASK

: SPARE-BYTES ( -- ^u8 ) SPARE-AT @ ;

: SPARE-WORK ( -- )
   ARENA:NEW {: a:^ :}
   a ARENA:RELEASE
   a BYTE-VIEW SPARE-AT !
   SPARE-BYTES MAPPED:LIVE? bool>n SPARE-LIVE ! ;

: SPARE-ENDS ( -- )
   s" spare ends" T-LABEL
   0 SPARE-LIVE !
   ['] SPARE-WORK SPARE-TASK TASK:ACTIVATE
   SPARE-TASK TASK:JOIN
   MATCH result
      ok OF drop false TTRUE ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   SPARE-LIVE @ 0<> TTRUE
   SPARE-BYTES MAPPED:LIVE? TFALSE ;


\ Fills the first chunk of `a`, empty, and the second, then starts the next:
\ the first blocks of the second and third.
: TWO-CHUNKS ( ^ARENA:arena -- ^u8 ^u8 )
   {: a:^ :}
   a a FIRST-ROOM ARENA:ALLOC 2drop
   a 8 ARENA:ALLOC drop {: low:^ :}
   a SECOND-CHUNK 2 / 8 - ARENA:ALLOC 2drop
   a SECOND-CHUNK 2 / RECORD - ARENA:ALLOC 2drop
   a 8 ARENA:ALLOC drop {: up:^ :}
   low up ;


\ 22. A CUT unmaps every chunk it ends; the next growth maps them again,
\ zeroed, and PEAK stays.
: CUT-UNMAPS ( -- )
   s" cut unmaps" T-LABEL
   SECOND-CHUNK RECORD - {: held:n :}
   ARENA:NEW {: a:^ :}
   a ARENA:MARK {: mark:n :}
   a TWO-CHUNKS {: low:^ up:^ :}
   low held >str FILL-FF  up 8 >str FILL-FF
   low MAPPED:LIVE? TTRUE
   a ARENA:PEAK {: most:n :}
   a mark ARENA:CUT
   low MAPPED:LIVE? TFALSE  up MAPPED:LIVE? TFALSE
   a TWO-CHUNKS drop held >str ZEROED? TTRUE
   a ARENA:PEAK most T=
   a ARENA:RELEASE ;


\ 22b. A growth's tail and a moved block's old bytes serve a request of their
\ bytes past two cells, zeroed, before the arena maps more; a CUT to a mark
\ before them gives them back.
: SPAN-REUSE ( -- )
   s" span reuse" T-LABEL
   0 BAD !
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   a ARENA:MARK {: mark:n :}
   a a FIRST-ROOM 1000 - ARENA:ALLOC + {: tail:^ :}
   al 2000 ALLOC:BYTES drop {: block:^ :}
   SECOND-CHUNK RECORD - 2008 - 2 / {: half:n :}
   a half FRESH  a half FRESH
   a ARENA:PEAK {: two:n :}
   two FIRST SECOND-CHUNK + T=
   a 1000 LISTED - ARENA:ALLOC {: q:^ qn:n :}
   q tail = TTRUE
   q qn >str ZEROED? TTRUE
   q qn >str FILL-FF
   a ARENA:PEAK two T=
   block 2000 >str FILL-FF
   al block 2000 4000 ALLOC:RESIZE drop {: moved:^ :}
   moved 2000 >str ALL-FF? TTRUE
   a ARENA:PEAK {: three:n :}
   three two LARGEST + T=
   4 0 do a 15000 FRESH loop
   a 2000 LISTED - ARENA:ALLOC {: r:^ rn:n :}
   r block = TTRUE
   r rn >str ZEROED? TTRUE
   r rn >str FILL-FF
   a ARENA:PEAK three T=
   a mark ARENA:CUT
   q qn >str ZEROED? TTRUE
   block MAPPED:LIVE? TFALSE  moved MAPPED:LIVE? TFALSE
   BAD @ 0 T=
   a ARENA:RELEASE ;


\ 22c. A growth's tail listed before a MARK serves a request its class holds
\ after it past its two cells, though the newest chunk has room.
: MARK-KEEPS ( -- )
   s" mark keeps" T-LABEL
   ARENA:NEW {: a:^ :}
   a a FIRST-ROOM 1000 - ARENA:ALLOC + {: tail:^ :}
   a 2000 ARENA:ALLOC 2drop
   a ARENA:MARK drop
   a 512 ARENA:ALLOC drop tail LISTED + = TTRUE
   a ARENA:RELEASE ;


\ 22d. Two moved blocks' old bytes both serve a request of their bytes past
\ two cells, zeroed, before the arena maps more.
: SPANS-LISTED ( -- )
   s" spans listed" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   a FIRST-ROOM 6008 - {: fill:n :}
   al 1000 ALLOC:BYTES drop {: one:^ :}
   al 1000 ALLOC:BYTES drop {: two:^ :}
   a 8 ARENA:ALLOC 2drop
   one 1000 >str FILL-FF  two 1000 >str FILL-FF
   al one 1000 2000 ALLOC:RESIZE 2drop
   al two 1000 2000 ALLOC:RESIZE 2drop
   a fill ARENA:ALLOC 2drop
   a 1000 LISTED - ARENA:ALLOC {: p:^ pn:n :}
   a 1000 LISTED - ARENA:ALLOC {: q:^ qn:n :}
   p one = q two = and  p two = q one = and  or TTRUE
   p pn >str ZEROED? TTRUE  q qn >str ZEROED? TTRUE
   a ARENA:PEAK FIRST T=
   a ARENA:RELEASE ;


\ 22e. A moved block's old bytes in a chunk older than the newest, at or above
\ the floor, serve a request of their bytes past two cells zeroed; a CUT to
\ that MARK zeroes them and unmaps the chunk the block moved to.
: SPAN-OLDER ( -- )
   s" span older" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   a ARENA:MARK {: mark:n :}
   FIRST RECORD - mark - {: room:n :}
   al 1000 ALLOC:BYTES drop {: block:^ :}
   block 1000 >str FILL-FF
   a room 1000 - ARENA:ALLOC 2drop
   a 8 ARENA:ALLOC 2drop
   al block 1000 2000 ALLOC:RESIZE drop {: moved:^ :}
   a SECOND-CHUNK RECORD - 2008 - ARENA:ALLOC 2drop
   a 1000 LISTED - ARENA:ALLOC {: q:^ qn:n :}
   q block = TTRUE
   q qn >str ZEROED? TTRUE
   a ARENA:PEAK FIRST SECOND-CHUNK + T=
   q qn >str FILL-FF
   a mark ARENA:CUT
   block room >str ZEROED? TTRUE
   moved MAPPED:LIVE? TFALSE
   a ARENA:RELEASE ;


\ 22f. A block made below a MARK that moves after it lists its old bytes: a
\ request their class holds takes them from their start, zeroed.
: FLOOR-LISTS ( -- )
   s" floor lists" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al 1000 ALLOC:BYTES drop {: block:^ :}
   block 1000 >str FILL-FF
   a 8 ARENA:ALLOC 2drop
   a ARENA:MARK drop
   al block 1000 2000 ALLOC:RESIZE 2drop
   a 512 ARENA:ALLOC {: q:^ qn:n :}
   q block = TTRUE
   q qn >str ZEROED? TTRUE
   a ARENA:RELEASE ;


\ 22g. A CUT unlists a tail listed after its MARK: the tail serves no request
\ once the top hands it out again, filled with ones so a stale size holds any.
: CUT-CLEARS ( -- )
   s" cut clears" T-LABEL
   ARENA:NEW {: a:^ :}
   a FIRST-ROOM {: room:n :}
   a ARENA:MARK {: mark:n :}
   a room 1000 - ARENA:ALLOC 2drop
   a 2000 ARENA:ALLOC 2drop
   a mark ARENA:CUT
   a room 1000 - ARENA:ALLOC 2drop
   a 1000 ARENA:ALLOC {: t:^ tn:n :}
   1 t tn SPAN:MAKE SPAN:FILL
   a 16 ARENA:ALLOC drop t <> TTRUE
   t c@ 1 = TTRUE
   a ARENA:RELEASE ;


\ Lists the 1000 bytes a block moving leaves in the first chunk of `a`, new,
\ then fills that chunk: the span's start and the 8-byte block after it.
: MOVED-SPAN ( ^ARENA:arena -- ^u8 ^u8 )
   {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   a FIRST-ROOM 3008 - {: fill:n :}
   al 1000 ALLOC:BYTES drop {: one:^ :}
   a 8 ARENA:ALLOC drop {: after:^ :}
   al one 1000 2000 ALLOC:RESIZE 2drop
   a fill ARENA:ALLOC 2drop
   one after ;


\ 22h. An open span's rest serves the next request it holds. Shut, a rest of
\ one cell is dropped and the block after it keeps its bytes; a rest of three
\ cells is listed and serves a request its class holds.
: SPAN-CARVES ( -- )
   s" span carves" T-LABEL
   ARENA:NEW {: a:^ :}
   a MOVED-SPAN {: one:^ after:^ :}
   after 8 >str FILL-FF
   a 984 ARENA:ALLOC drop one = TTRUE
   a 8 ARENA:ALLOC drop one 984 + = TTRUE
   a ARENA:PEAK FIRST T=
   a 16 ARENA:ALLOC 2drop
   a ARENA:PEAK FIRST > TTRUE
   after 8 >str ALL-FF? TTRUE
   a ARENA:RELEASE
   ARENA:NEW {: b:^ :}
   b MOVED-SPAN drop {: two:^ :}
   b 976 ARENA:ALLOC drop two = TTRUE
   b 32 ARENA:ALLOC 2drop
   b 8 ARENA:ALLOC drop two 976 + = TTRUE
   b ARENA:PEAK FIRST SECOND-CHUNK + T=
   b ARENA:RELEASE ;


\ 22i. A request takes the first span of the lowest class listed whose every
\ span holds it, and the open span serves the next request it holds; a
\ request the open span does not hold shuts it, listing its rest first in the
\ rest's class.
: SPAN-CLASSES ( -- )
   s" span classes" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   a FIRST-ROOM 10016 - {: fill:n :}
   al 1000 ALLOC:BYTES drop {: small:^ :}
   a 8 ARENA:ALLOC 2drop
   al 3000 ALLOC:BYTES drop {: large:^ :}
   a 8 ARENA:ALLOC 2drop
   al small 1000 2000 ALLOC:RESIZE 2drop
   al large 3000 4000 ALLOC:RESIZE 2drop
   a fill ARENA:ALLOC 2drop
   a 2000 ARENA:ALLOC drop large = TTRUE
   a 512 ARENA:ALLOC drop large 2000 + = TTRUE
   a 1000 LISTED - ARENA:ALLOC drop small = TTRUE
   a 256 ARENA:ALLOC drop large 2512 + = TTRUE
   a ARENA:PEAK FIRST T=
   a ARENA:RELEASE ;


\ 22j. A request takes a span of a class whose every span holds it. One no
\ class listed holds, the newest chunk full, takes the first span of its own
\ class when that holds it, else grows the chain: never the span behind a
\ first span too small, which serves once it is first.
: SPAN-FITS ( -- )
   s" span fits" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   a FIRST-ROOM 11824 - {: fill:n :}
   al 3000 ALLOC:BYTES drop {: large:^ :}
   a 8 ARENA:ALLOC 2drop
   al 1000 ALLOC:BYTES drop {: held:^ :}
   a 8 ARENA:ALLOC 2drop
   al 600 ALLOC:BYTES drop {: head:^ :}
   a 8 ARENA:ALLOC 2drop
   al held 1000 2000 ALLOC:RESIZE 2drop
   al head 600 1200 ALLOC:RESIZE 2drop
   al large 3000 4000 ALLOC:RESIZE 2drop
   a fill ARENA:ALLOC 2drop
   a 800 ARENA:ALLOC drop large = TTRUE
   a 2200 ARENA:ALLOC drop large 800 + = TTRUE
   a 1000 LISTED - ARENA:ALLOC drop held <> TTRUE
   a ARENA:PEAK FIRST SECOND-CHUNK + T=
   a SECOND-CHUNK RECORD - 1000 LISTED - - ARENA:ALLOC 2drop
   a 600 LISTED - ARENA:ALLOC drop head = TTRUE
   a 1000 LISTED - ARENA:ALLOC drop held = TTRUE
   a ARENA:PEAK FIRST SECOND-CHUNK + T=
   a ARENA:RELEASE ;


\ 22k. An action registered between two MARKs, nothing else allocated between
\ them and a growth's tail listed, runs at no CUT to the second.
: ACTION-BIRTH ( -- )
   s" action birth" T-LABEL
   0 ORDER !
   ARENA:NEW {: a:^ :}
   a a FIRST-ROOM 1000 - ARENA:ALLOC 2drop
   a 2000 ARENA:ALLOC 2drop
   a ARENA:MARK drop
   a 1 TAGGED
   a ARENA:MARK {: mark:n :}
   a mark ARENA:CUT
   ORDER @ 0 T=
   a ARENA:RELEASE
   ORDER @ 1 T= ;


\ MOVED-SPAN's span in `a`, new, taken past its two cells after a MARK and
\ filled with ones: the mark and the block.
: LENT ( ^ARENA:arena -- n ^u8 )
   {: a:^ :}
   a MOVED-SPAN drop {: one:^ :}
   a ARENA:MARK {: mark:n :}
   a 1000 LISTED - ARENA:ALLOC {: q:^ qn:n :}
   q one LISTED + = TTRUE
   q qn >str FILL-FF
   mark q ;


\ 22l. A CUT lists again a span listed at its mark that a request after the
\ mark took: the same request takes it again.
: CUT-RESTORES ( -- )
   s" cut restores" T-LABEL
   ARENA:NEW {: a:^ :}
   a LENT {: mark:n q:^ :}
   a mark ARENA:CUT
   a 1000 LISTED - ARENA:ALLOC drop q = TTRUE
   a ARENA:RELEASE ;


\ 22m. A span a CUT lists again hands out its bytes zeroed, though the frame
\ wrote them.
: RESTORED-ZERO ( -- )
   s" restored zero" T-LABEL
   ARENA:NEW {: a:^ :}
   a LENT {: mark:n q:^ :}
   a mark ARENA:CUT
   a 1000 LISTED - ARENA:ALLOC >str ZEROED? TTRUE
   a ARENA:RELEASE ;


\ 22n. A take from a span between two MARKs moves the position, so a CUT to
\ the second keeps the block the take made: no request takes its bytes.
: MARKS-APART ( -- )
   s" marks apart" T-LABEL
   ARENA:NEW {: a:^ :}
   a LENT {: first:n q:^ :}
   a ARENA:MARK {: second:n :}
   second first <> TTRUE
   a second ARENA:CUT
   a 1000 LISTED - ARENA:ALLOC drop q <> TTRUE
   q 1000 LISTED - >str ALL-FF? TTRUE
   a ARENA:RELEASE ;


\ Lists two moved blocks' 1000 bytes in `a`, new, then fills the first chunk:
\ the older span and the newer, first in its class.
: TWO-LISTED ( ^ARENA:arena -- ^u8 ^u8 )
   {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   a FIRST-ROOM 6008 - {: fill:n :}
   al 1000 ALLOC:BYTES drop {: one:^ :}
   al 1000 ALLOC:BYTES drop {: two:^ :}
   a 8 ARENA:ALLOC 2drop
   al one 1000 2000 ALLOC:RESIZE 2drop
   al two 1000 2000 ALLOC:RESIZE 2drop
   a fill ARENA:ALLOC 2drop
   one two ;


\ 22o. Two spans listed at a MARK both serve a request their class holds past
\ their two cells after it: the second is an original once the first is lent.
: LENDS-BOTH ( -- )
   s" lends both" T-LABEL
   ARENA:NEW {: a:^ :}
   a TWO-LISTED {: one:^ two:^ :}
   a ARENA:MARK drop
   a 512 ARENA:ALLOC drop two LISTED + = TTRUE
   a 512 ARENA:ALLOC drop one LISTED + = TTRUE
   a ARENA:RELEASE ;


\ 22p. A CUT to the first of two MARKs, a class changed after each, lists
\ again the class as at the first: the span the first take lent serves again.
: NESTED-KEPT ( -- )
   s" nested kept" T-LABEL
   ARENA:NEW {: a:^ :}
   a TWO-LISTED {: one:^ two:^ :}
   a ARENA:MARK {: mark:n :}
   a 1000 LISTED - ARENA:ALLOC 2drop
   a ARENA:MARK drop
   a 1000 LISTED - ARENA:ALLOC 2drop
   a mark ARENA:CUT
   a 1000 LISTED - ARENA:ALLOC drop two LISTED + = TTRUE
   a ARENA:RELEASE ;


\ 22q. A take after a MARK whose rest is listed in a class below the span's:
\ a CUT unlists the rest, so a request of the rest's class takes the span.
: REST-KEPT ( -- )
   s" rest kept" T-LABEL
   ARENA:NEW {: a:^ :}
   a MOVED-SPAN drop {: one:^ :}
   a ARENA:MARK {: mark:n :}
   a 600 ARENA:ALLOC drop one LISTED + = TTRUE
   a mark ARENA:CUT
   a 300 ARENA:ALLOC drop one LISTED + = TTRUE
   a ARENA:RELEASE ;


TYPED-VARIABLE LOOK-ARENA ^ARENA:arena
variable LOOK-TAKE                 \ where LOOK's take lands
variable LOOK-AT                   \ where LOOK's block after its take lands
variable LOOK-INNER                \ the mark CUT-INNER cuts to, CUT-TWICE first
variable LOOK-OUTER                \ the mark CUT-TWICE cuts to next

\ An action: takes 512 bytes from a span, then a block the open span does not
\ hold, noting where each lands.
: LOOK ( ^u8 -- )
   drop LOOK-ARENA @ {: a:^ :}
   a 512 ARENA:ALLOC drop PTR>N LOOK-TAKE !
   a 1000 ARENA:ALLOC drop PTR>N LOOK-AT ! ;


\ An action: takes from the span a take after LOOK-INNER opened, then CUTs to
\ LOOK-INNER and to LOOK-OUTER.
: CUT-TWICE ( ^u8 -- )
   drop LOOK-ARENA @ {: a:^ :}
   a 384 ARENA:ALLOC 2drop
   a LOOK-INNER @ ARENA:CUT
   a LOOK-OUTER @ ARENA:CUT ;


\ An action: CUTs to LOOK-INNER.
: CUT-INNER ( ^u8 -- ) drop LOOK-ARENA @ LOOK-INNER @ ARENA:CUT ;


\ 22r. A CUT's action runs in the arena's epoch, a later MARK's after a CUT
\ to it whose next request renewed the open span: its take lands past the
\ span's two cells and records the span's class at the top, as in any epoch,
\ so the block after it lands past that record.
: LOOK-AFTER-CUT ( -- )
   s" look after cut" T-LABEL
   0 LOOK-AT !  0 LOOK-TAKE !
   ARENA:NEW {: a:^ :}
   a LOOK-ARENA !
   a TWO-LISTED {: one:^ two:^ :}
   a ARENA:MARK {: f:n :}
   a 512 ARENA:ALLOC drop two LISTED + = TTRUE
   a 8 [: LOOK ;] ARENA:ALLOC-DISPOSE 2drop
   a ARENA:MARK {: g:n :}
   a 512 ARENA:ALLOC drop one LISTED + = TTRUE
   a g ARENA:CUT
   \ The rest of two past the two cells its renewal writes.
   a 1000 LISTED - 512 - LISTED - ARENA:ALLOC 2drop
   a 1000 ARENA:ALLOC drop {: p:^ :}
   a f ARENA:CUT
   LOOK-TAKE @ one PTR>N LISTED + T=
   LOOK-AT @ p PTR>N 1000 + KEPT-RECORD + T=
   a ARENA:RELEASE ;


\ 22s. A CUT's action takes from a span a later MARK's epoch opened, then CUTs
\ to that MARK and back to the CUT's mark, which runs a second action in the
\ later MARK's epoch: its take lands past the span's two cells and records the
\ open span and the span's class at the top, so the block after it lands past
\ those records at the later MARK.
: LOOK-AFTER-CUTS ( -- )
   s" look after cuts" T-LABEL
   0 LOOK-AT !  0 LOOK-TAKE !
   ARENA:NEW {: a:^ :}
   a LOOK-ARENA !
   a TWO-LISTED {: one:^ two:^ :}
   a ARENA:MARK {: n:n :}
   a 8 [: LOOK ;] ARENA:ALLOC-DISPOSE 2drop
   a 512 ARENA:ALLOC drop two LISTED + = TTRUE
   a 1000 LISTED - 512 - ARENA:ALLOC 2drop
   a ARENA:MARK {: x:n :}
   a 2000 ARENA:ALLOC drop {: p:^ :}
   a 512 ARENA:ALLOC drop one LISTED + = TTRUE
   a 8 [: CUT-TWICE ;] ARENA:ALLOC-DISPOSE 2drop
   x LOOK-INNER !  n LOOK-OUTER !
   a n ARENA:CUT
   LOOK-TAKE @ one PTR>N LISTED + T=
   LOOK-AT @ p PTR>N 2 KEPT-RECORD * + T=
   a ARENA:RELEASE ;


\ 22t. A CUT to a MARK a RESET brought the position back to, a class changed
\ after each, unlists the old bytes a block moved after it listed: a request
\ they would hold takes the top.
: RESET-FORGETS ( -- )
   s" reset forgets" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al 1000 ALLOC:BYTES drop {: one:^ :}
   a 8 ARENA:ALLOC 2drop
   a ARENA:MARK {: first:n :}
   al one 1000 2000 ALLOC:RESIZE 2drop
   a ARENA:RESET
   al 1000 ALLOC:BYTES drop {: two:^ :}
   a 8 ARENA:ALLOC drop {: p:^ :}
   a ARENA:MARK {: mark:n :}
   mark first T=
   two one = TTRUE
   al two 1000 2000 ALLOC:RESIZE 2drop
   a mark ARENA:CUT
   a 512 ARENA:ALLOC drop p 8 + = TTRUE
   a ARENA:RELEASE ;


\ 22u. A CUT whose action CUTs to a later MARK leaves the epoch its own mark's:
\ a take from a span listed before it records the class at that mark, and a
\ block then shrunk in place leaves the position at its end, so the next bytes
\ sit there and a CUT to the MARK after the shrink keeps the span taken.
: CUT-FLOOR ( -- )
   s" cut floor" T-LABEL
   ARENA:NEW {: a:^ :}
   a LOOK-ARENA !
   a ARENA:ALLOCATOR {: al:^ :}
   a MOVED-SPAN drop {: one:^ :}
   a ARENA:MARK {: n:n :}
   a 8 [: CUT-INNER ;] ARENA:ALLOC-DISPOSE 2drop
   a 2000 ARENA:ALLOC 2drop
   a ARENA:MARK LOOK-INNER !
   a n ARENA:CUT
   a 1000 LISTED - ARENA:ALLOC drop one LISTED + = TTRUE
   al 64 ALLOC:BYTES drop {: block:^ :}
   al block 64 48 ALLOC:RESIZE drop block = TTRUE
   a ARENA:MARK {: m:n :}
   a 8 ARENA:ALLOC drop block 48 + = TTRUE
   a m ARENA:CUT
   a 1000 LISTED - ARENA:ALLOC drop one LISTED + <> TTRUE
   a ARENA:RELEASE ;


TYPED-VARIABLE CUT-ARENA ^ARENA:arena
variable CUT-MARK                  \ the later MARK a CUT's action cuts to

\ An action: takes from a span, then CUTs to CUT-MARK.
: TAKE-CUT ( ^u8 -- )
   drop CUT-ARENA @ {: a:^ :}
   a 512 ARENA:ALLOC 2drop
   a CUT-MARK @ ARENA:CUT ;


\ 22v. A CUT's action takes from a span, recording its rest's class above a
\ later MARK, then CUTs to that MARK: both CUTs list the class again as at
\ their marks, so the spans serve in turn.
: ACTION-CUTS ( -- )
   s" action cuts" T-LABEL
   ARENA:NEW {: a:^ :}
   a CUT-ARENA !
   a TWO-LISTED {: one:^ two:^ :}
   a ARENA:MARK {: n:n :}
   a 8 [: TAKE-CUT ;] ARENA:ALLOC-DISPOSE 2drop
   a ARENA:MARK CUT-MARK !
   a 512 ARENA:ALLOC drop two LISTED + = TTRUE
   a n ARENA:CUT
   a 512 ARENA:ALLOC drop two LISTED + = TTRUE
   a 512 ARENA:ALLOC drop one LISTED + = TTRUE
   a ARENA:RELEASE ;


\ An action: registers one that notes 2, then CUTs to CUT-MARK.
: TAG-CUT ( ^u8 -- )
   drop CUT-ARENA @ {: a:^ :}
   a 2 TAGGED
   a CUT-MARK @ ARENA:CUT ;


\ 22w. An action registered in a CUT's action that then CUTs to a later MARK
\ runs once, at that CUT.
: ACTION-IN-CUT ( -- )
   s" action in cut" T-LABEL
   0 ORDER !
   ARENA:NEW {: a:^ :}
   a CUT-ARENA !
   a ARENA:MARK {: n:n :}
   a 8 [: TAG-CUT ;] ARENA:ALLOC-DISPOSE 2drop
   a ARENA:MARK CUT-MARK !
   a n ARENA:CUT
   ORDER @ 2 T=
   a ARENA:RELEASE
   ORDER @ 2 T= ;


TYPED-VARIABLE CUT-LIVE ^u8        \ the block TAKES-CUT finds unchanged
variable CUT-AT                    \ where TAKES-CUT's take after its CUT lands

\ An action. Were its second take at its span's first byte, the 2000 would be
\ that span's size, and the CUT to CUT-MARK would list it over CUT-LIVE.
: TAKES-CUT ( ^u8 -- )
   drop CUT-ARENA @ {: a:^ :}
   a 512 ARENA:ALLOC 2drop
   a 512 ARENA:ALLOC drop CELL-VIEW {: q:^ :}
   2000 q cell+ !
   a CUT-MARK @ ARENA:CUT
   a 512 ARENA:ALLOC drop PTR>N CUT-AT !
   a 512 ARENA:ALLOC 2drop
   CUT-LIVE @ 1000 >str ALL-FF? TTRUE ;


\ 22x. A CUT's action takes a span listed after its mark, an original of a
\ later MARK's record, past its two cells, then CUTs to that MARK, which puts
\ the span back whole: a request takes it past its two cells and leaves the
\ block made after it before the MARK as it was.
: CUT-UNBROKEN ( -- )
   s" cut unbroken" T-LABEL
   0 CUT-AT !
   ARENA:NEW {: a:^ :}
   a CUT-ARENA !
   a ARENA:ALLOCATOR {: al:^ :}
   a 8 ARENA:ALLOC 2drop
   a ARENA:MARK {: n:n :}
   a 8 [: TAKES-CUT ;] ARENA:ALLOC-DISPOSE 2drop
   al 1000 ALLOC:BYTES drop {: s:^ :}
   a 1000 ARENA:ALLOC {: live:^ ln:n :}
   live ln >str FILL-FF
   live CUT-LIVE !
   al s 1000 2000 ALLOC:RESIZE 2drop
   a ARENA:MARK CUT-MARK !
   al 1000 ALLOC:BYTES drop {: t:^ :}
   a 1000 ARENA:ALLOC 2drop
   al t 1000 2000 ALLOC:RESIZE 2drop
   a n ARENA:CUT
   CUT-AT @ s PTR>N LISTED + T=
   a ARENA:RELEASE ;


\ 22y. A CUT puts back the open span as at its mark: a request after the mark
\ renews it, and after the CUT the same request takes the same bytes, zeroed.
: OPEN-RESTORES ( -- )
   s" open restores" T-LABEL
   ARENA:NEW {: a:^ :}
   a MOVED-SPAN drop {: one:^ :}
   a 512 ARENA:ALLOC drop one = TTRUE
   a ARENA:MARK {: mark:n :}
   a 256 ARENA:ALLOC {: q:^ qn:n :}
   q one 512 + LISTED + = TTRUE
   q qn >str FILL-FF
   a mark ARENA:CUT
   a 256 ARENA:ALLOC {: r:^ rn:n :}
   r q = TTRUE
   r rn >str ZEROED? TTRUE
   a ARENA:RELEASE ;


variable OPEN-TAKE                 \ where OPEN-CUT's take before its CUT lands
variable OPEN-AT                   \ where OPEN-CUT's take after its CUT lands

\ An action: opens a span with a take, then CUTs to CUT-MARK and takes again.
: OPEN-CUT ( ^u8 -- )
   drop CUT-ARENA @ {: a:^ :}
   a 512 ARENA:ALLOC drop PTR>N OPEN-TAKE !
   a CUT-MARK @ ARENA:CUT
   a 256 ARENA:ALLOC drop PTR>N OPEN-AT ! ;


\ 22z. A CUT's action opens a span listed after a later MARK, the open span
\ recorded only before that MARK, then CUTs to it: the CUT puts back the open
\ span as at the MARK, so the next take lands in it, not in the span the
\ action opened, whose bytes lie above the MARK.
: OPEN-IN-CUT ( -- )
   s" open in cut" T-LABEL
   0 OPEN-TAKE !  0 OPEN-AT !
   ARENA:NEW {: a:^ :}
   a CUT-ARENA !
   a ARENA:ALLOCATOR {: al:^ :}
   a TWO-LISTED nip {: two:^ :}
   a ARENA:MARK {: n:n :}
   a 8 [: OPEN-CUT ;] ARENA:ALLOC-DISPOSE 2drop
   a 512 ARENA:ALLOC drop two LISTED + = TTRUE
   a ARENA:MARK CUT-MARK !
   al 1000 ALLOC:BYTES drop {: s:^ :}
   \ Past what the open span holds, so it stays as at the MARK.
   a 1024 ARENA:ALLOC 2drop
   al s 1000 2000 ALLOC:RESIZE 2drop
   a n ARENA:CUT
   OPEN-TAKE @ s PTR>N T=
   OPEN-AT @ two PTR>N >=  OPEN-AT @ two PTR>N 1000 + <  and TTRUE
   a ARENA:RELEASE ;


\ 22za. As 22z, the action run by a RESET: it runs in the arena's epoch, so
\ its CUT puts back the open span as at the later MARK.
: OPEN-IN-RESET ( -- )
   s" open in reset" T-LABEL
   0 OPEN-TAKE !  0 OPEN-AT !
   ARENA:NEW {: a:^ :}
   a CUT-ARENA !
   a ARENA:ALLOCATOR {: al:^ :}
   a TWO-LISTED nip {: two:^ :}
   a ARENA:MARK drop
   a 8 [: OPEN-CUT ;] ARENA:ALLOC-DISPOSE 2drop
   a 512 ARENA:ALLOC drop two LISTED + = TTRUE
   a ARENA:MARK CUT-MARK !
   al 1000 ALLOC:BYTES drop {: s:^ :}
   a 1024 ARENA:ALLOC 2drop
   al s 1000 2000 ALLOC:RESIZE 2drop
   a ARENA:RESET
   OPEN-TAKE @ s PTR>N T=
   OPEN-AT @ two PTR>N >=  OPEN-AT @ two PTR>N 1000 + <  and TTRUE
   a ARENA:RELEASE ;


\ 22zb. A request that renews the open span throws when its record would
\ pass the limit, the span left stale: after a MARK, a take from it is given
\ back by a CUT to that MARK.
: RENEW-THROWS ( -- )
   s" renew throws" T-LABEL
   ARENA:NEW {: a:^ :}
   a MOVED-SPAN drop {: one:^ :}
   a 512 ARENA:ALLOC drop one = TTRUE
   a ARENA:MARK drop
   a a ARENA:PEAK ARENA:LIMIT!
   [: a 256 ARENA:ALLOC 2drop ;] ARENA:E-LIMIT TTHROWSQ
   a 0 ARENA:LIMIT!
   a ARENA:MARK {: mark:n :}
   a 256 ARENA:ALLOC drop {: q:^ :}
   a mark ARENA:CUT
   a 256 ARENA:ALLOC drop q = TTRUE
   a ARENA:RELEASE ;


\ 22zc. A request no class from its ask class up lists, the newest chunk full,
\ takes the first span of its own class that holds it, though the open span
\ it shuts has a rest that would go first there: the chain stays.
: FIT-BEHIND ( -- )
   s" fit behind" T-LABEL
   ARENA:NEW {: a:^ :}
   a TWO-LISTED {: one:^ two:^ :}
   a 400 ARENA:ALLOC drop two = TTRUE
   a 800 ARENA:ALLOC drop one = TTRUE
   a ARENA:PEAK FIRST T=
   a ARENA:RELEASE ;


\ A new arena and its `two`, whose rest past 512 and 8 bytes is open and
\ unrecorded at a MARK, room left for one record, its limit at PEAK.
: ONE-RECORD-LEFT ( -- ^ARENA:arena ^u8 )
   ARENA:NEW {: a:^ :}
   a TWO-LISTED nip {: two:^ :}
   a 512 ARENA:ALLOC drop two = TTRUE
   a ARENA:MARK drop
   a 8 ARENA:ALLOC drop two 512 + LISTED + = TTRUE
   a SECOND-CHUNK RECORD - KEPT-RECORD 2 * - ARENA:ALLOC 2drop
   a a ARENA:PEAK ARENA:LIMIT!
   a two ;


\ 22zd. A request a listed span serves, the open span's rest unrecorded, throws
\ when the rest's record would pass the limit: the rest stays open and serves
\ the next request it holds.
: SHUT-THROWS ( -- )
   s" shut throws" T-LABEL
   ONE-RECORD-LEFT {: a:^ two:^ :}
   [: a 512 ARENA:ALLOC 2drop ;] ARENA:E-LIMIT TTHROWSQ
   a 0 ARENA:LIMIT!
   a 300 ARENA:ALLOC drop two 512 + LISTED + 8 + = TTRUE
   a ARENA:RELEASE ;


\ 22ze. A request the first span of its own class holds, room left for one
\ record and neither that class nor the open span's rest's lower one recorded,
\ throws: the rest stays open and serves the next request it holds.
: FIT-THROWS ( -- )
   s" fit throws" T-LABEL
   ONE-RECORD-LEFT {: a:^ two:^ :}
   [: a 800 ARENA:ALLOC 2drop ;] ARENA:E-LIMIT TTHROWSQ
   a 0 ARENA:LIMIT!
   a 256 ARENA:ALLOC drop two 512 + LISTED + 8 + = TTRUE
   a ARENA:RELEASE ;


\ 22zf. A resize that must move, room left for no record and the old bytes'
\ class unrecorded, throws: it takes nothing from the open span, which serves
\ the next request where the move would have gone.
: MOVE-THROWS ( -- )
   s" move throws" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   a TWO-LISTED nip {: two:^ :}
   a 512 ARENA:ALLOC drop two = TTRUE
   a 64 ARENA:ALLOC drop {: block:^ :}
   block two 512 + = TTRUE
   a ARENA:MARK drop
   a 8 ARENA:ALLOC drop two 576 + LISTED + = TTRUE
   a SECOND-CHUNK RECORD - KEPT-RECORD - ARENA:ALLOC 2drop
   a a ARENA:PEAK ARENA:LIMIT!
   [: al block 64 128 ALLOC:RESIZE 2drop ;] ARENA:E-LIMIT TTHROWSQ
   a 0 ARENA:LIMIT!
   a 128 ARENA:ALLOC drop two 576 + LISTED + 8 + = TTRUE
   a ARENA:RELEASE ;


\ The bytes `a` maps: the rise of PEAK as a held block alone of PEAK bytes
\ lifts `mapped` past it. Its record must fit in the newest chunk.
: MAPPED-NOW ( ^ARENA:arena -- n )
   {: a:^ :}
   a ARENA:PEAK {: before:n :}
   a before ARENA:ALLOC 2drop
   a ARENA:PEAK before - ;


\ 23. A block alone grows within its mapping while it has room, at the same
\ address, keeping its bytes and reading zero past them, after a shrink too.
: LONE-GROWS ( -- )
   s" lone grows" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al FIRST 8 + ALLOC:BYTES drop {: block:^ :}
   block FIRST 8 + >str FILL-FF
   a ARENA:PEAK {: most:n :}
   al block FIRST 8 + FIRST 2 * ALLOC:RESIZE drop block = TTRUE
   a ARENA:PEAK most T=
   block FIRST 8 + >str ALL-FF? TTRUE
   block FIRST 8 + + FIRST 8 - >str ZEROED? TTRUE
   al block FIRST 2 * 16 ALLOC:RESIZE drop block = TTRUE
   al block 16 FIRST ALLOC:RESIZE drop block = TTRUE
   block 16 >str ALL-FF? TTRUE
   block 16 + FIRST 16 - >str ZEROED? TTRUE
   a MAPPED-NOW FIRST 3 * T=
   a ARENA:RELEASE ;


\ 24. A block alone grown past its mapping moves, its bytes kept and zero past
\ them; its old mapping is unmapped though PEAK counted both.
: LONE-MOVES ( -- )
   s" lone moves" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al FIRST 8 + ALLOC:BYTES drop {: block:^ :}
   block FIRST 8 + >str FILL-FF
   block MAPPED:LIVE? TTRUE
   al block FIRST 8 + FIRST 3 * ALLOC:RESIZE drop {: moved:^ :}
   moved block <> TTRUE
   block MAPPED:LIVE? TFALSE
   moved FIRST 8 + >str ALL-FF? TTRUE
   moved FIRST 8 + + FIRST 2 * 8 - >str ZEROED? TTRUE
   a ARENA:PEAK FIRST 6 * T=
   a MAPPED-NOW FIRST 4 * T=
   a ARENA:RELEASE ;


\ 25. ALLOC:FREE unmaps a block alone, older or newest, and drops its record:
\ the one left keeps its bytes; a RESET takes off no freed block's bytes again.
: LONE-FREES ( -- )
   s" lone frees" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al FIRST 8 + ALLOC:BYTES drop {: low:^ :}
   al FIRST 8 + ALLOC:BYTES drop {: mid:^ :}
   al FIRST 8 + ALLOC:BYTES drop {: high:^ :}
   low FIRST 8 + >str FILL-FF
   mid MAPPED:LIVE? TTRUE
   al mid ALLOC:FREE
   mid MAPPED:LIVE? TFALSE
   al high ALLOC:FREE
   high MAPPED:LIVE? TFALSE
   low FIRST 8 + >str ALL-FF? TTRUE
   a MAPPED-NOW FIRST 3 * T=
   a ARENA:RESET
   a MAPPED-NOW FIRST T=
   a ARENA:RELEASE ;


\ 26. A CUT keeps a block alone made before its MARK and moved after it, with
\ its bytes, and takes off no freed block's bytes again; RELEASE unmaps it.
: LONE-CROSSES ( -- )
   s" lone crosses" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al FIRST 8 + ALLOC:BYTES drop {: held:^ :}
   al FIRST 8 + ALLOC:BYTES drop {: gone:^ :}
   held FIRST 8 + >str FILL-FF
   a ARENA:MARK {: mark:n :}
   al held FIRST 8 + FIRST 3 * ALLOC:RESIZE drop {: moved:^ :}
   al gone ALLOC:FREE
   al FIRST 8 + ALLOC:BYTES drop {: late:^ :}
   al late ALLOC:FREE
   a mark ARENA:CUT
   moved MAPPED:LIVE? TTRUE
   moved FIRST 8 + >str ALL-FF? TTRUE
   a MAPPED-NOW FIRST 4 * T=
   a ARENA:RELEASE
   moved MAPPED:LIVE? TFALSE ;


\ 26a. Every mapping starts at a multiple of LARGEST: a chunk's first record or
\ block sits just past the chunk's record, and a block alone on the multiple.
: ALIGNED-MAPS ( -- )
   s" aligned maps" T-LABEL
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   a PTR>N LARGEST mod RECORD T=
   a ARENA:MARK {: mark:n :}
   a FIRST RECORD - mark - ARENA:ALLOC 2drop
   a 8 ARENA:ALLOC drop {: next:^ :}
   next PTR>N LARGEST mod RECORD T=
   al BIG ALLOC:BYTES drop {: lone:^ :}
   lone PTR>N LARGEST mod 0 T=
   a ARENA:RELEASE ;


\ MODEL's state: the arenas open, the pieces they hold and the marks saved,
\ each stamped with the clock when it was made.
STRUCTURE node DERIVE addr
   FIELD arena ^ARENA:arena
   FIELD parent n                  \ -1 for the root
   FIELD depth n
   FIELD born n
   FIELD open n
   FIELD kept n                    \ the records of its epoch counted
;STRUCTURE

\ A block, a grown block's old bytes, an action's block or an epoch's records,
\ these at the arena's handle, their place unknown; `fill`: an id, 0 or the tag.
STRUCTURE piece DERIVE addr
   FIELD base ^u8
   FIELD len n
   FIELD most n                    \ the largest `len` since `born`
   FIELD fill n
   FIELD kind n
   FIELD owner n                   \ the node of the arena holding it
   FIELD born n
;STRUCTURE

STRUCTURE saved DERIVE addr
   FIELD owner n
   FIELD pos n
   FIELD born n
;STRUCTURE

\ A chain block's old bytes its move listed in arena `owner`.
STRUCTURE freed DERIVE addr
   FIELD base ^u8
   FIELD len n
   FIELD owner n
   FIELD born n
   FIELD taken n                   \ the stamp a request took any at, 0 if none
;STRUCTURE

0 constant K-BLOCK
1 constant K-COPY
2 constant K-ACTION
3 constant K-KEPT
4 cells constant ACTION-RECORD     \ the record an ALLOC-DISPOSE bumps
\ The places an epoch records: the 13 classes and OPEN, the open span.
14 constant CLASSES
\ A step changes at most four places: OPEN, the class of the span it opens,
\ the open span's rest's and a moved block's old bytes', or a growth's tail's.
4 constant STEP-KEPT

8 constant NODE-CAP
256 constant PIECE-CAP
64 constant SAVE-CAP
64 constant FREED-CAP              \ old bytes of moves past it go unknown
100 constant GO-ON                 \ a case's op list goes on with odds 99 in 100
500 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config

NODE-CAP TYPED-BUFFER NODES node
PIECE-CAP TYPED-BUFFER PIECES piece
SAVE-CAP TYPED-BUFFER SAVES saved
FREED-CAP TYPED-BUFFER FREED freed
PIECE-CAP TYPED-BUFFER RAN-IDS n   \ the ids the actions saw, in run order
PIECE-CAP TYPED-BUFFER WANT-IDS n  \ the ids the model expects, in order

variable PIECE-N
variable SAVE-N
variable FREED-N
variable RAN-N
variable WANT-N
variable CLOCK
variable NEXT-ID
variable NEXT-TAG
variable LAST-PEAK
variable BOUND                     \ the most PEAK may be
variable HEAD                      \ an empty arena's position: its record's bytes


: TICK ( -- n ) CLOCK @ 1+ dup CLOCK ! ;
: EXTENT ( n -- n ) CELL 1- + CELL negate and ;
: SPREAD ( n -- n ) $FF and $0101010101010101 * ;
: NEW-TAG ( -- u8 ) NEXT-TAG @ 255 mod 1+ dup NEXT-TAG ! >U8 ;
: ROOM? ( -- bool ) PIECE-N @ PIECE-CAP 1- < ;  \ a step adds two at most
: HANDLE ( n -- ^ARENA:arena ) NODES NODE-ARENA @ ;


\ A case's note names each op as it runs: `name node operands;`.
: SAY ( str -- ) PROP:NOTE ;
: SAY-N ( n -- ) s"  " SAY FMT:INT$ SAY ;
: SAID ( -- ) s" ; " SAY ;


: CELLS-HOLD? ( ^u8 n n -- bool )
   {: p:^ whole:n word:n :}
   whole 0 ?do
      p i + CELL-VIEW @ word <> if false unloop exit then
   CELL +loop true ;

: BYTES-HOLD? ( ^u8 n n n -- bool )
   {: p:^ from:n len:n tag:n :}
   len from ?do p i + c@ tag <> if false unloop exit then loop
   true ;


\ True when each of the `len` bytes at the cell-aligned `p` is `tag`.
: HOLDS? ( ^u8 n n -- bool )
   {: p:^ len:n tag:n :}
   len CELL / CELL * {: whole:n :}
   p whole tag SPREAD CELLS-HOLD?
   p whole len tag BYTES-HOLD? and ;

: ENDS? ( ^u8 n n -- bool )
   {: p:^ len:n tag:n :}
   p c@ tag =  p len + 1- c@ tag = and ;

: FILL-TAG ( ^u8 n u8 -- )
   {: p:^ len:n tag:u8 :}
   tag p len SPAN:MAKE SPAN:FILL ;


: ADD-PIECE ( ^u8 n n n n n -- )
   {: p:^ len:n tag:n kind:n k:n born:n :}
   PIECE-N @ PIECES {: r:^ :}
   p r PIECE-BASE !  len r PIECE-LEN !  len r PIECE-MOST !  tag r PIECE-FILL !
   kind r PIECE-KIND !  k r PIECE-OWNER !  born r PIECE-BORN !
   1 PIECE-N +! ;


: DROP-PIECE ( n -- )
   {: j:n :}
   -1 PIECE-N +!
   PIECE-N @ PIECES BYTE-VIEW j PIECES BYTE-VIEW
   PIECE-BYTES BYTE-COPY ;

: DROP-IF ( [ ^piece -- bool ] -- )
   {: test :}
   0 begin dup PIECE-N @ < while
      dup PIECES test execute if dup DROP-PIECE else 1+ then
   repeat drop ;


\ The index and stamp of the later of two, the first pair when -1 -1.
: LATER ( n n n n -- n n )
   {: best:n bb:n k:n kb:n :}
   kb bb > if k kb else best bb then ;

\ The newest piece the test answers true for, else -1.
: NEWEST-IF ( [ ^piece -- bool ] -- n )
   {: test :}
   -1 -1 PIECE-N @ 0 ?do
      i PIECES test execute if i dup PIECES PIECE-BORN @ LATER then
   loop drop ;


: COUNT-IF ( [ ^piece -- bool ] -- n )
   {: test :}
   0 PIECE-N @ 0 ?do i PIECES test execute if 1+ then loop ;

: NTH-IF ( n [ ^piece -- bool ] -- n )
   {: want:n test :}
   0 PIECE-N @ 0 ?do
      i PIECES test execute if
         dup want = if drop i unloop exit then 1+
      then
   loop drop -1 ;


\ True when node j is an open child of node k.
: KID? ( n n -- bool )
   {: j:n k:n :}
   j NODES {: r:^ :}
   r NODE-OPEN @ 0<>  r NODE-PARENT @ k = and ;

: NEWEST-KID ( n -- n )
   {: k:n :}
   -1 -1 NODE-CAP 0 ?do
      i k KID? if i dup NODES NODE-BORN @ LATER then
   loop drop ;


: KIDS ( n -- n )
   {: k:n :}
   0 NODE-CAP 0 ?do i k KID? if 1+ then loop ;

: NTH-KID ( n n -- n )
   {: k:n want:n :}
   0 NODE-CAP 0 ?do
      i k KID? if
         dup want = if drop i unloop exit then 1+
      then
   loop drop -1 ;


: AFTER? ( ^piece n n -- bool )
   {: r:^ k:n c:n :}
   r PIECE-OWNER @ k =  r PIECE-BORN @ c > and ;

: ACTION-OF? ( ^piece n n -- bool )
   {: r:^ k:n c:n :}
   r k c AFTER?  r PIECE-KIND @ K-ACTION = and ;

: BLOCK-OF? ( ^piece n -- bool )
   {: r:^ k:n :}
   r PIECE-OWNER @ k =  r PIECE-KIND @ K-BLOCK = and ;


: DROP-SAVE ( n -- )
   {: j:n :}
   -1 SAVE-N +!
   SAVE-N @ SAVES BYTE-VIEW j SAVES BYTE-VIEW
   SAVED-BYTES BYTE-COPY ;

: GONE? ( n n n -- bool )
   {: j:n k:n c:n :}
   j SAVES SAVED-OWNER @ k =  j SAVES SAVED-BORN @ c > and ;

: DROP-SAVES ( n n -- )
   {: k:n c:n :}
   0 begin dup SAVE-N @ < while
      dup k c GONE? if dup DROP-SAVE else 1+ then
   repeat drop ;


: DROP-FREED ( n -- )
   {: j:n :}
   -1 FREED-N +!
   FREED-N @ FREED BYTE-VIEW j FREED BYTE-VIEW
   FREED-BYTES BYTE-COPY ;

: DROP-FREED-IF ( [ ^freed -- bool ] -- )
   {: test :}
   0 begin dup FREED-N @ < while
      dup FREED test execute if dup DROP-FREED else 1+ then
   repeat drop ;

: FREED-OF? ( ^freed n -- bool )
   {: r:^ k:n :}
   r FREED-OWNER @ k = ;

: FREED-AFTER? ( ^freed n n -- bool )
   {: r:^ k:n c:n :}
   r k FREED-OF?  r FREED-BORN @ c > and ;

\ What arena k lists after a CUT to clock c: what it listed at c; after a
\ RESET or RELEASE, c -1, nothing.
: RELISTED ( n n -- )
   {: k:n c:n :}
   c 0< if [: k FREED-OF? ;] DROP-FREED-IF exit then
   [: k c FREED-AFTER? ;] DROP-FREED-IF
   FREED-N @ 0 ?do
      i FREED {: r:^freed :}
      r k FREED-OF?  r FREED-TAKEN @ c > and if 0 r FREED-TAKEN ! then
   loop ;


: WANT ( n -- )
   WANT-N @ dup PIECE-CAP < if WANT-IDS ! else 2drop then
   1 WANT-N +! ;

\ The action of every ALLOC-DISPOSE of MODEL: its block holds its id.
: RAN ( ^u8 -- )
   CELL-VIEW @ RAN-N @ dup PIECE-CAP < if RAN-IDS ! else 2drop then
   1 RAN-N +! ;

: CLOSE-NODE ( n -- ) 0 swap NODES NODE-OPEN ! ;


\ CUT of node k to clock c, or its RESET or RELEASE when c is -1: a RESET or
\ RELEASE ends the children newest first, their own first; then k's actions
\ after c run.
: SETTLE-MODEL ( n n -- )
   {: k:n c:n :}
   c 0< if
      begin k NEWEST-KID dup -1 <> while
         dup -1 RECURSE CLOSE-NODE
      repeat drop
   then
   begin [: k c ACTION-OF? ;] NEWEST-IF dup -1 <> while
      dup PIECES PIECE-FILL @ WANT DROP-PIECE
   repeat drop
   [: k c AFTER? ;] DROP-IF
   k c DROP-SAVES
   k c RELISTED ;


: OPEN-NODE ( ^ARENA:arena n n -- )
   {: a:^ j:n k:n :}
   j NODES {: r:^ :}
   a r NODE-ARENA !  k r NODE-PARENT !
   k 0< if 0 else k NODES NODE-DEPTH @ 1+ then r NODE-DEPTH !
   TICK r NODE-BORN !  1 r NODE-OPEN !  0 r NODE-KEPT ! ;


\ Arena k starts an epoch: the next change of each class bumps a record.
: UNKEPT ( n -- ) 0 swap NODES NODE-KEPT ! ;

: MARK-OF ( n -- n ) dup UNKEPT HANDLE ARENA:MARK ;

\ Counts the records arena k may bump in a step, until a CUT below this
\ stamp: the epoch's floor is at or above every mark since.
: COUNT-KEPT ( n -- )
   {: k:n :}
   k NODES NODE-KEPT @ {: had:n :}
   CLASSES had - STEP-KEPT min {: more:n :}
   more 0= if exit then
   had more + k NODES NODE-KEPT !
   k HANDLE BYTE-VIEW more KEPT-RECORD * 0 K-KEPT k TICK ADD-PIECE ;


\ The arena a step uses: from the root, each level down with even odds.
: IN-USE-FROM ( n -- n )
   {: k:n :}
   k KIDS {: many:n :}
   many 0=  2 PROP:RND% 0= or if k exit then
   k many PROP:RND% NTH-KID RECURSE ;

: IN-USE ( -- n ) 0 IN-USE-FROM ;


\ The largest size drawn: three of the largest chain chunk.
: MOST-SIZE ( -- n ) LARGEST 3 * ;

\ How many octaves 2^e to 2^(e+1) - 1 start at or below MOST-SIZE.
: OCTAVES ( -- n )
   0 begin 1 over lshift MOST-SIZE <= while 1+ repeat ;

\ A size in an octave drawn with even odds, at most MOST-SIZE.
: DRAW-SIZE ( -- n )
   1 OCTAVES PROP:RND% lshift {: low:n :}
   low low PROP:RND% + MOST-SIZE min ;


\ True when the `len` bytes at `p` and the `blen` at `b` share a byte.
: SHARE? ( ^u8 n ^u8 n -- bool )
   {: p:^ len:n b:^ blen:n :}
   p b blen + <  b p len + < and ;

: OVERLAPS? ( ^u8 n ^piece -- bool )
   {: p:^ len:n r:^ :}
   p len r PIECE-BASE @ r PIECE-LEN @ SHARE? ;

\ A block or an action's block, which the arena must keep apart.
: LIVE? ( ^piece -- bool )
   PIECE-KIND @ dup K-BLOCK = swap K-ACTION = or ;

: CLASH? ( ^u8 n n -- bool )
   {: p:^ len:n j:n :}
   j PIECES {: r:^piece :}
   r LIVE? if p len r OVERLAPS? else false then ;

\ The `len` bytes handed out at `p` are cell-aligned and share none with a
\ held piece but piece `self`, the one resized, -1 for none.
: CHECK-PLACED ( ^u8 n n -- )
   {: p:^ len:n self:n :}
   p ALIGNED? 0= if s" block not cell-aligned" PROP:FAIL then
   PIECE-N @ 0 ?do
      i self <> if
         p len i CLASH? if s" blocks overlap" PROP:FAIL then
      then
   loop ;


: CLASS ( n -- n ) leading-zeros 63 swap - ;
: CHAINED? ( ^u8 -- bool ) PTR>N LARGEST mod 0<> ;

: SHARES? ( ^freed ^u8 n -- bool )
   {: r:^ p:^ len:n :}
   p len r FREED-BASE @ r FREED-LEN @ SHARE? ;

\ Stamps the known spans the `len` bytes handed out at `p` take from, so a
\ CUT to a mark before the stamp knows them listed again.
: TAKEN ( ^u8 n -- )
   {: p:^ len:n :}
   TICK {: now:n :}
   FREED-N @ 0 ?do
      i FREED {: r:^freed :}
      r FREED-TAKEN @ 0=  r p len SHARES? and if now r FREED-TAKEN ! then
   loop ;

\ Knows the `len` bytes chain block `p` left in arena k listed when they are
\ LEAST-SPAN or more.
: FREE-OLD ( ^u8 n n -- )
   {: p:^ len:n k:n :}
   len LEAST-SPAN <  FREED-N @ FREED-CAP = or if exit then
   FREED-N @ FREED {: r:^freed :}
   p r FREED-BASE !  len r FREED-LEN !  k r FREED-OWNER !
   TICK r FREED-BORN !  0 r FREED-TAKEN !
   1 FREED-N +! ;

\ A span serving 2n bytes past its two cells is listed in class k with 2^k
\ at least n, ASK-CLASS's or above, whose every span holds n.
: TWICE? ( ^freed n n -- bool )
   {: r:^ k:n bytes:n :}
   r k FREED-OF?  r FREED-TAKEN @ 0= and
   r FREED-LEN @ LISTED - bytes 2 * >= and ;

\ True when arena k lists a known span serving twice `bytes`.
: SERVED? ( n n -- bool )
   {: k:n bytes:n :}
   FREED-N @ 0 ?do
      i FREED k bytes TWICE? if true unloop exit then
   loop false ;

\ Arena k's position when SERVED?, else -1: a MARK sets the floor a shrink at
\ the top stops at, so it is taken only then.
: TOP-IF ( n n -- n )
   {: k:n bytes:n :}
   k bytes SERVED? if k MARK-OF else -1 then ;

: TOP-STILL ( n n -- )
   {: k:n at:n :}
   at 0< if exit then
   k MARK-OF at - {: moved:n :}
   moved KEPT-RECORD <  moved KEPT-RECORD STEP-KEPT 1+ * >= or if
      s" moved " moved PROP:NOTE-N
      s" top moved off the step's records while a known span held the request"
      PROP:FAIL
   then ;

\ True when the `len` bytes a move left at `p` are listed: their second cell
\ holds their size.
: LEFT-LISTED? ( ^u8 n -- bool )
   {: p:^ len:n :}
   len LEAST-SPAN < if true exit then
   p CELL + CELL-VIEW @ len = ;


: ADD-BLOCK ( ^u8 n n -- )
   {: p:^ len:n k:n :}
   NEW-TAG {: tag:u8 :}
   p len tag FILL-TAG
   p len tag K-BLOCK k TICK ADD-PIECE ;

: STEP-ALLOC ( -- )
   ROOM? 0= if exit then
   IN-USE {: k:n :}
   DRAW-SIZE {: want:n :}
   s" alloc" SAY k SAY-N want SAY-N SAID
   k want EXTENT TOP-IF {: at:n :}
   k COUNT-KEPT
   k HANDLE want ARENA:ALLOC {: p:^ len:n :}
   k at TOP-STILL
   len want s" ALLOC length" PROP:AGREE
   p len 0 HOLDS? 0= if s" ALLOC bytes not zero" PROP:FAIL then
   p len -1 CHECK-PLACED
   p want EXTENT TAKEN
   p len k ADD-BLOCK ;


: CHOOSE-BLOCK ( n -- n )
   {: k:n :}
   2 PROP:RND% 0= if [: k BLOCK-OF? ;] NEWEST-IF exit then
   [: k BLOCK-OF? ;] COUNT-IF {: many:n :}
   many 0= if -1 exit then
   many PROP:RND% [: k BLOCK-OF? ;] NTH-IF ;


\ The kept bytes hold the old tag and the grown ones read zero.
: RESIZED? ( ^u8 n n n -- bool )
   {: q:^ old:n new:n tag:n :}
   q old new min tag HOLDS?
   new old <= if exit then
   q old + new old - 0 HOLDS? and ;

\ A grown block is stamped as made now, so a CUT below that drops it: the
\ arena undoes the growth, or keeps a block alone whole, unchecked.
: MOVED ( ^piece ^u8 n -- )
   {: r:^ q:^ new:n :}
   new r PIECE-LEN @ > if TICK r PIECE-BORN !  new r PIECE-MOST ! then
   q r PIECE-BASE !  new r PIECE-LEN !
   NEW-TAG {: tag:u8 :}
   tag r PIECE-FILL !  q new tag FILL-TAG ;


: RESIZE-PIECE ( n n -- )
   {: j:n k:n :}
   j PIECES {: r:^piece :}
   r PIECE-BASE @ r PIECE-LEN @ {: p:^ old:n :}
   DRAW-SIZE {: new:n :}
   s" resize" SAY k SAY-N old SAY-N new SAY-N SAID
   p CHAINED?  new EXTENT old EXTENT > and if k new EXTENT TOP-IF else -1 then
   {: at:n :}
   k COUNT-KEPT
   k HANDLE ARENA:ALLOCATOR p old new ALLOC:RESIZE {: q:^ len:n :}
   len new s" resize length" PROP:AGREE
   q old new r PIECE-FILL @ RESIZED? 0= if s" resize bytes" PROP:FAIL then
   q len j CHECK-PLACED
   \ A chain block moves by a request; one grown in place moves the position.
   q p <>  p CHAINED? and if
      k at TOP-STILL
      p old EXTENT LEFT-LISTED? 0= if
         s" moved block's old bytes not listed" PROP:FAIL
      then
      q new EXTENT TAKEN
      p old EXTENT k FREE-OLD
   then
   \ Old bytes count until a CUT below the old stamp, moved or grown in place,
   \ though a span may hand them out again or a block alone's be unmapped.
   new old > if p r PIECE-MOST @ 0 K-COPY k r PIECE-BORN @ ADD-PIECE then
   r q new MOVED ;

: STEP-RESIZE ( -- )
   ROOM? 0= if exit then
   IN-USE {: k:n :}
   k CHOOSE-BLOCK {: j:n :}
   j 0< if exit then
   j k RESIZE-PIECE ;


: STEP-MARK ( -- )
   SAVE-N @ SAVE-CAP < 0= if exit then
   IN-USE {: k:n :}
   SAVE-N @ SAVES {: m:^ :}
   k m SAVED-OWNER !  k MARK-OF m SAVED-POS !
   TICK m SAVED-BORN !  1 SAVE-N +!
   s" mark" SAY k SAY-N m SAVED-POS @ SAY-N SAID ;


: BLOCK? ( ^piece -- bool ) PIECE-KIND @ K-BLOCK = ;

: LOST ( ^piece -- )
   {: r:^ :}
   s" len " r PIECE-LEN @ PROP:NOTE-N  s" tag " r PIECE-FILL @ PROP:NOTE-N
   s" block bytes changed" PROP:FAIL ;


: TAGGED? ( ^piece bool -- bool )
   {: r:^ whole:bool :}
   r PIECE-BASE @ r PIECE-LEN @ r PIECE-FILL @
   whole if HOLDS? else ENDS? then ;

\ Each live block's ends hold its tag, or each of its bytes when `whole`.
: CHECK-BLOCKS ( bool -- )
   {: whole:bool :}
   PIECE-N @ 0 ?do
      i PIECES dup BLOCK? if
         dup whole TAGGED? if drop else LOST then
      else drop then
   loop ;

: SWEEP ( -- ) true CHECK-BLOCKS ;


\ CUT to a saved mark, of whichever arena it was taken in.
: STEP-CUT ( -- )
   SAVE-N @ 0= if exit then
   SAVE-N @ PROP:RND% SAVES {: m:^ :}
   m SAVED-OWNER @ m SAVED-POS @ m SAVED-BORN @ {: k:n pos:n c:n :}
   s" cut" SAY k SAY-N pos SAY-N SAID
   k c SETTLE-MODEL  k UNKEPT
   k HANDLE pos ARENA:CUT  SWEEP ;


: STEP-DISPOSE ( -- )
   ROOM? 0= if exit then
   IN-USE {: k:n :}
   s" dispose" SAY k SAY-N SAID
   k COUNT-KEPT
   k HANDLE CELL [: RAN ;] ARENA:ALLOC-DISPOSE {: p:^ len:n :}
   p len 0 HOLDS? 0= if s" ALLOC-DISPOSE bytes not zero" PROP:FAIL then
   p len -1 CHECK-PLACED
   1 NEXT-ID +!  NEXT-ID @ {: id:n :}
   id p CELL-VIEW !
   p len id K-ACTION k TICK ADD-PIECE ;


: FREE-NODE ( -- n )
   -1 NODE-CAP 1 ?do
      i NODES NODE-OPEN @ 0= if drop i unloop exit then
   loop ;

: STEP-KID ( -- )
   ROOM? 0= if exit then
   FREE-NODE {: j:n :}
   j 0< if exit then
   IN-USE {: k:n :}
   k NODES NODE-DEPTH @ 3 >= if exit then
   s" kid" SAY k SAY-N j SAY-N SAID
   k MARK-OF {: at:n :}
   k HANDLE ARENA:NEW-IN j k OPEN-NODE
   k MARK-OF at s" NEW-IN moved its parent's position" PROP:AGREE ;


\ RELEASE of an open child, when the node drawn is one.
: STEP-DROP-KID ( -- )
   NODE-CAP 1- PROP:RND% 1+ {: j:n :}
   j NODES NODE-OPEN @ 0= if exit then
   s" release" SAY j SAY-N SAID
   j -1 SETTLE-MODEL  j CLOSE-NODE
   j HANDLE ARENA:RELEASE  SWEEP ;

: STEP-RESET ( -- )
   IN-USE {: k:n :}
   s" reset" SAY k SAY-N SAID
   k -1 SETTLE-MODEL  k UNKEPT
   k HANDLE ARENA:RESET  SWEEP ;


\ The root closes before its RELEASE, so a NEW that throws leaves none open.
: STEP-RENEW ( -- )
   s" renew" SAY SAID
   0 -1 SETTLE-MODEL  0 CLOSE-NODE
   0 HANDLE ARENA:RELEASE
   ARENA:NEW 0 -1 OPEN-NODE
   0 LAST-PEAK !  0 BOUND ! ;

: ONE-STEP ( -- )
   1000 PROP:RND% {: r:n :}
   r 400 < if STEP-ALLOC exit then
   r 550 < if STEP-RESIZE exit then
   r 650 < if STEP-MARK exit then
   r 750 < if STEP-CUT exit then
   r 850 < if STEP-DISPOSE exit then
   r 920 < if STEP-KID exit then
   r 980 < if STEP-DROP-KID exit then
   r 995 < if STEP-RESET exit then
   STEP-RENEW ;


\ The actions the step ran are those the model expects, in its order.
: CHECK-RUNS ( -- )
   RAN-N @ WANT-N @ s" actions run" PROP:AGREE
   RAN-N @ WANT-N @ min PIECE-CAP min 0 ?do
      i RAN-IDS @ i WANT-IDS @ s" action run order" PROP:AGREE
   loop
   0 RAN-N !  0 WANT-N ! ;


: LIVE-IN ( ^piece -- n )
   {: r:^ :}
   r LIVE? if r PIECE-LEN @ EXTENT else 0 then ;

\ The bytes the live blocks under the root hold now.
: LIVE-BYTES ( -- n ) 0 PIECE-N @ 0 ?do i PIECES LIVE-IN + loop ;


\ A shrunk block counts at its largest size: only a shrink at the top gives
\ bytes back, and the model does not know the top.
: STUCK-IN ( ^piece -- n )
   {: r:^ :}
   r PIECE-MOST @ EXTENT
   r PIECE-KIND @ K-ACTION = if ACTION-RECORD + then ;

\ The bytes the arenas under the root cannot reuse before a CUT.
: STUCK-BYTES ( -- n ) 0 PIECE-N @ 0 ?do i PIECES STUCK-IN + loop ;

: OPEN-N ( -- n )
   0 NODE-CAP 0 ?do i NODES NODE-OPEN @ 0<> if 1+ then loop ;


\ Fails the case, noting PEAK and the value it was compared with.
: PEAK-FAIL ( n n str -- )
   {: peak:n limit:n what:str :}
   s" peak " peak PROP:NOTE-N  s" limit " limit PROP:NOTE-N
   what PROP:FAIL ;

: CHECK-PEAK ( -- )
   0 HANDLE ARENA:PEAK {: peak:n :}
   LIVE-BYTES {: held:n :}
   STUCK-BYTES 2 *  PIECE-N @ RECORD ALONE-RECORD 2 * + LISTED + * +
   OPEN-N LARGEST RECORD + HEAD @ + * +  BOUND @ max BOUND !
   peak LAST-PEAK @ < if peak LAST-PEAK @ s" PEAK fell" PEAK-FAIL then
   peak held < if peak held s" PEAK below held bytes" PEAK-FAIL then
   peak BOUND @ > if peak BOUND @ s" PEAK above bound" PEAK-FAIL then
   peak LAST-PEAK ! ;


: AFTER-STEP ( -- )
   CHECK-RUNS
   false CHECK-BLOCKS
   CHECK-PEAK ;

: START-WALK ( -- )
   0 PIECE-N !  0 SAVE-N !  0 FREED-N !  0 RAN-N !  0 WANT-N !  0 CLOCK !
   0 LAST-PEAK !  0 BOUND !  0 NEXT-ID !  0 NEXT-TAG !
   NODE-CAP 0 ?do i CLOSE-NODE loop
   ARENA:NEW 0 -1 OPEN-NODE ;


\ A case's op list stops at its first failed check: PROP:FAIL throws.
: WALK-STEPS ( -- )
   begin GO-ON PROP:MORE? while
      ONE-STEP AFTER-STEP
   repeat
   SWEEP ;

: END-WALK ( -- )
   0 NODES NODE-OPEN @ 0= if exit then
   0 -1 SETTLE-MODEL  0 CLOSE-NODE  0 HANDLE ARENA:RELEASE ;

\ The root's RELEASE ends every case, whether its steps return or throw.
: WALK-OK? ( -- bool )
   START-WALK
   [: WALK-STEPS ;] [: END-WALK ;] finally
   CHECK-RUNS true ;


\ 27. Random op lists, each checked against the model after every op.
: MODEL ( -- )
   s" model" T-LABEL
   ARENA:NEW dup ARENA:MARK HEAD !  ARENA:RELEASE
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   PROPERTY-RUN [: WALK-OK? ;] PROP:CHECK TTRUE ;

public

: RUN ( -- )
   T-RESET
   MANY RESET-ZEROES WITH-RELEASES ACTION-THROWS ACTION-TEXT
   EDGES EMPTY-ALLOC HELD HALTED RESIZES COPIES CUTS CUT-ACTION CUT-KEPT
   CUT-CHUNK CUT-START CUT-SHRUNK CUT-KIDS
   PEAKS FILLS LIMITS KID-LIMIT GROWTH ALONE GROWN-HOLDS CUT-CHUNKS
   RESIZE-CHUNK GIVEN-BACK SPARE-TAKEN SPARE-ZEROED SPARE-ENDS
   KID-INSIDE KID-TURNS CUT-UNMAPS SPAN-REUSE MARK-KEEPS SPANS-LISTED
   SPAN-OLDER FLOOR-LISTS CUT-CLEARS SPAN-CARVES SPAN-CLASSES SPAN-FITS
   ACTION-BIRTH CUT-RESTORES RESTORED-ZERO MARKS-APART LENDS-BOTH
   NESTED-KEPT REST-KEPT LOOK-AFTER-CUT LOOK-AFTER-CUTS RESET-FORGETS
   CUT-FLOOR ACTION-CUTS ACTION-IN-CUT CUT-UNBROKEN OPEN-RESTORES OPEN-IN-CUT
   OPEN-IN-RESET RENEW-THROWS FIT-BEHIND SHUT-THROWS FIT-THROWS MOVE-THROWS
   LONE-GROWS LONE-MOVES LONE-FREES LONE-CROSSES ALIGNED-MAPS MODEL T-REPORT ;

RUN

false [if] \ off until dot habu-add-the-checks-a49d054d
\ An arena that admits a zero, negative or overflowing size.
: EDGE-SIZES ( -- )
   s" edge sizes" T-LABEL
   ARENA:NEW {: a:^ :}
   [: a 0 ARENA:ALLOC 2drop ;] E-MEM-SIZE TTHROWSQ
   [: a -1 ARENA:ALLOC 2drop ;] E-MEM-SIZE TTHROWSQ
   [: a MEM-MAX-N ARENA:ALLOC 2drop ;] E-MEM-SIZE TTHROWSQ
   a ARENA:RELEASE ;
T-RESET EDGE-SIZES T-REPORT
[then]
;package
