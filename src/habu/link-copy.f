\ link-copy.f - the data a program reaches and the link's copy of the open
\ space: REACH-DATA marks the units and address entries a stripped program reads
\ and lays its data out; the copy is that data, its kept entries listed in cell
\ order. A machine's writer gives each kept cell its image value.
\
\ THE DATA A STRIPPED PROGRAM REACHES.
\ A stripped program keeps the extents of the build's data it reaches: unit b,
\ b < BUILT-EXTS-N, is BUILT-EXTS extent b; unit BUILT-EXTS-N the header data
\ [BASE, OPEN-DP); unit BUILT-EXTS-N + 1 the data no piece holds, the build
\ body's. A piece's extents tile its data but for the cell LAY sets apart
\ before its first laid text: no unit holds it, and a build whose cell holds an
\ address there is rejected with LINKER:E-ADDRESS. The header is live but for
\ its string bodies, and a header address cell is read once no piece stored it
\ or a reached one did: a piece is reached once one of its extents or records
\ is live, and an address a piece stored there is that piece's, as its object
\ carries it. The entry cell is read whatever stored it: it is the program's
\ root. APP-END's REAPER cell, which holds PROCESS:REAPER-ENTRY, is read only
\ once PROCESS:REAPER-START is live and no other read is left: a program that
\ links no REAPER-START never starts as a reaper. A read xt cell roots the code
\ it names and a read pointer cell makes its target's unit live. A data address
\ in a live record's range makes its unit live; a placed emission's other code
\ keeps none. An address where data ends lies in its extent, since no extent or
\ piece starts where the data before it ends. An address in an interned body or
\ its length cell keeps that body alone: a header body lies in the header, any
\ other in the piece that first interned it, and every later piece spelling it
\ shares it.
\
\ THE IMAGE'S DATA. A stripped program's is the header as the build left it, its
\ bodies the program does not keep zeroed; then the stored region, the segments
\ that hold a nonzero byte in the build (a live extent, a span of the live rest
\ unit, a kept body whose unit is dead); then the zero region, the segments that
\ hold none. A body goes with its length cell and the byte past it. The stored
\ region starts a slide past the first REGION-UP boundary after the header, the
\ zero region on the first one after the stored region. The slide is the offset
\ of an ELF carrier's first byte within its file page, 0 in any other image.
\ Each region lays its segments in build order, each at
\ the first offset past the one before that keeps its offset modulo a cell, so
\ an interior address keeps its meaning. An address where data ends lies in its
\ extent (above), so segments that touch may lie in different regions. The
\ alignment bytes no unit holds are not laid. An address cell not read and a
\ scratch cell hold zeros where they are laid, and the list names neither: a
\ scratch entry only tells a link to write its cell zero, which this copy has
\ done. The list lies in the band when it fits, else from the first cell past
\ the data, where the image's data then ends. An engine's is the space as is,
\ its list and header written as a stripped program's.

require src/core/exit-status.f
require src/lib/le.f
require src/lib/sort.f
require src/lib/vector.f
require src/lib/os-memory.f
require src/habu/layout.f
require src/habu/address-cells.f
require src/habu/intern.f
require src/compiler/native/emission.f
require src/compiler/native/shadow.f
require src/habu/linker.f
require src/habu/link-band.f
require src/compiler/target/model.f
require src/habu/link-code.f
require src/os/fixed-layout.f
require src/os/linux/elf.f

package LINKER
private
EXPORT XREF:XREF-PRIVATE-WL

DYNAMIC-BUFFER PIECE-REACHED n       \ 1 once BUILT file r's piece is reached
DYNAMIC-BUFFER UNIT-LIVE n           \ 1 once unit u is live
DYNAMIC-BUFFER CELL-UNIT n           \ address entry i's cell's unit
DYNAMIC-BUFFER CELL-READ n           \ 1 once address entry i is read
DYNAMIC-BUFFER CELL-OFF n            \ address entry i's cell's offset
DYNAMIC-BUFFER BY-OFF n              \ the address entries in offset order
\ UNIT-ENTRIES holds the address entries by unit, each unit's in offset order;
\ unit u's run starts at UNIT-AT slot u and ends at slot u + 1.
DYNAMIC-BUFFER UNIT-AT n
DYNAMIC-BUFFER UNIT-ENTRIES n
DYNAMIC-BUFFER UNIT-Q n              \ the units gone live, in order
variable UNIT-QN
variable UNIT-I                      \ UNIT-Q's next unit to read
DYNAMIC-BUFFER PIECE-Q n             \ the pieces reached, in order
variable PIECE-QN
variable PIECE-I                     \ PIECE-Q's next piece to read
variable REC-I                       \ LIVE-WORK's next record to read
DYNAMIC-BUFFER BY-START n            \ the BUILT files in data order
DYNAMIC-BUFFER HELD-BY n             \ BY-START's files holding data, in order
variable HELD-N
DYNAMIC-BUFFER BY-EXT n              \ the BUILT-EXTS extents in data order
variable CELLS-N                     \ the address entries UNITS saw
variable KEPT-N                      \ the address entries the program keeps
variable LIST-OFF                    \ the list's byte offset in the image's data
DYNAMIC-BUFFER STR-AT n              \ the build's string bodies, ascending
DYNAMIC-BUFFER STR-KEPT n            \ 1 once body k is kept
variable STR-N
\ LAY-DATA's segments, in build order: build start address, length,
\ image offset, and 1 when the build holds a nonzero byte there.
4 constant SEG-CELLS
DYNAMIC-BUFFER SEGS n
variable SEG-N
variable LAID-END                    \ where LAY-DATA lays next; then the laid length
variable STORED-START                \ the stored region's image offset
variable STORED-END                  \ the offset past its last laid byte
variable EXT-I                       \ BY-EXT's next extent to lay
variable BODY-I                      \ STR-AT's next body to lay
variable RUN-I                       \ the first SPACE-RUNS run a forward walk has not passed
variable WEAK-ENTRY                  \ APP-END's REAPER cell's address entry, -1 for none
variable WEAK-GUARD                  \ PROCESS:REAPER-START's shadow record, -1 for none

: HEADER-UNIT ( -- n ) BUILT-EXTS-N @ ;
: REST-UNIT ( -- n ) BUILT-EXTS-N @ 1 + ;
: UNIT-LIVE? ( n -- bool ) UNIT-LIVE @ 0<> ;


\ BUILT file r's data span, the data pointer as its piece starts and ends.
: PIECE-SPAN ( n -- n n )
   BUILT-AT BUILT-DP + {: at:^ :}
   at LE:U64@  at 8 + LE:U64@ ;


\ BUILT-EXTS extent b's data, the address it starts at and its length.
: EXT-SPAN ( n -- n n ) {: b:n :}  b 4 BUILT-EXT @  b 5 BUILT-EXT @ ;

\ BUILT file file's extent holding the byte at v, -1 for none.
: EXT-HOLDING ( n n -- n )
   {: v:n file:n :}
   v file ENTRY-EXT-OF {: b:n :}
   b 0< if -1 exit then
   b EXT-SPAN {: start:n len:n :}
   v start len + < if b else -1 then ;

\ The BUILT file whose data holds v, -1 for none: pieces' spans do not overlap,
\ so the last held span starting at or below v is the only candidate.
: PIECE-OF ( n -- n )
   {: v:n :}
   0 HELD-N @ [: HELD-BY @ PIECE-SPAN drop v <= ;] SORT:PARTITION-POINT
   1 - {: k:n :}
   k 0< if -1 exit then
   k HELD-BY @ {: file:n :}
   file PIECE-SPAN nip v > if file else -1 then ;

\ The unit holding the byte at data address v, -1 outside the space or in a
\ piece's alignment bytes.
: UNIT-OF ( n -- n )
   {: v:n :}
   v BASE@ - {: off:n :}
   off 0<  off SPACE-SIZE @ >= or if -1 exit then
   v OPEN-DP @ < if HEADER-UNIT exit then
   v PIECE-OF {: file:n :}
   file 0< if REST-UNIT else v file EXT-HOLDING then ;


: PIECE-REACH ( n -- )
   {: file:n :}
   file PIECE-REACHED @ 0<> if exit then
   1 file PIECE-REACHED !
   file PIECE-QN @ PIECE-Q !  1 PIECE-QN +! ;

: REACH-UNIT ( n -- )
   {: u:n :}
   u 0< if exit then
   u UNIT-LIVE? if exit then
   1 u UNIT-LIVE !
   u UNIT-QN @ UNIT-Q !  1 UNIT-QN +!
   u BUILT-EXTS-N @ < if u 0 BUILT-EXT @ PIECE-REACH then ;


: STR+ ( n -- )
   {: b:n :}
   STR-N @ 1 + STR-AT-RESERVE
   b STR-N @ STR-AT !  1 STR-N +! ;

: STRINGS ( -- )
   0 STR-N !  ['] STR+ INTERN:EACH-STRING
   STR-N @ {: n:n :}
   n 0 > if 0 STR-AT n [: < ;] SORT:SORT! then
   n STR-KEPT-RESERVE
   n 0 ?do 0 i STR-KEPT ! loop ;


\ The body whose bytes [b - CELL, b + its length], the byte past its text
\ included, hold data address v; -1 for none.
: STRING-OF ( n -- n )
   {: v:n :}
   0 STR-N @ [: STR-AT @ CELL - v <= ;] SORT:PARTITION-POINT
   1 - {: k:n :}
   k 0< if -1 exit then
   k STR-AT @ {: b:n :}
   v  b  b BODY-U 1 + +  < if k exit then
   -1 ;


\ Keeps the body holding data address v, true when one does.
: STR-KEEP ( n -- bool )
   STRING-OF {: k:n :}
   k 0< if false exit then
   1 k STR-KEPT !  true ;

: REACH-ADDRESS ( n -- )
   {: v:n :}
   v STR-KEEP if exit then
   v UNIT-OF REACH-UNIT ;


\ BY-START, and HELD-BY its files whose span holds a byte.
: SORT-PIECES ( -- )
   BUILT-N {: n:n :}
   n BY-START-RESERVE
   n 0 ?do i i BY-START ! loop
   n 0 > if
      0 BY-START n [: swap PIECE-SPAN drop swap PIECE-SPAN drop < ;] SORT:SORT!
   then
   n HELD-BY-RESERVE  0 HELD-N !
   n 0 ?do
      i BY-START @ {: file:n :}
      file PIECE-SPAN < if  file HELD-N @ HELD-BY !  1 HELD-N +!  then
   loop ;

\ UNIT-AT slot u + 1 counts unit u's address entries.
: COUNT-ENTRIES ( n -- )
   {: units:n :}
   units 1 + UNIT-AT-RESERVE
   units 1 + 0 ?do 0 i UNIT-AT ! loop
   CELLS-N @ 0 ?do
      i CELL-UNIT @ {: u:n :}
      u 0 >= if 1 u 1 + UNIT-AT +! then
   loop ;

\ Each count summed with those before it: slot u is unit u's first slot.
: SUM-COUNTS ( n -- )
   {: units:n :}
   units 0 ?do  i UNIT-AT @  i 1 + UNIT-AT +!  loop ;

\ Each address entry in offset order at its unit's next slot, which leaves
\ slot u where unit u's entries end.
: PLACE-ENTRIES ( -- )
   CELLS-N @ UNIT-ENTRIES-RESERVE
   CELLS-N @ 0 ?do
      i BY-OFF @ {: k:n :}
      k CELL-UNIT @ {: u:n :}
      u 0 >= if  k u UNIT-AT @ UNIT-ENTRIES !  1 u UNIT-AT +!  then
   loop ;

\ Each end moved up a slot, so slot u is unit u's first slot again.
: SHIFT-STARTS ( n -- )
   {: units:n :}
   units 0 ?do  units i - 1 - UNIT-AT @  units i - UNIT-AT !  loop
   0 0 UNIT-AT ! ;

\ UNIT-ENTRIES from BY-OFF: each unit's entries, counted, then placed past the
\ units before it.
: BUCKETS ( n -- )
   {: units:n :}
   units COUNT-ENTRIES  units SUM-COUNTS
   PLACE-ENTRIES  units SHIFT-STARTS ;

\ Each address entry's cell's unit and UNIT-ENTRIES; no unit live, no piece
\ reached.
: UNITS ( -- )
   SORT-PIECES
   BUILT-N PIECE-REACHED-RESERVE
   BUILT-N PIECE-Q-RESERVE  0 PIECE-QN !
   BUILT-N 0 ?do 0 i PIECE-REACHED ! loop
   BUILT-EXTS-N @ 2 + {: units:n :}
   units UNIT-LIVE-RESERVE
   units UNIT-Q-RESERVE  0 UNIT-QN !
   units 0 ?do 0 i UNIT-LIVE ! loop
   CELL-ENTRIES {: entries:^ count:n :}
   count CELLS-N !
   count CELL-UNIT-RESERVE  count CELL-READ-RESERVE  count CELL-OFF-RESERVE
   count 0 ?do
      entries i cells + @ ENTRY-OFF {: off:n :}
      off i CELL-OFF !
      off BASE@ + UNIT-OF  i CELL-UNIT !
      0 i CELL-READ !
   loop
   count BY-OFF-RESERVE
   count 0 ?do i i BY-OFF ! loop
   count 0 > if
      0 BY-OFF count [: swap CELL-OFF @ swap CELL-OFF @ < ;] SORT:SORT!
   then
   units BUCKETS ;


: READ-ENTRY ( n -- )
   {: entry:n :}
   entry SCRATCH-ENTRY? if exit then
   entry CELL-VALUE {: v:n :}
   v 0= if exit then
   entry DATA-ENTRY? if v REACH-ADDRESS exit then
   v ROOT ;

\ Whether a reached piece stored into header cell off; whether any piece did.
: STORED-LIVE? ( n -- bool )
   {: off:n :}
   HSTORES-N @ 0 ?do
      i HSTORE-AT @ off = if
         i HSTORE-ENTRY @ PIECE-REACHED @ 0<> if true unloop exit then
      then
   loop
   false ;

: STORED? ( n -- bool )
   {: off:n :}
   HSTORES-N @ 0 ?do i HSTORE-AT @ off = if true unloop exit then loop
   false ;


: ENTRY-LIVE? ( n n -- bool )
   {: i:n entry:n :}
   i WEAK-ENTRY @ = if false exit then
   i CELL-UNIT @ {: u:n :}
   u UNIT-LIVE? 0= if false exit then
   u HEADER-UNIT <> if true exit then
   entry ENTRY-OFF {: off:n :}
   off APP-ENTRY:XT-CELL = if true exit then
   off STORED? 0= if true exit then
   off STORED-LIVE? ;

\ Unit u's entries not yet read that are live, each read. A unit's entries are
\ read in offset order: a cold build lists them in mark order and an object in
\ extent order.
: READ-UNIT ( n -- )
   {: u:n :}
   CELL-ENTRIES {: entries:^ count:n :}
   count CELLS-N @ <> if E-COMP-STATE throw then
   u 1 + UNIT-AT @  u UNIT-AT @ ?do
      i UNIT-ENTRIES @ {: k:n :}
      entries k cells + @ {: entry:n :}
      k CELL-READ @ 0= if
         k entry ENTRY-LIVE? if  1 k CELL-READ !  entry READ-ENTRY  then
      then
   loop ;

\ A reached piece may make header cells it stored live (STORED-LIVE?).
: READ-STORED ( n -- )
   {: file:n :}
   HSTORES-N @ 0 ?do
      i HSTORE-ENTRY @ file = if  HEADER-UNIT READ-UNIT  unloop exit  then
   loop ;


\ The shadow record of package p's public word w, -1 for none.
: PUBLIC-REC ( str str -- n )
   {: p:str w:str :}
   p BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF -1 exit ENDOF
      some OF ENDOF
   ;MATCH {: pkg:^ :}
   w pkg XREF-PKG-PUBLIC CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF -1 ENDOF
      some OF XREF-START REC-AT ENDOF
   ;MATCH ;

\ The address entry of the first data address package p's private word w's
\ code holds, -1 for none.
: PRIVATE-ENTRY ( str str -- n )
   {: p:str w:str :}
   p XREF-PRIVATE-WL {: wid:n :}
   wid 0= if -1 exit then
   w wid CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF -1 exit ENDOF
      some OF ENDOF
   ;MATCH XREF-START REC-AT {: r:n :}
   r 0< if -1 exit then
   r NSHADOW:ENTRY@ 0<> if -1 exit then
   r NSHADOW:EMISSION@ EM-DATA {: a:n :}
   a 0< if -1 exit then
   a BASE@ - {: off:n :}
   CELLS-N @ 0 ?do i CELL-OFF @ off = if i unloop exit then loop
   -1 ;

: WEAK-FIND ( -- )
   s" PROCESS" s" REAPER-START" PUBLIC-REC {: g:n :}
   g WEAK-GUARD !
   g 0< if -1 else s" APP-END" s" REAPER" PRIVATE-ENTRY then WEAK-ENTRY ! ;

\ The REAPER cell read, true, once its unit and REAPER-START are live.
: WEAK-WORK ( -- bool )
   WEAK-ENTRY @ {: k:n :}
   WEAK-GUARD @ {: g:n :}
   k 0< if false exit then
   k CELL-READ @ 0<> if false exit then
   k CELL-UNIT @ UNIT-LIVE? 0= if false exit then
   g LIVE @ 0= if false exit then
   1 k CELL-READ !
   CELL-ENTRIES drop k cells + @ READ-ENTRY  true ;


\ Each data address emission e holds at an offset in [from, to), handed to visit.
: EACH-DATA ( n n n [ n -- ] -- )
   {: e:n from:n to:n visit :}
   e NSHADOW:ADDR-SITES 0 ?do
      e i NSHADOW:ADDR-SITE-KIND@ NEMIT:ADDR-DATA = if
         e i NSHADOW:ADDR-SITE@ {: at:n :}
         at from >=  at to < and if
            e i SITE-VALUE visit execute
         then
      then
   loop ;

\ Live record r's data addresses, in its range, and its piece reached.
: READ-REC ( n -- )
   {: r:n :}
   r NSHADOW:EMISSION@  r NSHADOW:ENTRY@  r RANGE-END
   ['] REACH-ADDRESS EACH-DATA
   r NSHADOW:RECORD@ REC-BUILT@ if PIECE-REACH else drop then ;


\ The build's DP, where the space's data ends.
: SPACE-END ( -- n ) SPACE-DATA STR:LEN BASE@ + ;

: SEG ( n n -- ^n ) swap SEG-CELLS * + SEGS ;

\ After the last store into the space before a walk of its runs.
: TAKE-RUNS ( -- )
   SPACE-RUNS RUNS@ {: v:^ :}
   v 0 VEC:RESIZE
   0 SPACE-BYTES  SPACE-END BASE@ -  v OS-MEMORY:TOUCHED+
   0 RUN-I ! ;

\ Run k's part of the offsets [from, to).
: CLIP ( n n n -- n n )
   {: k:n from:n to:n :}
   SPACE-RUNS RUNS@ k RUN@ {: a:n b:n :}
   a from max  b to min ;

\ The len bytes at build address start as the next segment, laid later.
: SEG+ ( n n -- )
   {: start:n len:n :}
   len 0= if exit then
   SEG-N @ {: s:n :}
   s 1 + SEG-CELLS * SEGS-RESERVE
   start s 0 SEG !  len s 1 SEG !  0 s 2 SEG !
   start len  SPACE-RUNS RUNS@ RUN-I BASE@  ZEROS? if 0 else 1 then  s 3 SEG !
   1 SEG-N +! ;

\ BUILT-EXTS extent b, laid when live.
: LAY-EXT ( n -- )
   {: b:n :}
   b UNIT-LIVE? if b EXT-SPAN SEG+ then ;

\ Whether body k is laid as its own segment: kept, its length cell past the
\ header and its unit dead.
: LAID? ( n -- bool )
   {: k:n :}
   k STR-KEPT @ 0= if false exit then
   k STR-AT @ CELL - {: at:n :}
   at OPEN-DP @ < if false exit then
   at UNIT-OF {: u:n :}
   u 0< if true exit then
   u UNIT-LIVE? 0= ;

\ Body k's length cell, its bytes and the byte past them.
: LAY-BODY ( n -- )
   STR-AT @ {: b:n :}
   b CELL -  CELL b BODY-U + 1 +  SEG+ ;

\ Each body not yet passed whose length cell starts below v, laid when LAID?.
: BODIES-BELOW ( n -- )
   {: v:n :}
   begin
      BODY-I @ STR-N @ < if BODY-I @ STR-AT @ CELL - v < else false then
   while
      BODY-I @ LAID? if BODY-I @ LAY-BODY then  1 BODY-I +!
   repeat ;

\ Each extent and body not yet passed that starts below v, in data order.
: LAY-BELOW ( n -- )
   {: v:n :}
   begin
      EXT-I @ BUILT-EXTS-N @ < if EXT-I @ BY-EXT @ EXT-SPAN drop v < else false then
   while
      EXT-I @ BY-EXT @ {: b:n :}
      b EXT-SPAN drop BODIES-BELOW  b LAY-EXT  1 EXT-I +!
   repeat
   v BODIES-BELOW ;

: SORT-EXTS ( -- )
   BUILT-EXTS-N @ {: n:n :}
   n BY-EXT-RESERVE
   n 0 ?do i i BY-EXT ! loop
   n 0 > if 0 BY-EXT n [: swap EXT-SPAN drop swap EXT-SPAN drop < ;] SORT:SORT! then ;

\ The segments from OPEN-DP in data order: the live extents, the bodies LAID?
\ keeps and, when the rest unit is live, each span no piece holds.
: LAY-UNITS ( -- )
   TAKE-RUNS  SORT-EXTS
   0 SEG-N !  0 EXT-I !  0 BODY-I !
   REST-UNIT UNIT-LIVE? {: rest:bool :}
   OPEN-DP @
   BUILT-N 0 ?do
      {: at:n :}
      i BY-START @ PIECE-SPAN {: from:n to:n :}
      at LAY-BELOW
      rest  from at >  and if at  from at -  SEG+ then
      at to max
   loop
   {: last:n :}
   last LAY-BELOW
   rest  SPACE-END last >  and if last  SPACE-END last -  SEG+ then
   SPACE-END LAY-BELOW ;

: ELF? ( -- bool )
   TARGET @ RTARGET:IMAGE@  RTARGET-IMAGE:ELF RTARGET-IMAGE:EQ ;

: PE? ( -- bool ) TARGET @ RTARGET:IMAGE@ RTARGET-IMAGE:PE RTARGET-IMAGE:EQ ;

\ An ELF image's page, the largest its machine's kernels have: a move of the
\ stored region replaces no kernel page of another region on any of them.
: PAGE-BYTES ( -- n ) TARGET @ RTARGET:ARCH@ ELF:PAGE-BYTES ;

\ Image offset n rounded up to a region's start: in an ELF image a page, so no
\ page holds bytes of two regions; in any other a cell.
: REGION-UP ( n -- n )
   ELF? if PAGE-BYTES else CELL then {: a:n :}
   a 1- +  a negate and ;

: REACH-REJECT ( n n -- )
   {: v:n off:n :}
   s" E-LINK-DATA-REACH" REJECTION:OPEN
   s" the data address " REJECTION:EMIT-STR  v REJECTION:EMIT-N
   s"  is laid at image offset " REJECTION:EMIT-STR  off REJECTION:EMIT-N
   s" , past the two-word address form its code holds" REJECTION:EMIT-STR
   REJECTION:HELP
   s" keep the program's data under " REJECTION:EMIT-STR
   FIXED-LAYOUT:DATA-LOW REJECTION:EMIT-N  s"  bytes" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Rejects segment s when an address in it below DATA-LOW from hb's data, which
\ code holds in the two-word form, is laid at image offset DATA-LOW or past.
: REACH-CK ( n -- )
   {: s:n :}
   ELF? PE? or 0= if exit then
   s 0 SEG @ {: start:n :}
   start s 1 SEG @ +  DATA-N FIXED-LAYOUT:DATA-LOW + 1-  min {: top:n :}
   top start < if exit then
   top start -  s 2 SEG @ + {: off:n :}
   off FIXED-LAYOUT:DATA-LOW >= if top off REACH-REJECT then ;

\ Segment s laid at the first offset from LAID-END that keeps its offset
\ modulo a cell.
: LAY-SEG ( n -- )
   {: s:n :}
   LAID-END @ {: at:n :}
   s 0 SEG @ BASE@ -  at -  CELL 1- and  at + {: img:n :}
   img s 2 SEG !
   img s 1 SEG @ + LAID-END !
   s REACH-CK ;

\ From LAID-END, each segment whose nonzero flag is f.
: LAY-REGION ( n -- )
   {: f:n :}
   SEG-N @ 0 ?do i 3 SEG @ f = if i LAY-SEG then loop ;

\ The stored region slid by n bytes, then the zero region; a second call lays
\ the segments again.
: LAY-REGIONS ( n -- )
   {: slide:n :}
   OPEN-DP @ BASE@ - REGION-UP  slide +  dup STORED-START !  LAID-END !
   1 LAY-REGION
   LAID-END @ STORED-END !
   LAID-END @ REGION-UP LAID-END !
   0 LAY-REGION ;

\ A stripped program's image data: the header, the stored region, then the
\ zero region.
: LAY-DATA ( -- )
   LAY-UNITS
   0 LAY-REGIONS ;


\ One queued read; false when none is left.
: WORK ( -- bool )
   UNIT-I @ UNIT-QN @ < if
      UNIT-I @ UNIT-Q @  1 UNIT-I +!  READ-UNIT true exit
   then
   PIECE-I @ PIECE-QN @ < if
      PIECE-I @ PIECE-Q @  1 PIECE-I +!  READ-STORED true exit
   then
   REC-I @ LIVE-COUNT @ < if
      REC-I @ LIVE-WORK @  1 REC-I +!  READ-REC true exit
   then
   false ;

\ The units the program reaches from the header. Reads only add to what
\ is live, so their order changes only which rejection the link reports.
: REACH-DATA ( -- )
   UNITS  STRINGS  WEAK-FIND
   0 UNIT-I !  0 PIECE-I !  0 REC-I !
   HEADER-UNIT REACH-UNIT
   begin WORK if false else WEAK-WORK 0= then until
   ENGINE? @ 0= if LAY-DATA then ;


: DATA-LEN ( -- n )
   ENGINE? @ if SPACE-DATA STR:LEN exit then
   LAID-END @ ;

: IN-BAND? ( -- bool ) KEPT-N @ ADDRESS-CELLS:BOOT-CAP <= ;

: DATA-IMAGE-LEN ( -- n )
   IN-BAND? if DATA-LEN exit then
   LIST-OFF @  KEPT-N @ cells + ;

\ The segment holding the byte at v or ending at it, -1 for none.
: SEG-OF ( n -- n )
   {: v:n :}
   0 SEG-N @ [: 0 SEG @ v <= ;] SORT:PARTITION-POINT
   1 - {: s:n :}
   s 0< if -1 exit then
   s 0 SEG @  s 1 SEG @ +  v >= if s else -1 then ;

\ Host address v's offset in a stripped program's image data; past the
\ space's end, the profiler band and ceiling stay where they are.
: LAID-OFFSET ( n -- n )
   {: v:n :}
   v SEG-OF {: s:n :}
   s 0 >= if s 2 SEG @  v +  s 0 SEG @ - exit then
   v OPEN-DP @ < if v BASE@ - exit then
   SPACE-END {: end:n :}
   v end = if LAID-END @ exit then
   v end > if v BASE@ - exit then
   s" E-LINK-DATA-POINTER" REJECTION:OPEN
   s" the data address " REJECTION:EMIT-STR  v REJECTION:EMIT-N
   s"  lies in no data the program keeps" REJECTION:EMIT-STR
   REJECTION:HELP
   s" point into the data a variable, buffer or allot made, never at the bytes between"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ A host address in the open space as its offset in the image's data: an
\ engine's from the space's start.
: DATA-OFFSET ( n -- n )
   {: v:n :}
   v BASE@ - {: off:n :}
   off 0<  off SPACE-SIZE @ >=  or if
      s" E-LINK-DATA-POINTER" REJECTION:OPEN
      s" the data address " REJECTION:EMIT-STR  v REJECTION:EMIT-N
      s"  lies outside the build's space" REJECTION:EMIT-STR
      REJECTION:HELP
      s" store in a DATA pointer cell only 0 or an address in the data the build allots"
      REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:STOP
   then
   ENGINE? @ if off exit then
   v LAID-OFFSET ;

\ Address entry n's cell's offset in the image, and the entry with that offset.
: IMAGE-OFF ( n -- n ) ENTRY-OFF BASE@ + DATA-OFFSET ;
: IMAGE-ENTRY ( n -- n )
   dup RELOC:XTCELL-OFF-MASK invert and  swap IMAGE-OFF or ;


: ENTRY-KEPT? ( n -- bool )
   {: i:n :}
   ENGINE? @ if true exit then
   i CELL-READ @ 0= if false exit then
   CELL-ENTRIES drop i cells + @ SCRATCH-ENTRY? 0= ;

\ The address entries the program keeps, and where their list lies.
: PLACE-LIST ( -- )
   0  CELL-ENTRIES nip 0 ?do i ENTRY-KEPT? if 1 + then loop  KEPT-N !
   DATA-LEN CELL 1- +  CELL negate and
   IN-BAND? if drop ADDRESS-CELLS:BOOT-OFF then
   LIST-OFF ! ;

: CELL-FITS ( n -- )
   {: off:n :}
   DATA-LEN {: len:n :}
   off CELL + len > if
      s" E-LINK-DATA-CELL" REJECTION:OPEN
      s" the declared cell at offset " REJECTION:EMIT-STR  off REJECTION:EMIT-N
      s"  lies past the program's " REJECTION:EMIT-STR  len REJECTION:EMIT-N
      s"  bytes of data" REJECTION:EMIT-STR
      REJECTION:HELP
      s" declare an address cell only in data the build allotted, below `here`"
      REJECTION:EMIT-STR
      EXIT-STATUS:REJECTED REJECTION:STOP
   then ;

: EACH-KEPT ( [ n -- ] -- )
   {: visit :}
   CELL-ENTRIES {: entries:^ count:n :}
   count 0 ?do i ENTRY-KEPT? if entries i cells + @ visit execute then loop ;


: COPY-N ( -- n ) DATA-IMAGE-LEN CELL 1- + CELL / ;
: COPY-AT ( n -- ^u8 ) 0 COPY-CELLS BYTE-VIEW swap + ;

\ The space's bytes [lo, hi) at the image offset at plus their distance
\ past from.
: COPY-PART ( n n n n -- )
   {: from:n at:n lo:n hi:n :}
   lo SPACE-BYTES  lo from - at + COPY-AT  hi lo - BYTE-COPY ;

\ The space's u bytes from offset from at image offset at, their touched
\ runs only; the copy reads zero elsewhere.
: COPY-BYTES-AT ( n n n -- )
   {: from:n at:n u:n :}
   from u + {: to:n :}
   SPACE-RUNS RUNS@ {: v:^ :}
   v RUNS-N  v RUN-I from RUN-PAST ?do
      v i RUN@ drop to >= if unloop exit then
      from at  i from to CLIP  COPY-PART
   loop ;

: COPY-SPACE ( -- )
   0 0  SPACE-DATA STR:LEN  COPY-BYTES-AT ;

\ The header and each segment.
: COPY-LAID ( -- )
   0 0  OPEN-DP @ BASE@ -  COPY-BYTES-AT
   SEG-N @ 0 ?do  i 0 SEG @ BASE@ -  i 2 SEG @  i 1 SEG @  COPY-BYTES-AT  loop ;

\ A fresh COPY-CELLS reads zero.
: FILL-COPY ( -- )
   COPY-CELLS-RELEASE  COPY-N COPY-CELLS-RESERVE  TAKE-RUNS
   ENGINE? @ if COPY-SPACE exit then
   COPY-LAID ;


\ The copy's bytes [from, to), as offsets from the space, zeroed.
: ZERO-COPY ( n n -- )
   {: from:n to:n :}
   to from ?do 0 i COPY-AT c! loop ;

\ Each body in the header the program does not keep zeroed, its length cell
\ with it.
: CUT-HEADER-STRINGS ( -- )
   STR-N @ 0 ?do
      i STR-AT @ {: b:n :}
      b CELL - {: at:n :}
      at BASE@ -  {: from:n :}
      from 0 >=  at OPEN-DP @ <  and  i STR-KEPT @ 0=  and if
         from  from CELL + b BODY-U +  ZERO-COPY
      then
   loop ;


\ The entry list's cell index in the copy.
: LIST-AT ( -- n ) LIST-OFF @ CELL / ;

\ Whether address entry i's cell lies in a live unit, whose bytes the image lays.
: CELL-LAID? ( n -- bool )
   CELL-UNIT @ {: u:n :}
   u 0< if false exit then
   u UNIT-LIVE? ;

\ The copy's header field at byte offset off from the count holds v.
: HEADER-FIELD! ( n n -- )
   RELOC:XTCELL-N-CELL + COPY-AT LE:U64! ;

\ The copy's header names the list, mode 0. Past the band its cap is its count, so
\ the target's next mark grows the table into a mapping rather than into the DP
\ after the list.
: COPY-HEADER ( -- )
   KEPT-N @ 0 HEADER-FIELD!
   LIST-OFF @ ADDRESS-CELLS:BASE-FIELD HEADER-FIELD!
   IN-BAND? if ADDRESS-CELLS:BOOT-CAP else KEPT-N @ then
   ADDRESS-CELLS:CAP-FIELD HEADER-FIELD!
   0 ADDRESS-CELLS:MODE-FIELD HEADER-FIELD! ;

\ The cell of the entry holds 0 in the copy.
: ZERO-CELL ( n -- )
   IMAGE-OFF {: off:n :}
   off CELL-FITS
   0 off COPY-AT LE:U64! ;

\ The copy lists only the kept entries, at their image offsets; a dropped entry's laid
\ cell holds 0.
: KEEP-LIST ( -- )
   ADDRESS-CELLS:BOOT-OFF RELOC:XTCELL-END ZERO-COPY
   LIST-AT
   CELL-ENTRIES {: entries:^ count:n :}
   count 0 ?do
      entries i cells + @ {: entry:n :}
      i ENTRY-KEPT? if
         entry IMAGE-ENTRY over COPY-CELLS !  1 +
      else
         i CELL-LAID? if entry ZERO-CELL then
      then
   loop
   drop  COPY-HEADER ;


\ The copy's entries in cell order, not the build's mark order: the target's first
\ MARK rebuilds the index HEADER-CELLS zeroes.
: SORT-ENTRIES ( -- )
   LIST-AT {: at:n :}
   RELOC:XTCELL-N-CELL COPY-AT LE:U64@ {: n:n :}
   n 0 > if at COPY-CELLS n [: ENTRY-OFF swap ENTRY-OFF swap < ;] SORT:SORT! then ;


: KEPT-COPY ( -- )
   PLACE-LIST FILL-COPY
   ENGINE? @ 0= if CUT-HEADER-STRINGS then
   KEEP-LIST SORT-ENTRIES ;

\ A wordlist id holds only in the process that made it. An object names none:
\ the shift probe moves no object cell by a wordlist id.

\ The first id the build minted after its global and namespace.
: FIRST-WID ( -- n ) BOOT:GLOBAL-WL  BOOT:NAMESPACE-WL negate  max 1 + ;

\ Build record r names wordlist wid, which the build did not make: the target
\ cannot number it. The linker holds no source place, so the record is unplaced.
: BAD-WID ( n n -- )
   {: wid:n r:n :}
   r XREF-REC XREF-NAME$ {: name:str :}
   s" E-LINK-WORDLIST" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s" ` names wordlist " REJECTION:EMIT-STR  wid REJECTION:EMIT-N
   s" , which the build did not make, so the target cannot number it" REJECTION:EMIT-STR
   REJECTION:HELP
   s" define `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s" ` in a wordlist the build makes: its global wordlist, a package it declares or one `wordlist` answers"
   REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Build record r's wordlist id wid as the target numbers it.
: WID-MAP ( n n -- n )
   {: wid:n r:n :}
   wid BOOT:GLOBAL-WL = if 0 exit then
   wid BOOT:NAMESPACE-WL = if WL:NAMESPACE exit then
   wid 0 >=  wid FIRST-DYNAMIC-WID < and if wid exit then
   wid XREF:RETIRED-WL? if wid exit then
   wid FIRST-WID >=  wid WIDN-CELL HOST@ < and if FIRST-DYNAMIC-WID wid + FIRST-WID - exit then
   wid r BAD-WID ;


\ Build record r's source when r is an alias but not of a does> clause, else -1; an owned
\ primitive's record has a facts text, an alias none. Asked in index order from SHADOW-AT 0.
: EXPORT-SOURCE ( n -- n )
   {: r:n :}
   r XREF-REC {: rec:^ :}
   rec CK-REC-FACTS-SLOT XREF-CELL@ 0<> if -1 exit then
   r SHADOW-ENTRY  rec XREF-WORDLIST  KIND  KIND-ALIAS <> if -1 exit then
   r SAME-START {: src:n :}
   src 0 < if -1 exit then
   src 1 - XREF-DOES-COMPANION? if -1 exit then
   src ;

;package
