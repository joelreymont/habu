\ intern.f - the permanent address of a string literal's bytes; equal bodies
\ within a segment share one. Bodies live in DATA, since a DATA address means the
\ same after a snapshot restore and an mmap one does not. Tier 0 interns
\ through STRING. A build's data space keeps its strings at `here`.
\
\ A segment is an owner record, its offset and length tables and an arena. The
\ store opens the next segment at `here` when the last cannot take a body, and a
\ capture opens one before its window's source. A body larger than an arena gets
\ a segment whose arena is its own size. A body interned again after its segment
\ filled is copied into the next one.

require src/lib/prelude.f
require src/lib/error.f
require src/lib/string.f
require src/habu/layout.f
require src/habu/data-floor.f
require src/habu/intern-table.f
require src/habu/fnv.f

package INTERN
private

\ ---- the store ---------------------------------------------------------------
$80000 constant ARENA-CAP            \ 512 KB of bodies, unless one body is larger
8192 constant BODIES-MAX             \ distinct bodies per segment
BODIES-MAX 2 * constant SLOTS        \ a power of two

3 cells constant OWNER-BYTES

\ The arena field holds the arena's distance from the field, not an address: a
\ native build moves the captured window as one block and relocates no raw
\ cell, and a rewind of DATA has no pointer mark to drop.
: ARENA-FIELD ( ^u8 -- ^n ) CELL-VIEW ;
: BODIES-FIELD ( ^u8 -- ^n ) 1 cells + CELL-VIEW ;
: USED-FIELD ( ^u8 -- ^n ) 2 cells + CELL-VIEW ;
: OFFSETS ( ^u8 -- ^n ) OWNER-BYTES + CELL-VIEW ;
: LENGTHS ( ^u8 -- ^n ) OFFSETS BODIES-MAX cells + ;

: LINK@ ( ^n -- ^u8 ) {: cell:^ :}
   cell BYTE-VIEW cell @ + ;

: LINK! ( ^u8 ^n -- ) {: target:^ cell:^ :}
   target PTR>N cell PTR>N - cell ! ;

: ARENA@ ( ^u8 -- ^u8 ) ARENA-FIELD LINK@ ;

BODIES-MAX cells 2 * OWNER-BYTES + constant OWNER-SIZE

: CLEAR-CELLS ( SPAN:span<u8> -- )
   span> {: buf:^ bytes:n :}
   bytes CELL / 0 ?do 0 buf i cells + CELL-VIEW ! loop ;

: OWNER-INIT ( ^u8 ^u8 n -- ) {: owner:^ arena:^ cap:n :}
   \ Allot leaves old bytes intact. Unused entries and arena capacity belong to
   \ this new owner too, and must not retain the build host's scratch values.
   owner OWNER-SIZE SPAN:MAKE CLEAR-CELLS
   arena cap CELL + SPAN:MAKE CLEAR-CELLS
   arena owner ARENA-FIELD LINK! ;

create BOOT-OWNER OWNER-SIZE allot
\ The separate empty-body byte gives it an address no nonempty body can own,
\ without counting a byte in USED or reducing the arena's body capacity.
create BOOT-ARENA ARENA-CAP CELL + allot
BOOT-OWNER BOOT-ARENA ARENA-CAP OWNER-INIT

TYPED-VARIABLE WRITE-P nullable<u8>   \ the segment that takes new bodies
BOOT-OWNER NULLABLE:SOME WRITE-P !

\ WRITE-P is set as this file loads and only ever replaced.
: WRITER ( -- ^u8 )
   WRITE-P @ MATCH nullable
      none OF s" intern.f: no segment takes new bodies" EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;

: STRING-ARENA ( -- ^u8 ) WRITER ARENA@ ;
: R-OFF ( -- ^n ) WRITER OFFSETS ;
: R-LEN ( -- ^n ) WRITER LENGTHS ;
: USED ( -- ^n ) WRITER USED-FIELD ;
: BODIES ( -- ^n ) WRITER BODIES-FIELD ;

create SLOT SLOTS cells allot       \ the last segment's hash slots: body index plus one
variable PROBE

\ The elaborator stages the arena address as an ordinary integer literal.
: BASE ( -- n )
   STRING-ARENA PTR>N ;

: BODY-OFF ( n -- n ) {: k:n :}
   k cells R-OFF + @ ;

: BODY-LEN ( n -- n ) {: k:n :}
   k cells R-LEN + @ ;

: STORED$ ( n -- str ) {: k:n :}
   STRING-ARENA k BODY-OFF +  k BODY-LEN >str ;

\ ---- finding a body that is already here --------------------------------------
\ Masked by an `and` against a positive constant so a hash whose top bit ran
\ into the sign still lands inside the table.
: HASH ( str -- n ) {: s:str :} FNV:BASIS32 s FNV:BYTES32 SLOTS 1- and ;

: PROBE-NEXT ( -- )
   PROBE @ 1+ SLOTS 1- and PROBE ! ;

: SLOT@ ( -- n )
   PROBE @ cells SLOT + @ ;

: BODY-FIND ( str -- n ) {: s:str :}
   s HASH PROBE !
   begin SLOT@ 0<> while
      SLOT@ 1- STORED$ s STR:= if SLOT@ 1- exit then
      PROBE-NEXT
   repeat
   -1 ;

\ Ends at an empty slot: a body is placed only while the segment holds fewer
\ than BODIES-MAX bodies (ROOM?), and SLOTS is twice BODIES-MAX.
: FREE-SLOT ( str -- n )
   HASH PROBE !
   begin SLOT@ 0= 0= while PROBE-NEXT repeat
   PROBE @ ;

: SLOT-CLEAR ( -- )
   SLOTS 0 ?do 0 i cells SLOT + ! loop ;

public
\ A file object's link puts a body the build's data holds into the table.
: ADOPT ( ^u8 -- )
   {: body:^ :}
   SPACE? 0= if E-COMP-STATE throw then
   data-base DPHW-CELL + @ 0<> if E-INTERN-REWIND throw then
   body SPACE-ADOPT 0<> if E-COMP-STATE throw then ;

private

\ ---- putting one in ------------------------------------------------------------
: NEW-SEGMENT ( n -- ) {: cap:n :}
   align here {: owner:^ :}
   OWNER-SIZE allot
   here {: arena:^ :}
   cap CELL + allot
   owner arena cap OWNER-INIT
   DATA-FLOOR:RAISE
   owner NULLABLE:SOME WRITE-P !
   SLOT-CLEAR ;

: ROOM? ( n -- bool ) {: u:n :}
   BODIES @ BODIES-MAX <  u ARENA-CAP USED @ - <=  and ;

\ A body larger than ARENA-CAP gets a segment of its own size; its USED then
\ exceeds ARENA-CAP, so ROOM? sends the next body to a new segment.
: ADD ( str -- n ) {: body:str :}
   body STR:LEN {: u:n :}
   u ROOM? 0= if u ARENA-CAP max NEW-SEGMENT then
   body FREE-SLOT {: s:n :}
   USED @ {: off:n :}
   u 0= if ARENA-CAP else off then {: stored:n :}
   body STR:DATA  STRING-ARENA stored +  u BYTE-COPY
   stored BODIES @ cells R-OFF + !
   u BODIES @ cells R-LEN + !
   BODIES @ 1+ s cells SLOT + !
   USED @ u + USED !
   BODIES @ 1+ BODIES !
   BODIES @ 1- ;

public

\ A capture calls this after latching its window's start, before evaluating
\ its source, so the window's bodies land inside it.
: WINDOW-OPEN ( -- ) ARENA-CAP NEW-SEGMENT ;

\ `s" "` is a body: it gets an entry and an address like any other.
: STRING ( str -- n )
   {: s:str :}
   SPACE? if s SPACE-STRING exit then
   s BODY-FIND {: k:n :}
   k 0 >= if BASE k BODY-OFF + exit then
   s ADD {: idx:n :}
   BASE idx BODY-OFF + ;

seal-package

;package
