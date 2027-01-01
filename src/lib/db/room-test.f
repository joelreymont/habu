\ room-test.f - the old room (room.f) against a map of the file, a cell for
\ each 8 bytes, as commits take and free, end or are given up, as readers keep
\ a generation and let it go, and as the room is made again from a base and the
\ records after it. A reader keeps the map of its generation: a take meets
\ nothing that lives in one, nor in the last commit's, the root a torn write
\ falls back to. After each step the holes are the map's free stretches, each
\ whole, and each take is the hole the map alone gives, or its end. A record
\ given twice, out of turn, cut short or too long, a base cut short or with a
\ hole past the end, a thing freed twice and a hole freed are E-CORRUPT, the
\ hole past the end stating that check; a base or a record while a commit is
\ open is E-STATE.
\ Run: bin/hb --load src/lib/db/room-test.f
require src/lib/test/assert.f
require src/lib/arena.f
require src/lib/db.f
require src/lib/db/room.f
require src/lib/heap.f
require src/lib/property.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/vector.f

package DB
private
package ROOM-TEST
EXPORT ROOM:EACH
EXPORT ROOM:ROOM-END
EXPORT ROOM:ROOM-PLACES
EXPORT ROOM:ROOM-SIZES
EXPORT ROOM:ROOM-PAGE-SIZES
EXPORT ROOM:ROOM-RUNS
EXPORT ROOM:RUN-BYTES

PAGE-BYTES 8 / constant PAGE-UNITS
RUN-BYTES 8 / constant RUN-UNITS
6144 constant WIDE                \ units a case may use
3 constant READERS

\ ---- the map
\ A unit holds a thing's number while it lives, 0 when free, -g while it is
\ held as generation g freed it, and GOING once the open commit freed it.
-1000000 constant GOING
WIDE TYPED-BUFFER NOW n           \ with the open commit
WIDE TYPED-BUFFER KEPT n          \ the last commit's
WIDE READERS * TYPED-BUFFER SEEN n
READERS TYPED-BUFFER READS n      \ a reader's generation, -1 for none
variable NOW-END  variable KEPT-END  variable GEN  variable THINGS
TYPED-VARIABLE OPENED bool        \ the open commit took or freed
: PAINT ( n n n -- ) {: at:n len:n v:n :} at len + at ?do v i NOW ! loop ;
: FREE? ( n -- bool ) {: u:n :} u NOW-END @ < if u NOW @ 0= else false then ;
: FREE-TO ( n -- n ) begin dup FREE? while 1+ repeat ;
: NEXT-FREE ( n -- n )
   begin dup NOW-END @ < if dup FREE? 0= else false then while 1+ repeat ;
: KEEP-MAP ( -- ) WIDE 0 ?do i NOW @ i KEPT ! loop NOW-END @ KEPT-END ! ;
: BACK-MAP ( -- ) WIDE 0 ?do i KEPT @ i NOW ! loop KEPT-END @ NOW-END ! ;

variable BEST  variable BEST-AT
: STAND ( n n -- n ) {: u:n unit:n :}
   u PAGE-UNITS - unit 1- + unit / unit * PAGE-UNITS + ;
: PAGE-FITS? ( n n -- bool ) {: u:n to:n :} u PAGE-UNITS STAND PAGE-UNITS + to <= ;
\ A run counts the runs in a hole; a body, of unit 1, puts every hole a page
\ fits behind the others.
: WEIGHT ( n n n -- n ) {: u:n to:n unit:n :}
   unit RUN-UNITS = if to u unit STAND - unit / exit then
   to u - unit 1 = if u to PAGE-FITS? if WIDE + then then ;
: WEIGH ( n n n n -- ) {: u:n to:n len:n unit:n :}
   u to unit WEIGHT {: weight:n :}
   u unit STAND len + to <= weight BEST @ < and if
      weight BEST !  u unit STAND BEST-AT !
   then ;
\ Where the rule puts len units at a multiple of unit.
: RULE ( n n -- n ) {: len:n unit:n :}
   WIDE 2 * 1+ BEST !
   0 NOW-END @ begin over NOW-END @ < while {: at:n tail:n :}
      at NEXT-FREE {: u:n :}  u FREE-TO {: to:n :}
      u to < if u to len unit WEIGH then
      to 1+  u to < to NOW-END @ = and if u else tail then
   repeat {: tail:n :} drop
   BEST @ WIDE 2 * > if tail unit STAND else BEST-AT @ then ;

\ ---- the room beside it
TYPED-VARIABLE HOME ^ARENA:arena
TYPED-VARIABLE SUBJECT ^ROOM:room
TYPED-VARIABLE BASED ^VEC:vector<u8>    \ the last base
TYPED-VARIABLE LOG ^VEC:vector<u8>      \ the records after it, end to end
TYPED-VARIABLE ENDS ^VEC:vector<n>      \ where each ends
TYPED-VARIABLE TEXT ^VEC:vector<u8>
variable BASE-GEN
: R ( -- ^ROOM:room ) SUBJECT @ ;
: SETUP ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES BASED !  HEAP:ALLOCATOR VEC:NEW-BYTES LOG !
   HEAP:ALLOCATOR VEC:NEW-BYTES TEXT !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW ENDS !
   ARENA:NEW HOME ! ;
: REBASE ( -- )
   BASED @ 0 VEC:RESIZE  BASED @ R ROOM:BASE+
   LOG @ 0 VEC:RESIZE  ENDS @ 0 VEC:RESIZE  GEN @ BASE-GEN ! ;
: RECORDS ( -- n ) ENDS @ VEC:COUNT ;
: RECORD ( n -- str ) {: k:n :}
   k 0= if 0 else ENDS @ k 1- VEC:AT @ then {: from:n :}
   LOG @ VEC:BYTES from ENDS @ k VEC:AT @ from - STR:SLICE ;
\ Applies records from to to, not included, each as the generation it is of.
: REPLAY-SOME ( n n ^ROOM:room -- ) {: from:n to:n r:^ROOM:room :}
   to from ?do i RECORD BASE-GEN @ i + 1+ r ROOM:REPLAY loop ;

variable AT-UNIT  variable BODY-HOLES  variable PAGE-HOLES  variable RUN-HOLES
: MEET-HOLE ( n n -- ) {: at:n len:n :}
   AT-UNIT @ NEXT-FREE {: u:n :}
   at 8 / u s" a hole's place" PROP:AGREE
   at len + 8 / u FREE-TO s" a hole's end" PROP:AGREE
   u FREE-TO AT-UNIT !
   u FREE-TO u RUN-UNITS STAND - RUN-UNITS >= if 1 RUN-HOLES +! then
   1 u u FREE-TO PAGE-FITS? if PAGE-HOLES else BODY-HOLES then +! ;
: MEET-SIZE ( n n n -- n ) {: count:n len:n at:n :}
   at 8 / 1- FREE? if s" a hole by size begins late" PROP:FAIL then
   at 8 / FREE-TO at len + 8 / s" a hole by size" PROP:AGREE
   count 1+ ;
: MEET-RUNS ( n n n -- n ) {: count:n runs:n at:n :}
   runs at 8 / {: u:n :} u FREE-TO u RUN-UNITS STAND - RUN-UNITS /
   s" the runs in a hole" PROP:AGREE  count 1+ ;
\ The holes are the free stretches, each once by size, in the set it belongs to.
: AGREED ( -- )
   0 AT-UNIT !  0 BODY-HOLES !  0 PAGE-HOLES !  0 RUN-HOLES !
   R ROOM-END @ 8 / NOW-END @ s" the file's end" PROP:AGREE
   R ROOM-PLACES @ [: MEET-HOLE ;] EACH
   AT-UNIT @ NEXT-FREE NOW-END @ s" the last hole" PROP:AGREE
   0 R ROOM-SIZES @ [: MEET-SIZE ;] EACH BODY-HOLES @
   s" holes no page fits" PROP:AGREE
   0 R ROOM-PAGE-SIZES @ [: MEET-SIZE ;] EACH PAGE-HOLES @
   s" holes a page fits" PROP:AGREE
   0 R ROOM-RUNS @ [: MEET-RUNS ;] EACH RUN-HOLES @
   s" holes a run fits" PROP:AGREE ;

\ ---- steps
: UNSEEN ( n n -- ) {: at:n len:n :}
   at len + at ?do
      i KEPT @ 0 > if s" took what the last commit holds" PROP:FAIL then
      READERS 0 ?do
         i READS @ 0 >= if
            i WIDE * j + SEEN @ 0 > if s" took what a reader reads" PROP:FAIL then
         then
      loop
   loop ;
: TAKEN ( n n n -- ) {: got:n len:n unit:n :}
   got 7 and 0 s" a place's unit" PROP:AGREE
   got 8 / {: at:n :}
   at len unit RULE s" the place taken" PROP:AGREE
   at len UNSEEN
   at len + NOW-END @ max NOW-END !
   1 THINGS +!  at len THINGS @ PAINT  true OPENED ! ;
: ROOM? ( n -- bool ) NOW-END @ + RUN-UNITS + WIDE <= ;
: TAKE-BODY ( n -- ) {: len:n :}
   s" body " len PROP:NOTE-N
   len ROOM? if len 8 * R ROOM:TAKE len 1 TAKEN then ;
: TAKE-PAGE ( -- )
   s" page; " PROP:NOTE
   PAGE-UNITS ROOM? if R ROOM:TAKE-PAGE PAGE-UNITS PAGE-UNITS TAKEN then ;
: TAKE-RUN ( n -- ) {: runs:n :}
   s" run " runs PROP:NOTE-N  runs RUN-UNITS * {: len:n :}
   len ROOM? if len 8 * R ROOM:TAKE-RUN len RUN-UNITS TAKEN then ;
\ Whether a thing begins at unit u.
: THING? ( n -- bool ) {: u:n :}
   u 0= if false exit then
   u NOW @ 0 > u NOW @ u 1- NOW @ <> and ;
: THINGS-ALIVE ( -- n ) 0 NOW-END @ 0 ?do i THING? if 1+ then loop ;
: THING ( n -- n )
   NOW-END @ 0 ?do i THING? if dup 0= if drop i unloop exit then 1- then loop ;
: THING-LEN ( n -- n ) {: u:n :}
   u begin 1+ dup NOW-END @ < if dup NOW @ u NOW @ = else false then while repeat u - ;
: FREE-ONE ( -- )
   THINGS-ALIVE dup 0= if drop exit then
   PROP:RND% THING {: at:n :}  at THING-LEN {: len:n :}
   s" free " at PROP:NOTE-N
   at 8 * len 8 * R ROOM:FREE  at len GOING PAINT  true OPENED !
   [: at 8 * len 8 * R ROOM:FREE ;] catch E-CORRUPT s" freed twice" PROP:AGREE ;
\ A free of what is free already.
: FREE-HOLE ( -- )
   0 NEXT-FREE {: u:n :}  u NOW-END @ = if exit then
   s" free a hole at " u PROP:NOTE-N
   [: u 8 * 8 R ROOM:FREE ;] catch E-CORRUPT s" a hole freed" PROP:AGREE ;
: COMMIT ( -- )
   s" commit; " PROP:NOTE
   LOG @ R ROOM:RECORD+  LOG @ VEC:COUNT ENDS @ VEC:PUSH !  R ROOM:COMMIT
   1 GEN +!
   WIDE 0 ?do i NOW @ GOING = if GEN @ negate i NOW ! then loop
   KEEP-MAP  false OPENED ! ;
: ABORT ( -- ) s" abort; " PROP:NOTE  R ROOM:ABORT BACK-MAP  false OPENED ! ;
: OLDEST ( -- n ) GEN @ READERS 0 ?do i READS @ 0 >= if i READS @ min then loop ;
: LET-GO ( n ^n -- ) {: oldest:n at:^n :}
   at @ {: v:n :} v 0 < v GOING <> and if v negate oldest <= if 0 at ! then then ;
: TELL-OLDEST ( -- )
   OLDEST {: g:n :}  s" oldest " g PROP:NOTE-N
   g R ROOM:OLDEST!  WIDE 0 ?do g i NOW LET-GO g i KEPT LET-GO loop ;
\ Reader k begins at the last commit, or ends.
: READER ( n -- ) {: k:n :}
   s" reader " k PROP:NOTE-N
   k READS @ 0 >= if -1 k READS ! exit then
   GEN @ k READS !  WIDE 0 ?do i KEPT @ k WIDE * i + SEEN ! loop ;
\ The room made again, a commit open or not, says the same base and goes on in
\ place of this one; on the way it may know of younger readers than a record.
: REMAKE ( -- )
   OPENED @ if ABORT then
   s" again; " PROP:NOTE
   ARENA:NEW {: a:^ :}
   BASED @ VEC:BYTES a ROOM:FROM-BASE {: r:^ROOM:room :}
   RECORDS 1+ PROP:RND% {: k:n :}
   0 k r REPLAY-SOME  OLDEST r ROOM:OLDEST!
   k RECORDS r REPLAY-SOME  OLDEST r ROOM:OLDEST!
   OLDEST R ROOM:OLDEST!  WIDE 0 ?do OLDEST i NOW LET-GO OLDEST i KEPT LET-GO loop
   TEXT @ 0 VEC:RESIZE  TEXT @ R ROOM:BASE+
   TEXT @ VEC:COUNT {: len:n :}  TEXT @ r ROOM:BASE+
   TEXT @ VEC:BYTES {: both:str :}
   both 0 len STR:SLICE both len both STR:LEN len - STR:SLICE STR:=
   0= if s" the room made again says another base" PROP:FAIL then
   HOME @ ARENA:RELEASE  a HOME !  r SUBJECT ! ;
: BASE ( -- )
   s" base; " PROP:NOTE
   OPENED @ if
      [: TEXT @ R ROOM:BASE+ ;] catch E-STATE s" a base in a commit" PROP:AGREE
      [: S\" \z\z\z" GEN @ 1+ R ROOM:REPLAY ;] catch E-STATE
      s" a record in a commit" PROP:AGREE
   else REBASE then ;
\ Runs body on a room made from the base alone, which must refuse.
: REFUSED ( [ ^ARENA:arena -- ] str -- ) {: body why:str :}
   [: body ARENA:WITH ;] catch {: code:n :}
   code 0= if s" nothing was refused" PROP:FAIL then
   code E-CORRUPT why PROP:AGREE ;
: FRESH ( n ^ARENA:arena -- ^ROOM:room ) {: n:n a:^ :}
   BASED @ VEC:BYTES a ROOM:FROM-BASE {: r:^ROOM:room :}
   0 n r REPLAY-SOME r ;
: CUT-SHORT ( str -- str ) {: s:str :} s 0 s STR:LEN PROP:RND% STR:SLICE ;
: REFUSE ( -- )
   s" refuse; " PROP:NOTE
   BASED @ VEC:BYTES CUT-SHORT {: base:str :}
   [: ( ^ARENA:arena -- ) base swap ROOM:FROM-BASE drop ;] s" a base cut short" REFUSED
   RECORDS 0= if exit then
   RECORDS PROP:RND% {: k:n :}  k RECORD CUT-SHORT {: part:str :}
   [: ( ^ARENA:arena -- ) k swap FRESH part BASE-GEN @ k + 1+ rot ROOM:REPLAY ;]
   s" a record cut short" REFUSED
   TEXT @ 0 VEC:RESIZE  k RECORD TEXT @ VEC:APPEND  0 TEXT @ VEC:PUSH c!
   [: ( ^ARENA:arena -- )
      k swap FRESH TEXT @ VEC:BYTES BASE-GEN @ k + 1+ rot ROOM:REPLAY ;]
   s" a record too long" REFUSED
   [: ( ^ARENA:arena -- ) k 1+ swap FRESH k k 1+ rot REPLAY-SOME ;]
   s" a record twice" REFUSED
   k 0= if exit then
   [: ( ^ARENA:arena -- ) k 1- swap FRESH k k 1+ rot REPLAY-SOME ;]
   s" a record too soon" REFUSED ;

: STEP ( n -- )
   case
      0 of 1 12 PROP:BETWEEN TAKE-BODY endof
      1 of 1 200 PROP:BETWEEN TAKE-BODY endof
      2 of TAKE-PAGE endof
      3 of FREE-ONE endof
      4 of FREE-ONE endof
      5 of FREE-ONE endof
      6 of COMMIT endof
      7 of TELL-OLDEST endof
      8 of READERS PROP:RND% READER endof
      9 of ABORT endof
      10 of REMAKE endof
      11 of BASE endof
      12 of REFUSE endof
      13 of 1 2 PROP:BETWEEN TAKE-RUN endof
      14 of FREE-HOLE endof
      \ Once freed, a hole that a run fits exactly, or fails by 8 bytes.
      15 of RUN-UNITS -1 1 PROP:BETWEEN + TAKE-BODY endof
      TAKE-PAGE
   endcase ;
: START ( -- )
   WIDE 0 ?do 0 i NOW ! loop  READERS 0 ?do -1 i READS ! loop
   0 GEN !  0 THINGS !  false OPENED !
   0 PAGE-UNITS 1 PAINT  1 THINGS !  PAGE-UNITS NOW-END !  KEEP-MAP
   HOME @ ARENA:RESET
   PAGE-BYTES 0 HOME @ ROOM:NEW SUBJECT !  REBASE ;
: KEPT-TO ( -- bool )
   START
   begin 100 PROP:MORE? while 17 PROP:RND% STEP AGREED repeat
   true ;

\ A base of an empty file, with a hole wholly past its end.
: PAST-END ( -- )
   [: S\" \z\x40\z\x50\x01\z\z" swap ROOM:FROM-BASE drop ;]
   s" a hole past the end" REFUSED
   s" a base with a hole past the file's end is refused saying so" T-LABEL
   E-CORRUPT REASON:TEXT$ s" a stretch of the old room runs past the file's end" T$= ;
TYPED-VARIABLE RUN PROP:config
: MAIN ( -- )
   SETUP  PAST-END
   600 RUN PROP-CONFIG:COUNT !  PROP:DEFAULT-SEED RUN PROP-CONFIG:SEED !
   RUN [: KEPT-TO ;] PROP:CHECK TTRUE ;
T-RESET
MAIN
T-REPORT
;package
;package
