\ stretch-test.f - what a stretch of a store still holds (stretch.f) against a
\ plain walk of the whole tree, over drawn stores: bodies of no byte to several
\ pieces, plain values, bulk and dense builds, updates, deletes, aborts and
\ many commits, in trees of up to four levels. For every commit's stretch and
\ for drawn runs of them, under the newest root, an older one a reader holds
\ and an open transaction's, the answer is what the walk reaches there, in
\ order, and the rest of the bytes is dead. A map of what was written, unit by
\ unit of 8 bytes, says how each commit lies and where a stretch may be cut:
\ any other cut, and any one byte that changed, are E-CORRUPT. Beside them,
\ commits whose bodies leave each length of fill, tree pages of the check before
\ PAGE-VERSION's, last bodies turned into zeros, a fill's check taken from another
\ slot and a store of an earlier form.
\ Run: bin/hb --load src/lib/db/stretch-test.f
require src/lib/test/assert.f
require src/lib/arena.f
require src/lib/db.f
require src/lib/db/old.f
require src/lib/db/stretch.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/le.f
require src/lib/os-file.f
require src/lib/property.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/vector.f

package DB
private
package STRETCH-TEST

create WRITER HANDLE-BYTES allot
create READER HANDLE-BYTES allot
create NEWEST HANDLE-BYTES allot
create DIR PATH-CAP allot   variable DIR-U
create PAGES PATH-CAP allot   variable PAGES-U
create ROOT PATH-CAP allot   variable ROOT-U
create COPY-PAGES PATH-CAP allot   variable COPY-PAGES-U
create COPY-ROOT PATH-CAP allot   variable COPY-ROOT-U
: DIR$ ( -- str ) DIR DIR-U @ >str ;
: STORE ( -- str str ) PAGES PAGES-U @ >str ROOT ROOT-U @ >str ;
: COPIED ( -- str str )
   COPY-PAGES COPY-PAGES-U @ >str COPY-ROOT COPY-ROOT-U @ >str ;
TYPED-VARIABLE HOME ^ARENA:arena
TYPED-VARIABLE WRITTEN ^VEC:vector<u8>   \ how each unit was written
TYPED-VARIABLE REACHED ^VEC:vector<n>    \ 1 + the walk's thing that starts there
TYPED-VARIABLE THINGS ^VEC:vector<STRETCH:survivor>
TYPED-VARIABLE ENDS ^VEC:vector<n>       \ each commit's root
: SETUP ( -- )
   s" hb-db-stretch" FS:MKTEMP-DIR {: made:str :}
   made STR:DATA DIR made STR:LEN BYTE-COPY made STR:LEN DIR-U !
   DIR$ s" pages" PAGES FS:JOIN-PATH PAGES-U !
   DIR$ s" root" ROOT FS:JOIN-PATH ROOT-U !
   DIR$ s" copy-pages" COPY-PAGES FS:JOIN-PATH COPY-PAGES-U !
   DIR$ s" copy-root" COPY-ROOT FS:JOIN-PATH COPY-ROOT-U !
   ARENA:NEW HOME !  HEAP:ALLOCATOR VEC:NEW-BYTES WRITTEN !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW REACHED !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW ENDS !
   HEAP:ALLOCATOR 0 [type] STRETCH:survivor VEC:NEW THINGS ! ;
: GONE ( str -- )
   dup FS:EXISTS? if FS:REMOVE-FILE else drop then ;

\ ---- how what was written lies
PAGE-BYTES 8 / constant SLOT-UNITS
1 constant HEADED        \ a body's first unit
2 constant INNER         \ its others
3 constant FILL
4 constant TREE-PAGE
: SLOT-UNIT ( n -- n ) SLOT-UNITS * ;
: UNIT@ ( n -- n ) {: u:n :}
   u WRITTEN @ VEC:COUNT < if WRITTEN @ u VEC:AT c@ else 0 then ;
: PAINT ( n n u8 -- ) {: from:n to:n kind:u8 :}
   to WRITTEN @ VEC:COUNT > if WRITTEN @ to VEC:RESIZE-N then
   to from ?do
      i UNIT@ 0 s" a unit written twice" PROP:AGREE
      kind WRITTEN @ i VEC:AT c!
   loop ;
: PAGES-PAINTED ( n n -- ) {: from:n to:n :}
   from SLOT-UNIT to 1+ SLOT-UNIT TREE-PAGE >U8 PAINT ;
\ The body just put under key stands where what was written before it ends.
: BODY-PAINTED ( n -- ) {: key:n :}
   VIEW key FIND 0= if s" a body put is not found" PROP:FAIL then {: at:n :}
   at WRITTEN @ VEC:COUNT 8 * s" a body's place" PROP:AGREE
   key at BODY-HEAD + EXTENT-LEN nip {: len:n :}
   at 8 / dup 1+ HEADED >U8 PAINT
   at 8 / 1+ at len + 8 / INNER >U8 PAINT ;
\ A commit ended: the fill of its last body's slot, then its pages.
: COMMITTED ( -- )
   ENDS @ dup VEC:COUNT 1- VEC:AT @ {: was:n :}
   COMMITTED-END @ {: root:n :}
   root was = if exit then
   root ENDS @ VEC:PUSH !
   WRITTEN @ VEC:COUNT {: from:n :}
   from SLOT-UNITS 1- + SLOT-UNITS / {: page:n :}
   from page SLOT-UNIT FILL >U8 PAINT  page root PAGES-PAINTED ;
: FORGOTTEN ( -- ) WRITTEN @ COMMITTED-END @ 1+ SLOT-UNIT VEC:RESIZE-N ;

\ ---- the plain walk
variable HIGHEST                 \ level met
: REACH+ ( n n n n -- ) {: place:n len:n key:n level:n :}
   place 8 / {: u:n :}
   u REACHED @ VEC:COUNT >= if exit then
   REACHED @ u VEC:AT @ 0 s" a place named twice" PROP:AGREE
   THINGS @ VEC:PUSH {: s:^ :}
   place s STRETCH-SURVIVOR:PLACE !  len s STRETCH-SURVIVOR:LEN !
   key s STRETCH-SURVIVOR:KEY !  level s STRETCH-SURVIVOR:LEVEL !
   THINGS @ VEC:COUNT REACHED @ u VEC:AT ! ;
: ENTRY-WALKED ( n n -- ) {: key:n val:n :}
   key val BODY-ENTRY? if
      val  key val BODY-HEAD + EXTENT-LEN nip  key STRETCH:BODY-LEVEL REACH+
   then ;
: WALKED ( n n n -- ) {: id:n limit:n depth:n :}
   depth FRAME {: p:^u8 :}  id limit p READ-PAGE
   p LEVEL@ {: level:n :}  level HIGHEST @ max HIGHEST !
   id PAGE-BYTES * PAGE-BYTES p 0 KEY@ level REACH+
   p COUNT@ 0 ?do
      level 0= if p i KEY@ p i VAL@ ENTRY-WALKED
      else p i VAL@ limit depth 1+ RECURSE then
   loop ;
\ Everything the open tree reaches up to the last commit's root.
: WALK-TREE ( -- )
   THINGS @ 0 VEC:RESIZE  REACHED @ 0 VEC:RESIZE
   REACHED @ COMMITTED-END @ 1+ SLOT-UNIT VEC:RESIZE-N
   VIEW 0 WALKED ;

\ ---- the answer against it
variable BODIES-ALIVE  variable PAGES-ALIVE  variable BYTES-DEAD
variable REFUSALS  variable LONG-BODIES
variable OLDER  variable OPENED    \ checks under an older root, in a transaction
: PLACE-LEN ( n n -- n n ) {: lo:n hi:n :} lo PAGE-BYTES * hi lo - 1+ PAGE-BYTES * ;
: SAME ( ^STRETCH:survivor ^STRETCH:survivor -- ) {: got:^ want:^ :}
   got STRETCH-SURVIVOR:PLACE @ want STRETCH-SURVIVOR:PLACE @ s" place" PROP:AGREE
   got STRETCH-SURVIVOR:LEN @ want STRETCH-SURVIVOR:LEN @ s" length" PROP:AGREE
   got STRETCH-SURVIVOR:KEY @ want STRETCH-SURVIVOR:KEY @ s" key" PROP:AGREE
   got STRETCH-SURVIVOR:LEVEL @ want STRETCH-SURVIVOR:LEVEL @ s" level" PROP:AGREE ;
: COUNTED ( ^STRETCH:survivor -- ) {: s:^ :}
   s STRETCH-SURVIVOR:LEVEL @ 0 < if
      1 BODIES-ALIVE +!  s STRETCH-SURVIVOR:LEN @ PIECE-BYTES > if 1 LONG-BODIES +! then
   else 1 PAGES-ALIVE +! then ;
\ The slots lo to hi hold what the last WALK-TREE reached there.
: MEETS ( n n -- ) {: lo:n hi:n :}
   HOME @ ARENA:RESET
   lo hi PLACE-LEN HOME @ STRETCH:SURVIVORS
   {: got:^VEC:vector<STRETCH:survivor> dead:n :}
   0 0 hi 1+ SLOT-UNIT lo SLOT-UNIT ?do {: k:n live:n :}
      REACHED @ i VEC:AT @ {: want:n :}
      want 0<> if
         k got VEC:COUNT >= if s" a thing not found" PROP:FAIL then
         got k VEC:AT THINGS @ want 1- VEC:AT SAME  got k VEC:AT COUNTED
         k 1+  got k VEC:AT STRETCH-SURVIVOR:LEN @ live +
      else k live then
   loop {: k:n live:n :}
   got VEC:COUNT k s" things found" PROP:AGREE
   live dead + lo hi PLACE-LEN nip s" live and dead" PROP:AGREE
   dead BYTES-DEAD +! ;
: ANSWERED ( n n -- )
   HOME @ ARENA:RESET  PLACE-LEN HOME @ STRETCH:SURVIVORS 2drop ;
: REFUSED ( [ -- ] n str -- ) {: body why:n what:str :}
   body catch why what PROP:AGREE  1 REFUSALS +! ;

\ Commit k's first slot; its root is entry k of ENDS.
: FIRST-SLOT ( n -- n ) {: k:n :} k 0= if 1 else ENDS @ k 1- VEC:AT @ 1+ then ;
: ROOT-SLOT ( n -- n ) ENDS @ swap VEC:AT @ ;
\ How many commits the open root knows.
: KNOWN ( -- n )
   0 begin dup ENDS @ VEC:COUNT < if dup ROOT-SLOT COMMITTED-END @ <= else false then
   while 1+ repeat ;
\ A stretch may start at a body's or page's first unit and end after a page.
: WHOLE-CUT? ( n n -- bool ) {: lo:n hi:n :}
   lo SLOT-UNIT UNIT@ {: first:n :}
   first HEADED = first TREE-PAGE = or
   hi SLOT-UNIT UNIT@ TREE-PAGE = and ;
: CUT ( n n -- ) {: lo:n hi:n :}
   lo hi WHOLE-CUT? if lo hi MEETS
   else [: lo hi ANSWERED ;] E-CORRUPT s" a stretch cut inside a commit" REFUSED then ;
: SOME-CUT ( n -- ) {: known:n :}
   known PROP:RND% {: k:n :}  k FIRST-SLOT k ROOT-SLOT {: lo:n hi:n :}
   lo hi PROP:BETWEEN {: from:n :}  from from hi PROP:BETWEEN CUT ;
\ The open tree, and with it every commit's stretch, runs of them and cuts.
: CHECK ( -- )
   KNOWN {: known:n :}
   known ENDS @ VEC:COUNT < if 1 OLDER +! then  TX @ 0<> if 1 OPENED +! then
   WALK-TREE
   known 0 ?do i FIRST-SLOT i ROOT-SLOT MEETS loop
   1 known 1- ROOT-SLOT MEETS
   3 0 do
      known PROP:RND% {: a:n :}  a known 1- PROP:BETWEEN {: b:n :}
      a FIRST-SLOT b ROOT-SLOT MEETS
      known SOME-CUT
   loop
   [: 1 COMMITTED-END @ 1+ ANSWERED ;] E-STATE s" a stretch past the root" REFUSED
   [: 1 62 lshift dup HOME @ STRETCH:SURVIVORS 2drop ;] E-STATE
      s" a stretch whose end is no cell" REFUSED ;

\ ---- damage
create WAS PAGE-BYTES allot
create NOW PAGE-BYTES allot
: ON-PAGES ( R [ R fd -- S ] -- S ) {: body :}
   STORE drop FS:OPEN-RDWR-NOFOLLOW {: f:fd :}
   [: f body execute ;] [: f FD>N OS-FILE:CLOSE ;] finally ;
: SLOT-READ ( fd n ^u8 -- ) {: f:fd id:n p:^ :}
   f FD>N p PAGE-BYTES id OFFSET OS-FILE:PREAD PAGE-BYTES s" a slot read" PROP:AGREE ;
: SLOT-WRITTEN ( fd n ^u8 -- ) {: f:fd id:n p:^ :}
   f FD>N p PAGE-BYTES >str id OFFSET OS-FILE:PWRITE PAGE-BYTES s" a slot written" PROP:AGREE ;
: BIT-TURNED ( -- )
   PAGE-BYTES PROP:RND% NOW + {: p:^u8 :}
   p c@ 1 8 PROP:RND% lshift xor >U8 p c! ;
: GARBLED ( -- )
   PAGE-BYTES 8 / PROP:RND% {: from:n :}
   1 PAGE-BYTES 8 / from - PROP:BETWEEN 0 ?do
      PROP:RND PROP:RND 31 lshift xor NOW from i + 8 * + LE:U64!
   loop ;
\ The slots lo to hi, asked by a new open, with one of them, id, changed as NOW
\ says: a page that was checked once is not checked again in this process while
\ a handle is open.
: DAMAGED ( n n n fd -- ) {: lo:n hi:n id:n f:fd :}
   NOW PAGE-BYTES >str WAS PAGE-BYTES >str STR:= if exit then
   f id NOW SLOT-WRITTEN
   [: [: NEWEST STORE [: lo hi ANSWERED ;] WITH-READ ;]
      E-CORRUPT s" damaged bytes" REFUSED ;]
   [: f id WAS SLOT-WRITTEN ;] finally ;
: DAMAGE ( fd -- ) {: f:fd :}
   ENDS @ VEC:COUNT PROP:RND% {: k:n :}  k FIRST-SLOT k ROOT-SLOT {: lo:n hi:n :}
   lo hi PROP:BETWEEN {: id:n :}
   f id WAS SLOT-READ  WAS NOW PAGE-BYTES BYTE-COPY
   3 PROP:RND% {: how:n :}
   how 0= if BIT-TURNED then
   how 1 = if GARBLED then
   how 2 = if f lo hi PROP:BETWEEN NOW SLOT-READ then
   lo hi id f DAMAGED ;

\ ---- the drawn writes
40 constant KIND
65536 constant MOST-DATA
create DATA-AT MOST-DATA allot
create HEAD-AT 64 allot
\ len bytes that are all zero, or every 8 of which start as a body's head, as
\ they will lie behind their own.
: DATA$ ( n n -- str ) {: key:n len:n :}
   len HEAD-AT key swap UINT! KIND swap UINT! UINT! HEAD-AT - {: start:n :}
   len 5 mod 0= {: zeros:bool :}
   len 0 ?do
      zeros if 0 else
         i start + 7 and {: b:n :}
         b 0= if 7 else b 1 = if KIND else b 2 = if 5 else i 3 rshift key + then then then
      then >U8 DATA-AT i + c!
   loop DATA-AT len >str ;
: SIZE ( n -- n )
   case
      0 of 0 1 PROP:BETWEEN endof
      1 of 1 60 PROP:BETWEEN endof
      2 of 1 700 PROP:BETWEEN endof
      3 of 4070 4100 PROP:BETWEEN endof
      4 of 1 20000 PROP:BETWEEN endof
      5 of 8150 8190 PROP:BETWEEN endof
      1 swap
   endcase ;
: BODIES-PUT ( n n n n -- ) {: from:n count:n step:n len:n :}
   count 0 ?do
      from i step * + {: key:n :}
      key KIND key len DATA$ PUT-BODY  key BODY-PAINTED
   loop ;
: SPAN-DRAWN ( -- n n n )
   1 40 PROP:BETWEEN
   8 PROP:RND% 0= if 1 900 PROP:BETWEEN else 1 6 PROP:BETWEEN then
   1 3 PROP:BETWEEN ;
: KEYS-DROPPED ( n n n bool -- ) {: from:n count:n step:n under:bool :}
   count 0 ?do
      from i step * + under if negate then DELETE drop
   loop ;
: OP ( -- )
   SPAN-DRAWN {: from:n count:n step:n :}
   8 PROP:RND% {: what:n :}
   what 4 < if
      from count step  count 10 > if 2 else 6 then PROP:RND% SIZE BODIES-PUT exit
   then
   what 4 = if from count step false KEYS-DROPPED exit then
   what 5 = if from count step true KEYS-DROPPED exit then
   count 0 ?do from i step * + negate i PUT loop ;
variable BULKED
: NEXT-CELL ( -- n n ) 1 BULKED +!  BULKED @ 100000 - BULKED @ ;
\ Only an empty store of no bodies takes a bulk build.
: BULK ( -- )
   0 BULKED !  1 900 PROP:BETWEEN ['] NEXT-CELL BULK-BUILD
   2 WORK-END @ PAGES-PAINTED ;
\ body's changes in one transaction, looked into, given up or committed.
: WRITES ( [ -- ] -- ) {: body :}
   WRITER STORE [:
      TX-BEGIN
      body execute
      4 PROP:RND% 1 = if CHECK then
      8 PROP:RND% 1 = if TX-ABORT FORGOTTEN else COMMIT COMMITTED then
   ;] WITH-WRITER ;
: OPS ( -- )
   5 PROP:RND% 1 = if DENSE-BOOTSTRAP then
   begin 6 PROP:MORE? while OP repeat ;
variable READING?
\ Commits, from one on under a reader that opened before it.
: COMMITS-DRAWN ( -- )
   begin 9 PROP:MORE? while
      READING? @ 0= if 4 PROP:RND% 1 = else false then if
         1 READING? !
         READER STORE [: RECURSE CHECK ;] WITH-READ
      else ['] OPS WRITES then
   repeat ;
: START ( -- )
   0 READING? !
   WRITTEN @ 0 VEC:RESIZE  ENDS @ 0 VEC:RESIZE
   STORE GONE GONE  COPIED GONE GONE
   WRITER [: STORE CREATE-STORE CLOSE ;] WITH-HANDLE
   0 SLOT-UNITS 9 >U8 PAINT  1 1 PAGES-PAINTED  1 ENDS @ VEC:PUSH ! ;
: DENSE-COPY ( -- )
   WRITER STORE [: COPIED [: drop ;] COMPACT-TO ;] WITH-WRITER
   NEWEST COPIED [: WALK-TREE 1 COMMITTED-END @ MEETS ;] WITH-READ ;
: ENDED ( -- )
   NEWEST STORE ['] CHECK WITH-READ
   [: 6 0 do dup DAMAGE loop drop ;] ON-PAGES
   6 PROP:RND% 1 = if DENSE-COPY then ;
: AGREES ( -- bool )
   START
   3 PROP:RND% 1 = if [: BULK OPS ;] WRITES then
   COMMITS-DRAWN ENDED true ;
\ Enough keys for four levels before the drawn commits.
27000 constant MANY
: MANY-PUT ( -- )
   TX-BEGIN
   MANY 0 do i negate i PUT loop  1 1 1 5000 BODIES-PUT
   COMMIT COMMITTED ;
: TALL ( -- bool )
   START
   WRITER STORE ['] MANY-PUT WITH-WRITER
   COMMITS-DRAWN ENDED true ;

TYPED-VARIABLE RUN PROP:config
: KEPT ( n [ -- bool ] -- )
   {: count:n property :}
   count RUN PROP-CONFIG:COUNT !  PROP:DEFAULT-SEED RUN PROP-CONFIG:SEED !
   RUN property PROP:CHECK TTRUE ;

\ ---- bytes made to mislead
: MADE ( [ -- ] -- ) {: body :}
   STORE GONE GONE
   WRITER [: STORE CREATE-STORE body WITH-TRANSACTION CLOSE ;] WITH-HANDLE ;
\ Slot 2 as a leaf of this tree that is also the transaction's first two
\ bodies, of keys 50 and 51: the first one's check is its third value, and the
\ page's check is in the second one's bytes. sum is added to the page's.
700 constant REST-LEN
create IMAGE 1024 allot
: FORGE ( n -- ) {: sum:n :}
   1024 0 do 0 IMAGE i + c! loop
   PAGE-MAGIC PAGE-VERSION + IMAGE LE:U64!  PAGE-VERSION IMAGE 8 + LE:U64!
   TREE-ID @ IMAGE 16 + LE:U64!  2 IMAGE 24 + LE:U64!  3 0 IMAGE COUNTS!
   IMAGE 80 2 PAGE-BYTES * PIECE-CHECK IMAGE 80 + LE:U64!
   REST-LEN KIND 51 IMAGE 88 + UINT! UINT! UINT! IMAGE - {: from:n :}
   IMAGE PAGE-CHECK sum + IMAGE PAGE-BYTES 8 - + LE:U64!
   50 69 IMAGE 3 + 71 >str PUT-BODY
   51 KIND IMAGE from + REST-LEN >str PUT-BODY ;
: FORGED-CASE ( -- )
   s" a body that starts as a whole tree page does is read as the body it is" T-LABEL
   [: 1 FORGE ;] MADE
   NEWEST STORE [: 50 GET TTRUE 2 PAGE-BYTES * T=
      2 COMMITTED-END @ PLACE-LEN HOME @ STRETCH:SURVIVORS drop VEC:COUNT 3 T= ;] WITH-READ
   s" and one whose slot is a whole tree page too is refused" T-LABEL
   [: 0 FORGE ;] MADE
   NEWEST STORE [: [: 2 COMMITTED-END @ ANSWERED ;] catch
      dup REASON:TEXT$ s" a slot of the store's pages file is whole both" STR:STARTS-WITH? TTRUE
      E-CORRUPT T= ;] WITH-READ ;
\ A second piece of 200 bytes that starts as the head of a body of as many.
: LATER-PUT ( -- )
   1 PIECE-ROOM 200 + 4 - DATA$ {: bytes:str :}
   196 KIND 7 DATA-AT PIECE-ROOM + 4 - UINT! UINT! UINT! drop
   1 KIND bytes PUT-BODY ;
: LATER-CASE ( -- )
   s" a stretch that starts at a later piece that looks a first one is refused" T-LABEL
   ['] LATER-PUT MADE
   NEWEST STORE [:
      1 GET TTRUE 2 PAGE-BYTES * T=  1 2 PAGE-BYTES * BODY-HEAD + PIECE-ROOM 200 + T= drop
      2 COMMITTED-END @ PLACE-LEN HOME @ STRETCH:SURVIVORS drop VEC:COUNT 2 T=
      [: 10 COMMITTED-END @ ANSWERED ;] E-CORRUPT s" a later piece" REFUSED ;] WITH-READ ;

\ ---- the fill
\ A commit of one body that leaves left of its slot's 64 cells.
: LEAVING ( n -- ) {: left:n :}
   TX-BEGIN  left 1+ 1 1 500 left 8 * - BODIES-PUT
   BODY-USED @ left 8 * + PAGE-BYTES T=
   COMMIT COMMITTED ;
\ Every other tree page given VERSION's head and check.
: OLD-PAGES ( fd -- ) {: f:fd :}
   WRITTEN @ VEC:COUNT SLOT-UNITS / 1 ?do
      i SLOT-UNIT UNIT@ TREE-PAGE = if
         f i NOW SLOT-READ
         PAGE-MAGIC VERSION + NOW LE:U64!  VERSION NOW 8 + LE:U64!
         NOW PAGE-BYTES 8 - CHECKSUM NOW PAGE-BYTES 8 - + LE:U64!
         f i NOW SLOT-WRITTEN
      then
   2 +loop ;
: FILL-CASE ( -- )
   s" a commit's stretch reads whether its bodies leave no cell of their slot or 62" T-LABEL
   START  63 0 do i WRITER STORE ['] LEAVING WITH-WRITER loop
   NEWEST STORE ['] CHECK WITH-READ
   s" and so where tree pages have the check before PAGE-VERSION's" T-LABEL
   ['] OLD-PAGES ON-PAGES  NEWEST STORE ['] CHECK WITH-READ ;
: TWO-PUT ( -- ) 5 KIND 5 40 DATA$ PUT-BODY  6 KIND 6 40 DATA$ PUT-BODY ;
\ Zeros from place `at` to its slot's end.
: CLEARED-FROM ( n fd -- ) {: at:n f:fd :}
   at PAGE-BYTES /mod {: off:n id:n :}
   f id WAS SLOT-READ
   PAGE-BYTES off ?do 0 >U8 WAS i + c! loop
   f id WAS SLOT-WRITTEN ;
: CLEARED-CASE ( -- )
   s" a commit's last body turned into zeros to its slot's end is refused" T-LABEL
   ['] TWO-PUT MADE
   NEWEST STORE [: 6 GET TTRUE ;] WITH-READ ['] CLEARED-FROM ON-PAGES
   NEWEST STORE [: [: 2 COMMITTED-END @ ANSWERED ;] catch E-CORRUPT T= ;] WITH-READ ;
\ Commit 2's fill given the check of commit 1's.
: CHECK-MOVED ( fd -- ) {: f:fd :}
   f 1 FIRST-SLOT WAS SLOT-READ  f 2 FIRST-SLOT NOW SLOT-READ
   WAS PAGE-BYTES 8 - +  NOW PAGE-BYTES 8 - +  8 BYTE-COPY
   f 2 FIRST-SLOT NOW SLOT-WRITTEN ;
: MOVED-CASE ( -- )
   s" the check of another slot's fill, of as many zeros, is refused" T-LABEL
   START  2 0 do 9 WRITER STORE ['] LEAVING WITH-WRITER loop
   ['] CHECK-MOVED ON-PAGES
   NEWEST STORE [: [: 2 FIRST-SLOT 2 ROOT-SLOT ANSWERED ;] catch E-CORRUPT T= ;] WITH-READ ;
TYPED-VARIABLE BEFORE database
: OLD-FORM-CASE ( -- )
   s" a store of an earlier form is refused, not told dead" T-LABEL
   s" test/fixtures/db-old/open/pages" s" test/fixtures/db-old/open/root" BEFORE CONFIGURE
   BEFORE [: [: [: 1 COMMITTED-END @ ANSWERED ;] catch E-FORMAT T= ;] OLD-SNAPSHOT ;] WITH-SESSION ;

: TOLD ( str n -- ) {: what:str n:n :} what type n FMT:.INT ;
: CASES ( -- )
   FORGED-CASE LATER-CASE FILL-CASE CLEARED-CASE MOVED-CASE OLD-FORM-CASE
   s" a stretch holds what a walk of the tree reaches there" T-LABEL
   40 [: AGREES ;] KEPT
   HIGHEST @ 2 >= TTRUE  LONG-BODIES @ 0<> TTRUE
   OLDER @ 0<> TTRUE  OPENED @ 0<> TTRUE
   s" and so in a tree of four levels" T-LABEL
   2 [: TALL ;] KEPT
   HIGHEST @ 3 >= TTRUE
   s" bodies=" BODIES-ALIVE @ TOLD  s"  long=" LONG-BODIES @ TOLD
   s"  pages=" PAGES-ALIVE @ TOLD  s"  dead bytes=" BYTES-DEAD @ TOLD
   s"  under older roots=" OLDER @ TOLD  s"  in transactions=" OPENED @ TOLD
   s"  refusals=" REFUSALS @ TOLD  s"  levels=" HIGHEST @ 1+ TOLD cr ;
T-RESET
SETUP
: RUN-ALL ( -- ) ['] CASES [: DIR$ FS:REMOVE-TREE ;] finally ;
RUN-ALL
T-REPORT
;package
;package
