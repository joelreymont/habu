\ room.f - the old room of a store's file: the places outside the young room
\ (where each commit is written in one piece), which hold what outlived it and
\ are written again once dead. This says which stretch a thing gets, what is
\ free after things went, what one commit records of both, and makes a room
\ again from a base and the records after it. It reads and writes no file.
\
\ Places are DB's positions, the file's first byte at PAGE-BYTES, and lengths
\ bytes, both multiples of 8. A hole is a free stretch; no two touch. A thing
\ takes the least hole that holds it, of equal ones the lowest, which keeps the
\ file short, and leaves the rest of it free on both sides. A page needs a
\ multiple of PAGE-BYTES in the file to stand at, and a run, a commit the young
\ room has no place for, one of RUN-BYTES; the least hole for a run is the one
\ with the fewest RUN-BYTES to give at such multiples. A body takes a hole that
\ a page fits only where no other holds it: bodies that cut such holes leave
\ pages none, and the file grows. Where no hole holds a thing the file grows,
\ by what the free stretch before its end lacks.
\
\ A commit is the takes and frees since the last COMMIT or ABORT. What
\ generation g freed is held until OLDEST! says that no generation before g is
\ read any more: then it joins the holes.
\
\ The caller promises:
\ - One writer at a time, from before it brings the room up to the last durable
\   root, by every record in order, until COMMIT or ABORT.
\ - It frees only what that root reaches or the open commit took, each byte
\   once over all generations, a run whole or by its parts, and nothing in the young room.
\ - RECORD+ comes after the commit's last take and free, and its text is kept
\   under the generation after the last. COMMIT waits until the new root is
\   durable.
\ - OLDEST! g: no reader in any process is before g or will be. So a reader is
\   counted before it reads the root, or reads the root again once counted.
\ - A root older than the last durable one is never read again after a crash.
\ - BASE+ comes before the first take of the commit that keeps its text. That
\   commit's record is needed beside it, those before only until its root is
\   durable.
\ - Lengths are above 0. After E-CORRUPT the commit is not published, and the
\   room is made again.
\ A record or base is read only from a body whose check passed: a byte changed
\ in one is that check's to find, as the text may still say a room, another.
\
\ A list of stretches is, for each in the order of place, its distance from
\ the end of the one before and its length, in units of 8 bytes, then a 0. A
\ record is how many generations before its own commit's were still read, its
\ list of what was taken and its list of what was freed. A base is the last
\ generation, the end, how many generations before the last were still read,
\ the list of holes, and for each generation held its distance from the one
\ before, the first's from the oldest read, and its list, then a 0. Every
\ number is as UINT! writes it.
\
\ Every set of stretches here is a treap: a search tree on its pairs and a
\ heap on RANK, a hash of the pair, so its depth is about twice the logarithm
\ of its size whatever was done to it.
\ STORAGE CLASS. CALLER-OWNED: a room and all it holds live in the caller's
\ arena; the nodes a change leaves are taken again before new ones.
require src/lib/arena.f
require src/lib/db.f
require src/lib/reason.f
require src/lib/string.f
require src/lib/vector.f

package DB
private
package ROOM

\ ---- a set of pairs, in their order
STRUCTURE node DERIVE addr
   FIELD first n
   FIELD second n
   FIELD left ^node
   FIELD right ^node
;STRUCTURE
ARENA NODES node

public
STRUCTURE room OPAQUE DERIVE addr
   FIELD arena ^ARENA:arena
   FIELD spare ^node      \ nodes to take again, by their left
   FIELD places ^node     \ the holes, (place, length)
   FIELD sizes ^node      \ those no page fits, (length, place)
   FIELD page-sizes ^node \ the others, (length, place)
   FIELD runs ^node       \ those a run fits, (RUNS-IN, place)
   FIELD taken ^node      \ by the open commit, joined, (place, length)
   FIELD freed ^node      \ the same
   FIELD held ^node       \ (generation, 0), the oldest first: its set at left, the next at right
   FIELD held-end ^^node  \ where the next one goes
   FIELD end n            \ of the file
   FIELD end-was n        \ at the last commit
   FIELD last n           \ the last commit's generation
   FIELD oldest n         \ the oldest generation still read, at most last
;STRUCTURE
ARENA ROOMS room
private

: NEW-NODE ( n n ^room -- ^node ) {: x:n y:n r:^room :}
   r ROOM-SPARE @ dup NULL-PTR = if
      drop r ROOM-ARENA @ NODES-NEW
   else dup NODE-LEFT @ r ROOM-SPARE ! then {: t:^node :}
   x t NODE-FIRST !  y t NODE-SECOND !
   NULL-PTR t NODE-LEFT !  NULL-PTR t NODE-RIGHT ! t ;
: SPARE ( ^node ^room -- ) {: t:^node r:^room :}
   r ROOM-SPARE @ t NODE-LEFT !  t r ROOM-SPARE ! ;
: SPARE-ALL ( ^node ^room -- ) {: t:^node r:^room :}
   t NULL-PTR = if exit then
   t NODE-LEFT @ r RECURSE  t NODE-RIGHT @ r RECURSE  t r SPARE ;
\ Visits the pairs in order; the set stays as it is meanwhile.
: EACH ( R ^node [ R n n -- R ] -- R ) {: t:^node visit :}
   t NULL-PTR = if exit then
   t NODE-LEFT @ visit RECURSE
   t NODE-FIRST @ t NODE-SECOND @ visit execute
   t NODE-RIGHT @ visit RECURSE ;

\ splitmix64's last steps.
: RANK ( ^node -- n ) {: t:^node :}
   t NODE-FIRST @ $9E3779B97F4A7C15 * t NODE-SECOND @ +
   dup 30 rshift xor $BF58476D1CE4E5B9 *
   dup 27 rshift xor $94D049BB133111EB *
   dup 31 rshift xor ;
\ Whether t's pair comes before (x, y).
: BEFORE? ( ^node n n -- bool ) {: t:^node x:n y:n :}
   t NODE-FIRST @ {: a:n :}
   a x = if t NODE-SECOND @ y < else a x < then ;
\ The least pair not before (x, y), NULL-PTR for none.
: AT-LEAST ( n n ^node -- ^node ) {: x:n y:n top:^node :}
   NULL-PTR top begin dup NULL-PTR <> while {: best:^node t:^node :}
      t x y BEFORE? if best t NODE-RIGHT @ else t t NODE-LEFT @ then
   repeat drop ;
\ The greatest pair before (x, y), NULL-PTR for none.
: UNDER ( n n ^node -- ^node ) {: x:n y:n top:^node :}
   NULL-PTR top begin dup NULL-PTR <> while {: best:^node t:^node :}
      t x y BEFORE? if t t NODE-RIGHT @ else best t NODE-LEFT @ then
   repeat drop ;

\ Parts t's pairs: those before (x, y) at low, the others at high.
: SPLIT ( ^node n n ^^node ^^node -- )
   {: t:^node x:n y:n low:^^node high:^^node :}
   t NULL-PTR = if NULL-PTR low ! NULL-PTR high ! exit then
   t x y BEFORE? if
      t low !  t NODE-RIGHT @ x y t NODE-RIGHT high RECURSE
   else
      t high !  t NODE-LEFT @ x y low t NODE-LEFT RECURSE
   then ;
\ Puts at `at` the pairs of low and of high, every one of low before high's.
: MELD ( ^node ^node ^^node -- ) {: low:^node high:^node at:^^node :}
   low NULL-PTR = if high at ! exit then
   high NULL-PTR = if low at ! exit then
   low RANK high RANK > if
      low at !  low NODE-RIGHT @ high low NODE-RIGHT RECURSE
   else
      high at !  low high NODE-LEFT @ high NODE-LEFT RECURSE
   then ;
\ From the link of a node to the one under it that leads to (x, y).
: STEP ( ^^node n n -- ^^node ) {: at:^^node x:n y:n :}
   at @ {: t:^node :}
   t x y BEFORE? if t NODE-RIGHT else t NODE-LEFT then ;
: OUTRANKS? ( ^node n -- bool ) {: t:^node rank:n :}
   t NULL-PTR = if false else t RANK rank > then ;
: INSERT ( n n ^^node ^room -- ) {: x:n y:n top:^^node r:^room :}
   x y r NEW-NODE {: new:^node :}  new RANK {: rank:n :}
   top begin dup @ rank OUTRANKS? while x y STEP repeat {: at:^^node :}
   at @ x y new NODE-LEFT new NODE-RIGHT SPLIT  new at ! ;
: PAIR? ( ^node n n -- bool ) {: t:^node x:n y:n :}
   t NODE-FIRST @ x = t NODE-SECOND @ y = and ;
\ (x, y) is in the set.
: REMOVE ( n n ^^node ^room -- ) {: x:n y:n top:^^node r:^room :}
   top begin dup @ x y PAIR? 0= while x y STEP repeat {: at:^^node :}
   at @ {: t:^node :}
   t NODE-LEFT @ t NODE-RIGHT @ at MELD  t r SPARE ;

\ ---- sets of stretches, (place, length)
\ Where the stretch of t that ends at `at` begins, else `at`.
: LOW-END ( n ^node -- n ) {: at:n t:^node :}
   at 0 t UNDER {: low:^node :}
   low NULL-PTR = if at exit then
   low NODE-FIRST @ dup low NODE-SECOND @ + {: from:n to:n :}
   to at > if
      s" a stretch of the old room overlaps the one before it" FILE-REASON E-CORRUPT REASON:STOP
   then
   to at = if from else at then ;
\ Where the stretch of t that begins at the end of (at, len) ends, else that end.
: HIGH-END ( n n ^node -- n ) {: at:n len:n t:^node :}
   at len + {: to:n :}
   at 0 t AT-LEAST {: high:^node :}
   high NULL-PTR = if to exit then
   high NODE-FIRST @ {: from:n :}
   from to < if
      s" a stretch of the old room overlaps the one after it" FILE-REASON E-CORRUPT REASON:STOP
   then
   from to = if from high NODE-SECOND @ + else to then ;
\ Throws E-CORRUPT if a stretch of t meets (at, len).
: APART ( n n ^node -- ) {: at:n len:n t:^node :}
   at t LOW-END drop  at len t HIGH-END drop ;
\ Adds a stretch, none of it in t yet, joined with those it touches, by the
\ words that drop one of t's and add one.
: ADD-JOINED ( n n ^node [ n n -- ] [ n n -- ] -- )
   {: at:n len:n t:^node drop-one add-one :}
   at t LOW-END {: from:n :}  at len t HIGH-END {: to:n :}
   at len + {: mid:n :}
   from at < if from at from - drop-one execute then
   mid to < if mid to mid - drop-one execute then
   from to from - add-one execute ;
: NOTE ( n n ^^node ^room -- ) {: top:^^node r:^room :}
   top @ [: top r REMOVE ;] [: top r INSERT ;] ADD-JOINED ;

4096 constant RUN-BYTES
\ The first place from n up at a multiple of unit, a power of two, in the file.
: UP ( n n -- n ) {: n:n unit:n :}
   n PAGE-BYTES - unit 1- + unit negate and PAGE-BYTES + ;
: PAGE-FITS? ( n n -- bool ) {: at:n len:n :}
   at PAGE-BYTES UP PAGE-BYTES + at len + <= ;
\ How many RUN-BYTES the stretch (at, len) holds where a run may stand, 0 or
\ less for none.
: RUNS-IN ( n n -- n ) {: at:n len:n :}
   at len + PAGE-BYTES - RUN-BYTES /
   at RUN-BYTES UP PAGE-BYTES - RUN-BYTES / - ;
: SIZES-FOR ( n n ^room -- ^^node ) {: r:^room :}
   PAGE-FITS? if r ROOM-PAGE-SIZES else r ROOM-SIZES then ;
\ Throws E-CORRUPT for a stretch that passes the file's end.
: INSIDE ( n n ^room -- ) {: at:n len:n r:^room :}
   at len + r ROOM-END @ > if
      s" a stretch of the old room runs past the file's end" FILE-REASON E-CORRUPT REASON:STOP
   then ;
: HOLE+ ( n n ^room -- ) {: at:n len:n r:^room :}
   at len r ROOM-PLACES r INSERT
   len at at len r SIZES-FOR r INSERT
   at len RUNS-IN dup 0 > if at r ROOM-RUNS r INSERT else drop then ;
: HOLE- ( n n ^room -- ) {: at:n len:n r:^room :}
   at len r ROOM-PLACES r REMOVE
   len at at len r SIZES-FOR r REMOVE
   at len RUNS-IN dup 0 > if at r ROOM-RUNS r REMOVE else drop then ;
: GIVE ( n n ^room -- ) {: r:^room :}
   r ROOM-PLACES @ [: r HOLE- ;] [: r HOLE+ ;] ADD-JOINED ;
\ Where the free stretch before the file's end begins, else that end.
: LAST-HOLE ( ^room -- n ) {: r:^room :}
   r ROOM-END @ r ROOM-PLACES @ LOW-END ;
: GROW ( n ^room -- ) {: to:n r:^room :}
   r ROOM-END @ {: end:n :}
   to end <= if exit then
   end to end - r GIVE  to r ROOM-END ! ;
\ Takes a stretch out of the hole that holds it.
: CUT ( n n ^room -- ) {: at:n len:n r:^room :}
   at 1+ 0 r ROOM-PLACES @ UNDER {: hole:^node :}
   hole NULL-PTR = if
      s" a stretch taken from the old room starts in no hole" FILE-REASON E-CORRUPT REASON:STOP
   then
   hole NODE-FIRST @ hole NODE-SECOND @ {: from:n size:n :}
   at len + {: mid:n :}  from size + {: to:n :}
   mid to > if
      s" a stretch taken from the old room runs past its hole" FILE-REASON E-CORRUPT REASON:STOP
   then
   from size r HOLE-
   from at < if from at from - r HOLE+ then
   mid to < if mid to mid - r HOLE+ then ;
: TAKE-AT ( n n ^room -- ) {: at:n len:n r:^room :}
   at len + r GROW  at len r CUT  at len r ROOM-TAKEN r NOTE ;
\ Takes len bytes at a multiple of unit in a hole found by size, or where the
\ file grows from for NULL-PTR.
: TAKE-IN ( ^node n n ^room -- n ) {: hole:^node len:n unit:n r:^room :}
   hole NULL-PTR = if r LAST-HOLE else hole NODE-SECOND @ then
   unit UP {: at:n :}  at len r TAKE-AT at ;

\ ---- lists of stretches
: UINT+ ( n ^VEC:vector<u8> -- ) {: v:^ :}
   v VEC:COUNT {: was:n :}
   v was 10 + VEC:RESIZE-N  v was VEC:AT {: p:^u8 :}
   p UINT! p - was + {: now:n :}  v now VEC:RESIZE-N ;
\ Writes the stretch at `at` after one that ended at from; answers its end.
: STRETCH+ ( n n n ^VEC:vector<u8> -- n ) {: from:n at:n len:n v:^ :}
   at from - 8 / v UINT+  len 8 / v UINT+  at len + ;
: LIST+ ( ^node ^VEC:vector<u8> -- ) {: t:^node v:^ :}
   0 t [: v STRETCH+ ;] EACH drop  0 v UINT+ ;
\ The number s starts with, and the rest of s.
: NEXT ( str -- str n ) {: s:str :}
   s STR:DATA s STR:LEN UINT@ {: n:n used:n :}
   s used s STR:LEN used - STR:SLICE n ;
: UNITS+ ( n n -- n ) {: from:n units:n :}
   units 60 rshift 0<> if
      s" a number in the old room's text is too large for a place" FILE-REASON E-CORRUPT REASON:STOP
   then
   units 8 * from + dup from < if
      s" a stretch in the old room's text ends past the largest place" FILE-REASON E-CORRUPT REASON:STOP
   then ;
\ The stretch that s says next after `from`, of length 0 at its list's end.
: NEXT-STRETCH ( n str -- str n n ) {: from:n s:str :}
   s NEXT {: s1:str gap:n :}
   gap 0= if s1 0 0 exit then
   s1 NEXT {: s2:str units:n :}
   units 0= if
      s" a stretch in the old room's text has no length" FILE-REASON E-CORRUPT REASON:STOP
   then
   from gap UNITS+ {: at:n :}
   s2 at at units UNITS+ at - ;
\ Visits the stretches of the list s starts with; answers the rest of s.
: EACH-LISTED ( R str [ R n n -- R ] -- R str ) {: s:str visit :}
   0 s NEXT-STRETCH begin dup 0<> while
      {: rest:str at:n len:n :}
      at len visit execute
      at len + rest NEXT-STRETCH
   repeat 2drop ;
: ALL-READ ( str -- )
   STR:LEN 0<> if
      s" the old room's text goes on past its end" FILE-REASON E-CORRUPT REASON:STOP
   then ;

\ ---- what is held
\ Holds t, a set of generation g freed, above every generation held.
: HOLD ( ^node n ^room -- ) {: t:^node g:n r:^room :}
   t NULL-PTR = if exit then
   g 0 r NEW-NODE {: h:^node :}
   t h NODE-LEFT !  h r ROOM-HELD-END @ !  h NODE-RIGHT r ROOM-HELD-END ! ;
: RELEASE-FIRST ( ^room -- ) {: r:^room :}
   r ROOM-HELD @ {: h:^node :}  h NODE-LEFT @ {: t:^node :}
   h NODE-RIGHT @ dup r ROOM-HELD !
   NULL-PTR = if r ROOM-HELD r ROOM-HELD-END ! then
   t [: r GIVE ;] EACH  t r SPARE-ALL  h r SPARE ;
: RELEASE? ( ^room -- bool ) {: r:^room :}
   r ROOM-HELD @ dup NULL-PTR = if drop false
   else NODE-FIRST @ r ROOM-OLDEST @ <= then ;
: OPEN? ( ^room -- bool ) {: r:^room :}
   r ROOM-TAKEN @ NULL-PTR <> r ROOM-FREED @ NULL-PTR <> or ;
: FORGET ( ^room -- ) {: r:^room :}
   r ROOM-TAKEN @ r SPARE-ALL  NULL-PTR r ROOM-TAKEN !
   NULL-PTR r ROOM-FREED ! ;

public
\ A room without a hole, of a file that ends at end, at generation g.
: NEW ( n n ^ARENA:arena -- ^room ) {: end:n g:n a:^ :}
   a ROOMS-NEW {: r:^room :}
   a r ROOM-ARENA !  r ROOM-HELD r ROOM-HELD-END !
   end r ROOM-END !  end r ROOM-END-WAS !
   g r ROOM-LAST !  g r ROOM-OLDEST ! r ;
\ Where a body of len bytes goes.
: TAKE ( n ^room -- n ) {: len:n r:^room :}
   len 0 r ROOM-SIZES @ AT-LEAST
   dup NULL-PTR = if drop len 0 r ROOM-PAGE-SIZES @ AT-LEAST then
   len 8 r TAKE-IN ;
\ Where a tree page goes.
: TAKE-PAGE ( ^room -- n ) {: r:^room :}
   PAGE-BYTES 0 r ROOM-PAGE-SIZES @ AT-LEAST
   PAGE-BYTES PAGE-BYTES r TAKE-IN ;
\ Where a run of len bytes, a multiple of RUN-BYTES, goes.
: TAKE-RUN ( n ^room -- n ) {: len:n r:^room :}
   len RUN-BYTES / 0 r ROOM-RUNS @ AT-LEAST
   len RUN-BYTES r TAKE-IN ;
\ The open commit needs the len bytes at `at` no more; no take of its own
\ gets them. E-CORRUPT, nothing changed, where some of them are a hole or this
\ commit freed them; what an earlier one freed and is held is not looked at.
: FREE ( n n ^room -- ) {: at:n len:n r:^room :}
   at len r INSIDE  at len r ROOM-PLACES @ APART
   at len r ROOM-FREED r NOTE ;
\ No generation before g is read any more: what those up to g freed joins the
\ holes. A g past the last commit's generation says that one; one before a g
\ stated earlier changes nothing.
: OLDEST! ( n ^room -- ) {: g:n r:^room :}
   g r ROOM-LAST @ min r ROOM-OLDEST @ max r ROOM-OLDEST !
   begin r RELEASE? while r RELEASE-FIRST repeat ;
\ Appends the open commit's record, whose generation is the last one's plus 1.
: RECORD+ ( ^VEC:vector<u8> ^room -- ) {: v:^ r:^room :}
   r ROOM-LAST @ r ROOM-OLDEST @ - v UINT+
   r ROOM-TAKEN @ v LIST+  r ROOM-FREED @ v LIST+ ;
\ The open commit is durable, or its record is read back.
: COMMIT ( ^room -- ) {: r:^room :}
   1 r ROOM-LAST +!
   r ROOM-FREED @ r ROOM-LAST @ r HOLD  r FORGET
   r ROOM-END @ r ROOM-END-WAS ! ;
\ What the open commit took is free again, what it freed is not; what
\ OLDEST! released stays free.
: ABORT ( ^room -- ) {: r:^room :}
   r ROOM-TAKEN @ [: r GIVE ;] EACH
   r ROOM-FREED @ r SPARE-ALL  r FORGET
   r LAST-HOLE {: from:n :}  r ROOM-END @ {: end:n :}
   r ROOM-END-WAS @ {: was:n :}
   was end < if
      from end from - r HOLE-  from was < if from was from - r HOLE+ then
      was r ROOM-END !
   then ;
\ Appends a base of the last commit; E-STATE while another is open.
: BASE+ ( ^VEC:vector<u8> ^room -- ) {: v:^ r:^room :}
   r OPEN? if E-STATE throw then
   r ROOM-LAST @ v UINT+  r ROOM-END @ 8 / v UINT+
   r ROOM-LAST @ r ROOM-OLDEST @ - v UINT+
   r ROOM-PLACES @ v LIST+
   r ROOM-OLDEST @ r ROOM-HELD @ begin dup NULL-PTR <> while
      {: before:n h:^node :}
      h NODE-FIRST @ {: g:n :}
      g before - v UINT+  h NODE-LEFT @ v LIST+
      g h NODE-RIGHT @
   repeat 2drop
   0 v UINT+ ;
\ Applies generation g's record to a room at g - 1; E-STATE while a commit is
\ open, E-CORRUPT for one that is not the next, is cut short or does not fit
\ the room. Its writer may have known older readers than this room was told of.
: REPLAY ( str n ^room -- ) {: record:str g:n r:^room :}
   r OPEN? if E-STATE throw then
   r ROOM-LAST @ 1+ g <> if
      s" the old room's record is not the next commit's" FILE-REASON E-CORRUPT REASON:STOP
   then
   record NEXT {: s:str back:n :}
   r ROOM-LAST @ back - r OLDEST!
   s [: r TAKE-AT ;] EACH-LISTED
   [: r FREE ;] EACH-LISTED ALL-READ
   r COMMIT ;
\ The room a base says; E-CORRUPT for one cut short or no base.
: FROM-BASE ( str ^ARENA:arena -- ^room ) {: base:str a:^ :}
   base NEXT {: s1:str last:n :}  s1 NEXT {: s2:str units:n :}
   s2 NEXT {: s3:str back:n :}
   0 units UNITS+ last a NEW {: r:^room :}
   last back - r ROOM-OLDEST !
   s3 [: 2dup r INSIDE r HOLE+ ;] EACH-LISTED
   last back - swap NEXT begin dup 0<> while
      {: before:n s:str gap:n :}
      before gap + {: g:n :}
      s [: r FREE ;] EACH-LISTED {: rest:str :}
      r ROOM-FREED @ g r HOLD  NULL-PTR r ROOM-FREED !
      g rest NEXT
   repeat drop ALL-READ
   last > if
      s" the old room's base holds a generation after its last" FILE-REASON E-CORRUPT REASON:STOP
   then r ;
;package
;package
