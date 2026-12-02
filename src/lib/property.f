\ property.f - property-based tests in `package PROP`.
\ The PRNG is a deterministic LCG, so a seed reproduces a run.
\ A property that runs generated checked source owns its own audited `evaluate`
\ boundary; generators stay checked.
\
\ CHECK runs a property, a `[ -- bool ]` that draws its case through RND% and
\ RND, once per case; a case fails when the property answers false or throws.
\ FAIL, and AGREE or AGREE$ on a mismatch, throw E-CASE-FAILED with a reason
\ the report prints in place of the code.
\ A draw depends on MODE:
\   PLAIN      from the LCG, nothing recorded; at load and after CHECK.
\   DRAWING    from the LCG, appended to SEEN; while CHECK runs a case.
\   REPLAYING  from the candidate tape TRY, held below the bound asked for and
\              zero past its end, appended to SEEN; from the first failing
\              case until CHECK returns.
\ CHECK catches every throw of the property and returns in PLAIN.
\
\ Reduction: BEST starts as the failing case's tape. Two passes repeat until a
\ round changes nothing: delete drops each run of k draws, k from the largest
\ power of two that fits down to 1, from the tape's end to its start; lower
\ tries each draw at zero, else halves it toward the lowest value that still
\ fails. A candidate replaces BEST only when the property fails and the tape
\ it drew is shorter than BEST, or as long and lower at the first difference.
\ That order has no infinite descent, so reduction ends. BEST is replayed
\ last, so the note and the test's own state are those of the reported case.
\
\ A generator fed zeros ends and yields its simplest value: a repeat stops on
\ a zero draw, and a list draws a continue flag before each element
\ (`begin 24 PROP:RND% 0<> while ... repeat`), so deleting draws removes one
\ element anywhere. A list whose length is drawn first reduces from its tail
\ and by value. A draw that says where in what earlier draws built (a cut, an
\ index, a count), or a part named by its position, changes meaning when an
\ earlier part is deleted, so reduction stalls: draw it beside the part it
\ concerns, from that part's own size.
\
\ STORAGE CLASS. PROCESS-WIDE: the seed, count, mode, tapes, note, reason and
\ source buffer are static; one task runs a property at a time.

require src/lib/error.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/vector.f

package PROP

public

1 constant DEFAULT-SEED

\ How many cases a property runs and the seed its first case starts from.
STRUCTURE config DERIVE addr
   FIELD count n
   FIELD seed n
;STRUCTURE

private

50000 constant MAX-COUNT

$7FFFFFFF constant PROP-SEED-MASK
1103515245 constant PROP-LCG-A
12345 constant PROP-LCG-C

4096 constant BUF-CAP

255 constant PROP-BYTE-MAX
48 constant PROP-ZERO
34 constant QUOTE
92 constant BACKSLASH

-2702 s" a property case failed with a reason" ERROR:CODE E-CASE-FAILED

variable PROP-SEED
variable PROP-COUNT

create PROP-BUF BUF-CAP allot
variable PROP-BUF-LEN

0 constant PLAIN
1 constant DRAWING
2 constant REPLAYING

variable MODE
variable CODE
variable CHANGED
variable POS
TYPED-VARIABLE SEEN-VEC ^VEC:vector<n>
TYPED-VARIABLE BEST-VEC ^VEC:vector<n>
TYPED-VARIABLE TRY-VEC ^VEC:vector<n>
TYPED-VARIABLE NOTE-VEC ^VEC:vector<u8>
TYPED-VARIABLE REASON-VEC ^VEC:vector<u8>

: TAPE ( ^^VEC:vector<n> -- ^VEC:vector<n> )
   {: cell:^ :}
   cell @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] n VEC:NEW cell ! then
   cell @ ;

: SEEN ( -- ^VEC:vector<n> ) SEEN-VEC TAPE ;
: BEST ( -- ^VEC:vector<n> ) BEST-VEC TAPE ;
: TRY ( -- ^VEC:vector<n> ) TRY-VEC TAPE ;

: TEXT ( ^^VEC:vector<u8> -- ^VEC:vector<u8> )
   {: cell:^ :}
   cell @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] u8 VEC:NEW cell ! then
   cell @ ;

: NOTED ( -- ^VEC:vector<u8> ) NOTE-VEC TEXT ;
: REASON ( -- ^VEC:vector<u8> ) REASON-VEC TEXT ;

: COPY ( ^VEC:vector<n> ^VEC:vector<n> -- )
   {: a:^ b:^ :}
   b a VEC:COUNT VEC:RESIZE
   a VEC:COUNT 0 ?do a i VEC:AT @  b i VEC:AT ! loop ;

: SMALLER? ( ^VEC:vector<n> ^VEC:vector<n> -- bool )
   {: a:^ b:^ :}
   a VEC:COUNT b VEC:COUNT <> if a VEC:COUNT b VEC:COUNT < exit then
   a VEC:COUNT 0 ?do
      a i VEC:AT @  b i VEC:AT @ {: x:n y:n :}
      x y <> if x y < unloop exit then
   loop false ;

: PROP-CHECK-SEED ( n -- ) {: seed :}
   seed 0 < if E-PROP-SEED throw then
   seed PROP-SEED-MASK > if E-PROP-SEED throw then ;

: PROP-CHECK-COUNT ( n -- ) {: count :}
   count 0 < if E-PROP-SEED throw then
   count MAX-COUNT > if E-PROP-SEED throw then ;

public

: RUN-RESET ( n n -- ) {: seed:n count:n :}
   seed PROP-CHECK-SEED
   count PROP-CHECK-COUNT
   seed PROP-SEED !
   count PROP-COUNT ! ;

: SEED! ( n -- )
   dup PROP-CHECK-SEED
   PROP-SEED ! ;

: COUNT@ ( -- n )
   PROP-COUNT @ ;

private

: STEP ( -- n )
   PROP-SEED @ PROP-LCG-A * PROP-LCG-C + PROP-SEED-MASK and
   dup PROP-SEED ! ;

\ Fold the high bits into the short-cycling low bits before bounding.
\ This permutation keeps the full 31-bit range and the seed sequence.
: MIXED ( -- n ) STEP dup 16 rshift xor ;

\ A bound up to 2^31 takes one step, so a seed draws the cases it always
\ drew; a larger bound joins three steps into 63 bits.
: FRESH ( n -- n ) {: bound:n :}
   bound PROP-SEED-MASK 1+ <= if MIXED bound mod exit then
   MIXED 32 lshift  MIXED 1 lshift xor  MIXED xor  bound mod ;

: REPLAYED ( n -- n )
   {: bound:n :}
   SEEN VEC:COUNT {: at:n :}
   at TRY VEC:COUNT < if TRY at VEC:AT @ bound 1- min else 0 then ;

: KEPT ( n -- n )
   MODE @ PLAIN <> if dup SEEN VEC:PUSH ! then ;

public

: RND ( -- n )
   MODE @ REPLAYING = if PROP-SEED-MASK 1+ REPLAYED else STEP then KEPT ;

: RND% ( n -- n ) {: bound:n :}
   bound 0 <= if E-PROP-GENERATOR throw then
   MODE @ REPLAYING = if bound REPLAYED else bound FRESH then KEPT ;

private

\ Value k of lo..hi, lo < 0 < hi, counted out from zero: 0, 1, -1, 2,
\ -2, ..., then on along the longer side once the shorter one ends.
: OUTWARD ( n n n -- n )
   {: lo:n hi:n k:n :}
   hi lo negate min {: side:n :}
   k side 2 * > if
      hi side > if k side - else side k - then exit
   then
   k 1 and 0<> if k 1+ 2 / else k 2 / negate then ;

public

\ A value from lo to hi inclusive from one RND% draw. A lower draw gives
\ a value nearer zero, so reduction moves the value toward zero.
: BETWEEN ( n n -- n )
   {: lo:n hi:n :}
   lo hi > if E-PROP-GENERATOR throw then
   hi lo - 1+ RND% {: k:n :}
   lo 0 >= if lo k + exit then
   hi 0 <= if hi k - exit then
   lo hi k OUTWARD ;

private

: BUF-CHECK-ROOM ( n -- ) {: add:n :}
   add 0 < if E-PROP-CAPACITY throw then
   add BUF-CAP PROP-BUF-LEN @ - > if E-PROP-CAPACITY throw then ;

public

: BUF-RESET ( -- )
   0 PROP-BUF-LEN ! ;

: BUF+ ( str -- ) {: s:str :}
   s STR:LEN BUF-CHECK-ROOM
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ PROP-BUF PROP-BUF-LEN @ + c!
      PROP-BUF-LEN @ 1+ PROP-BUF-LEN !
      1+
   repeat drop ;

: BUF-C+ ( n -- ) {: c:n :}
   c 0 < if E-PROP-GENERATOR throw then
   c PROP-BYTE-MAX > if E-PROP-GENERATOR throw then
   1 BUF-CHECK-ROOM
   c PROP-BUF PROP-BUF-LEN @ + c!
   PROP-BUF-LEN @ 1+ PROP-BUF-LEN ! ;

: DIGIT+ ( n -- ) {: digit:n :}
   digit 0 < if E-PROP-GENERATOR throw then
   digit 9 > if E-PROP-GENERATOR throw then
   digit PROP-ZERO + BUF-C+ ;

: BUF$ ( -- str )
   PROP-BUF PROP-BUF-LEN @ >str ;

private

: ESCAPED? ( n -- bool )
   {: c:n :}
   c STR:SPACE <  c 126 >  or  c BACKSLASH =  or ;

\ The index of the first byte from n that ESCAPED? holds, else the length.
: PLAIN-END ( str n -- n )
   {: s:str at:n :}
   s STR:LEN at ?do
      s STR:DATA i + c@ ESCAPED? if i unloop exit then
   loop s STR:LEN ;

: ESCAPE+ ( n ^VEC:vector<u8> -- )
   {: c:n v:^ :}
   s" \x" v VEC:APPEND  c 2 FMT:HEX-WIDTH$ v VEC:APPEND ;

\ Appends the bytes, each one ESCAPED? holds written as \xHH, so a report
\ line shows every byte and stays one line.
: ESCAPED+ ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   0 begin dup s STR:LEN < while
      {: at:n :}
      s at PLAIN-END {: end:n :}
      s at end at - STR:SLICE v VEC:APPEND
      end s STR:LEN < if s STR:DATA end + c@ v ESCAPE+  end 1+ else end then
   repeat drop ;

: REASON+ ( str -- ) REASON ESCAPED+ ;
: START-REASON ( str -- ) REASON 0 VEC:RESIZE  REASON+ ;

: QUOTED+ ( str -- )
   QUOTE REASON VEC:PUSH c!  REASON+  QUOTE REASON VEC:PUSH c! ;

: UNEQUAL ( n n str -- )
   {: got:n want:n what:str :}
   what START-REASON
   s" : got " REASON+  got FMT:INT$ REASON+
   s"  want " REASON+  want FMT:INT$ REASON+
   E-CASE-FAILED throw ;

: UNEQUAL$ ( str str str -- )
   {: got:str want:str what:str :}
   what START-REASON
   s" : got " REASON+  got QUOTED+  s"  want " REASON+  want QUOTED+
   E-CASE-FAILED throw ;

public

\ Adds to the text that names the running case in a failure's report, each
\ byte outside printable ASCII, and the backslash, written as \xHH.
: NOTE ( str -- )
   NOTED ESCAPED+ ;

\ Notes "label n; ".
: NOTE-N ( str n -- )
   {: label:str n:n :}
   label NOTE  n FMT:INT$ NOTE  s" ; " NOTE ;

\ Ends the running case as failed; the report prints the reason. Outside
\ CHECK it is a throw of a code private to PROP.
: FAIL ( str -- )
   START-REASON  E-CASE-FAILED throw ;

\ Fails the case with "what: got G want W" unless got equals want.
: AGREE ( n n str -- )
   {: got:n want:n what:str :}
   got want <> if got want what UNEQUAL then ;

\ AGREE for two texts, each quoted and escaped as NOTE escapes.
: AGREE$ ( str str str -- )
   {: got:str want:str what:str :}
   got want STR:= 0= if got want what UNEQUAL$ then ;

private

: FAILS? ( [ -- bool ] -- bool )
   {: p :}
   SEEN 0 VEC:RESIZE  NOTED 0 VEC:RESIZE  REASON 0 VEC:RESIZE
   p catch {: code:n :}
   code CODE !
   code 0<> if drop true exit then
   0= ;

: ACCEPT? ( [ -- bool ] -- bool )
   {: p :}
   p FAILS? if SEEN BEST SMALLER? else false then
   dup if SEEN BEST COPY  true CHANGED ! then ;

\ TRY becomes BEST without the n draws from n.
: WITHOUT ( n n -- )
   {: at:n k:n :}
   TRY 0 VEC:RESIZE
   BEST VEC:COUNT 0 ?do
      i at <  i at k + >=  or if BEST i VEC:AT @  TRY VEC:PUSH ! then
   loop ;

: DELETE-BY ( [ -- bool ] n -- )
   {: p k:n :}
   BEST VEC:COUNT k - POS !
   begin POS @ 0 >= while
      POS @ k WITHOUT  p ACCEPT? drop
      POS @ k -  BEST VEC:COUNT k -  min POS !
   repeat ;

: DELETE-PASS ( [ -- bool ] -- )
   {: p :}
   1 begin dup 2 * BEST VEC:COUNT <= while 2 * repeat
   begin dup 0 > while p over DELETE-BY  2 / repeat drop ;

\ TRY becomes BEST with draw n set to n.
: WITH ( n n -- )
   {: at:n v:n :}
   BEST TRY COPY  v TRY at VEC:AT ! ;

: GAP? ( n n -- bool )
   {: at:n lo:n :}
   at BEST VEC:COUNT < if BEST at VEC:AT @ lo - 1 > else false then ;

: LOWER ( [ -- bool ] n -- )
   {: p at:n :}
   at BEST VEC:COUNT >= if exit then
   BEST at VEC:AT @ 0= if exit then
   at 0 WITH  p ACCEPT? drop
   0 begin at over GAP? while
      dup BEST at VEC:AT @ + 2 / {: lo:n mid:n :}
      at mid WITH  p ACCEPT? if lo else mid then
   repeat drop ;

: LOWER-PASS ( [ -- bool ] -- )
   {: p :}
   BEST VEC:COUNT 0 ?do
      i BEST VEC:COUNT < if p i LOWER then
   loop ;

: REDUCE ( [ -- bool ] -- )
   {: p :}
   SEEN BEST COPY
   REPLAYING MODE !
   begin
      false CHANGED !
      p DELETE-PASS  p LOWER-PASS
   CHANGED @ 0= until
   BEST TRY COPY  p FAILS? drop ;

\ How the reported case ended: FAIL's reason, or another throw's code.
: ENDED ( n -- )
   {: code:n :}
   code E-CASE-FAILED = if
      s" prop:   failed: " type REASON VEC:BYTES type cr exit
   then
   code 0= if exit then
   s" prop:   threw " type code FMT:.INT space
   code ERROR:NAME$ type cr ;

\ The seed is the LCG's state when the failing case began, so a CHECK from it
\ fails at case 1.
: REPORT ( n n n -- )
   {: seed:n at:n count:n :}
   s" prop: case " type at 1+ FMT:.INT s"  of " type count FMT:.INT
   s"  failed, seed " type seed FMT:.INT
   s" ; its smallest failing form:" type cr
   NOTED VEC:COUNT 0 > if s" prop:   " type NOTED VEC:BYTES type cr then
   CODE @ ENDED
   s" prop:   rerun: seed " type seed FMT:.INT cr ;

public

\ Runs the config's cases from its seed; false after a failing one, reduced
\ and reported.
: CHECK ( ^config [ -- bool ] -- bool )
   {: cfg:^config p :}
   cfg PROP-CONFIG:SEED @ SEED!
   cfg PROP-CONFIG:COUNT @ {: count:n :}
   count 1 < if E-PROP-SEED throw then
   true count 0 ?do
      DRAWING MODE !
      PROP-SEED @ {: seed:n :}
      p FAILS? if
         p REDUCE
         seed i count REPORT
         drop false leave
      then
   loop
   PLAIN MODE ! ;

;package
