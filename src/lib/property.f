\ property.f - property-based tests in `package PROP`.
\ The PRNG is a deterministic LCG, so a seed reproduces a run.
\ A property that runs generated checked source owns its own audited `evaluate`
\ boundary; generators stay checked.
\
\ CHECK runs a property, a `[ -- bool ]` that draws its case through RND%,
\ BETWEEN, MORE? and RND, once per case; a case fails when the property
\ answers false or throws.
\ FAIL, and AGREE or AGREE$ on a mismatch, throw E-CASE-FAILED with a reason
\ the report prints in place of the code; another throw's report prints its
\ code, the code's name and the text the throw stated, if any.
\
\ A draw asks for a range lo..hi. A value's rank is its place in the range,
\ counted from 0 at the simplest value: up from lo when lo >= 0, down from hi
\ when hi <= 0, else 0, 1, -1, 2, -2, ... and on along the longer side once
\ the shorter one ends. A tape holds each draw's value with its range, and
\ marks a draw of MORE?, which starts a list element.
\ A draw depends on MODE:
\   PLAIN      from the LCG, nothing recorded; at load and after CHECK.
\   DRAWING    from the LCG, appended to SEEN; while CHECK runs a case.
\   REPLAYING  the value at its place on the candidate tape TRY when the
\              range asked for holds it, else the range's simplest value,
\              appended to SEEN; from the first failing case until CHECK
\              returns.
\ CHECK catches every throw of the property and returns in PLAIN.
\
\ Reduction: BEST starts as the failing case's tape. Three passes repeat until
\ a round changes nothing: elements drops, from each mark, runs of 1, 2, 4,
\ ... elements and the run to the end, marks from the tape's end to its
\ start; delete drops each run of k draws, k from the largest power of two
\ that fits down to 1, from the tape's end to its start; lower tries each
\ draw at rank zero, else halves its rank toward the lowest that still
\ fails. A candidate replaces BEST only when the property fails as the first
\ failing case did, answering false or throwing its code (E-CASE-FAILED by
\ code alone, as its reason holds values that change as the case shrinks),
\ and the tape it drew is shorter than BEST, or as long and of lower rank at
\ the first difference. That order has no infinite descent, so reduction
\ ends. A value replays wherever its range still holds it, so a changed draw
\ that picks a later draw's range, such as a coin, leaves that later value as
\ it was. BEST is replayed last, so the note and the test's own state are
\ those of the reported case. The report prints the failure BEST's own run
\ met; a property that keeps state between runs may pass or fail another way
\ on that replay, and the report then names how the replay ended.
\
\ A generator whose every draw gives its range's simplest value ends and
\ yields its simplest value: a repeat stops on a draw of rank zero, and a list
\ draws MORE? before each element
\ (`begin 24 PROP:MORE? while ... repeat`). In the reported case, deleting
\ from any element's start 1, 2, 4, ... whole elements, however many draws
\ each takes, or all draws to the tape's end, makes the case pass or draw no
\ smaller tape. A list whose
\ length is drawn first reduces from its tail and by value. A draw that says
\ where in what earlier draws built (a cut, an index, a count), or a part
\ named by its position, changes meaning when an earlier part is deleted, so
\ reduction stalls: draw it beside the part it concerns, from that part's
\ own size.
\
\ STORAGE CLASS. PROCESS-WIDE: the seed, count, mode, tapes, note, reason and
\ value buffer are static; one task runs a property at a time.

require src/lib/error.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/reason.f
require src/lib/unicode/visible.f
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

$7FFFFFFF constant PROP-SEED-MASK
1103515245 constant PROP-LCG-A
12345 constant PROP-LCG-C

255 constant PROP-BYTE-MAX
48 constant PROP-ZERO
34 constant QUOTE

-2702 s" a property case failed with a reason" ERROR:CODE E-CASE-FAILED

variable PROP-SEED
variable PROP-COUNT

0 constant PLAIN
1 constant DRAWING
2 constant REPLAYING

variable MODE
variable CODE
variable CHANGED
variable POS

\ A draw on a tape: the value it gave, the range lo..hi it asked for and
\ whether MORE? drew it, starting a list element.
STRUCTURE draw DERIVE addr
   FIELD val n
   FIELD lo n
   FIELD hi n
   FIELD mark bool
;STRUCTURE

TYPED-VARIABLE SEEN-VEC ^VEC:vector<draw>
TYPED-VARIABLE BEST-VEC ^VEC:vector<draw>
TYPED-VARIABLE TRY-VEC ^VEC:vector<draw>
TYPED-VARIABLE NOTE-VEC ^VEC:vector<u8>
TYPED-VARIABLE REASON-VEC ^VEC:vector<u8>
TYPED-VARIABLE HELD-VEC ^VEC:vector<u8>
TYPED-VARIABLE GENERATED-VEC ^VEC:vector<u8>
variable HELD-CODE

: TAPE ( ^^VEC:vector<draw> -- ^VEC:vector<draw> )
   {: cell:^ :}
   cell @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] draw VEC:NEW cell ! then
   cell @ ;

: SEEN ( -- ^VEC:vector<draw> ) SEEN-VEC TAPE ;
: BEST ( -- ^VEC:vector<draw> ) BEST-VEC TAPE ;
: TRY ( -- ^VEC:vector<draw> ) TRY-VEC TAPE ;

: TEXT ( ^^VEC:vector<u8> -- ^VEC:vector<u8> )
   {: cell:^ :}
   cell @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] u8 VEC:NEW cell ! then
   cell @ ;

: NOTED ( -- ^VEC:vector<u8> ) NOTE-VEC TEXT ;
: REASON ( -- ^VEC:vector<u8> ) REASON-VEC TEXT ;
: HELD ( -- ^VEC:vector<u8> ) HELD-VEC TEXT ;
: GENERATED ( -- ^VEC:vector<u8> ) GENERATED-VEC TEXT ;

: COPY-DRAW ( ^draw ^draw -- )
   {: from:^ to:^ :}
   from DRAW-VAL @ to DRAW-VAL !
   from DRAW-LO @ to DRAW-LO !
   from DRAW-HI @ to DRAW-HI !
   from DRAW-MARK @ to DRAW-MARK ! ;

: COPY ( ^VEC:vector<draw> ^VEC:vector<draw> -- )
   {: a:^ b:^ :}
   b a VEC:COUNT VEC:RESIZE-N
   a VEC:COUNT 0 ?do a i VEC:AT  b i VEC:AT COPY-DRAW loop ;

\ The value of rank k in lo..hi, lo < 0 < hi.
: OUTWARD ( n n n -- n )
   {: lo:n hi:n k:n :}
   hi lo negate min {: side:n :}
   k side 2 * > if
      hi side > if k side - else side k - then exit
   then
   k 1 and 0<> if k 1+ 2 / else k 2 / negate then ;

\ The rank of v in lo..hi, lo < 0 < hi.
: INWARD ( n n n -- n )
   {: lo:n hi:n v:n :}
   hi lo negate min {: side:n :}
   v abs side > if v abs side + exit then
   v 0 > if v 2 * 1- else v -2 * then ;

\ The value of rank k in lo..hi.
: RANKED ( n n n -- n )
   {: lo:n hi:n k:n :}
   lo 0 >= if lo k + exit then
   hi 0 <= if hi k - exit then
   lo hi k OUTWARD ;

\ The rank of v in lo..hi.
: RANK ( n n n -- n )
   {: lo:n hi:n v:n :}
   lo 0 >= if v lo - exit then
   hi 0 <= if hi v - exit then
   lo hi v INWARD ;

: RANK@ ( ^draw -- n )
   {: d:^ :}
   d DRAW-LO @  d DRAW-HI @  d DRAW-VAL @ RANK ;

: SMALLER? ( ^VEC:vector<draw> ^VEC:vector<draw> -- bool )
   {: a:^ b:^ :}
   a VEC:COUNT b VEC:COUNT <> if a VEC:COUNT b VEC:COUNT < exit then
   a VEC:COUNT 0 ?do
      a i VEC:AT RANK@  b i VEC:AT RANK@ {: x:n y:n :}
      x y <> if x y < unloop exit then
   loop false ;

: PROP-CHECK-SEED ( n -- ) {: seed :}
   seed 0 < if E-PROP-SEED throw then
   seed PROP-SEED-MASK > if E-PROP-SEED throw then ;

: PROP-CHECK-COUNT ( n -- ) {: count :}
   count 0 < if E-PROP-SEED throw then ;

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

: REPLAYED ( n n -- n )
   {: lo:n hi:n :}
   SEEN VEC:COUNT {: at:n :}
   at TRY VEC:COUNT < if
      TRY at VEC:AT DRAW-VAL @ {: v:n :}
      v lo >=  v hi <=  and if v exit then
   then
   lo hi 0 RANKED ;

: KEPT ( n n n -- n )
   {: v:n lo:n hi:n :}
   MODE @ PLAIN <> if
      SEEN VEC:PUSH {: d:^ :}
      v d DRAW-VAL !  lo d DRAW-LO !  hi d DRAW-HI !
      false d DRAW-MARK !
   then v ;

: MARKED ( -- )
   MODE @ PLAIN <> if true SEEN SEEN VEC:COUNT 1- VEC:AT DRAW-MARK ! then ;

\ One draw from lo..hi; fresh, the value of the rank FRESH gives.
: DRAWN ( n n -- n )
   {: lo:n hi:n :}
   hi lo - 1+ {: size:n :}
   size 0 <= if E-PROP-GENERATOR throw then
   MODE @ REPLAYING = if
      lo hi REPLAYED
   else
      lo hi size FRESH RANKED
   then lo hi KEPT ;

public

: RND ( -- n )
   MODE @ REPLAYING = if 0 PROP-SEED-MASK REPLAYED else STEP then
   0 PROP-SEED-MASK KEPT ;

: RND% ( n -- n ) 1- 0 swap DRAWN ;

\ A value from lo to hi inclusive from one draw.
: BETWEEN ( n n -- n )
   {: lo:n hi:n :}
   lo hi > if E-PROP-GENERATOR throw then
   lo hi DRAWN ;

\ Whether a list goes on, false one time in n, as `n RND% 0<>`; the draw
\ starts an element, which reduction may delete whole.
: MORE? ( n -- bool ) RND% 0<> MARKED ;

public

: BUF-RESET ( -- )
   GENERATED 0 VEC:RESIZE ;

: BUF+ ( str -- ) GENERATED VEC:APPEND ;

: BUF-C+ ( n -- ) {: c:n :}
   c 0 < if E-PROP-GENERATOR throw then
   c PROP-BYTE-MAX > if E-PROP-GENERATOR throw then
   c >U8 GENERATED VEC:PUSH c! ;

: DIGIT+ ( n -- ) {: digit:n :}
   digit 0 < if E-PROP-GENERATOR throw then
   digit 9 > if E-PROP-GENERATOR throw then
   digit PROP-ZERO + BUF-C+ ;

\ The bytes end at the next BUF+, BUF-C+ or DIGIT+, which may move them.
: BUF$ ( -- str )
   GENERATED VEC:BYTES ;

private

: REASON+ ( str -- ) REASON UNICODE-VISIBLE:APPEND ;
: START-REASON ( str -- ) REASON 0 VEC:RESIZE  REASON+ ;

: CASE-FAILED ( -- )
   REASON VEC:BYTES E-CASE-FAILED REASON:THROW ;

: QUOTED+ ( str -- ) {: s:str :}
   QUOTE REASON VEC:PUSH c!
   0 s STR:LEN 0 ?do
      s STR:DATA i + c@ QUOTE = if
         {: from:n :}
         s from i from - STR:SLICE REASON+  s" \x22" REASON VEC:APPEND
         i 1+
      then
   loop {: from:n :}
   s from s STR:LEN from - STR:SLICE REASON+
   QUOTE REASON VEC:PUSH c! ;

: UNEQUAL ( n n str -- )
   {: got:n want:n what:str :}
   what START-REASON
   s" : got " REASON+  got FMT:INT$ REASON+
   s"  want " REASON+  want FMT:INT$ REASON+
   CASE-FAILED ;

: UNEQUAL$ ( str str str -- )
   {: got:str want:str what:str :}
   what START-REASON
   s" : got " REASON+  got QUOTED+  s"  want " REASON+  want QUOTED+
   CASE-FAILED ;

public

\ Adds the text to the note that names the running case in a failure's report.
: NOTE ( str -- )
   NOTED UNICODE-VISIBLE:APPEND ;

\ Notes the label, n and "; ", nothing between the label and n.
: NOTE-N ( str n -- )
   {: label:str n:n :}
   label NOTE  n FMT:INT$ NOTE  s" ; " NOTE ;

\ Ends the running case as failed; the report prints the reason. Outside
\ CHECK it throws a code private to PROP with the reason as its text.
: FAIL ( str -- )
   START-REASON  CASE-FAILED ;

\ Fails the case with "what: got G want W" unless got equals want.
: AGREE ( n n str -- )
   {: got:n want:n what:str :}
   got want <> if got want what UNEQUAL then ;

\ AGREE for two texts, each quoted and escaped as NOTE escapes, a quote
\ inside written \x22.
: AGREE$ ( str str str -- )
   {: got:str want:str what:str :}
   got want STR:= 0= if got want what UNEQUAL$ then ;

private

\ Leaves the run's code in CODE and in REASON why it failed: FAIL's reason, or
\ the text another throw stated, none for a plain one.
: FAILS? ( [ -- bool ] -- bool )
   {: p :}
   SEEN 0 VEC:RESIZE  NOTED 0 VEC:RESIZE  REASON 0 VEC:RESIZE
   p catch {: code:n :}
   code CODE !
   code 0= if 0= exit then
   code E-CASE-FAILED <> if code REASON:TEXT$ START-REASON then
   drop true ;

\ Keeps the code and reason of the run that drew BEST: a property that keeps
\ state between runs may pass or fail another way when BEST is replayed.
: HOLD ( -- )
   CODE @ HELD-CODE !
   HELD 0 VEC:RESIZE  REASON VEC:BYTES HELD VEC:APPEND ;

: ACCEPT? ( [ -- bool ] -- bool )
   {: p :}
   p FAILS?  CODE @ HELD-CODE @ =  and if SEEN BEST SMALLER? else false then
   dup if SEEN BEST COPY  HOLD  true CHANGED ! then ;

\ TRY becomes BEST without the n draws from n.
: WITHOUT ( n n -- )
   {: at:n k:n :}
   TRY 0 VEC:RESIZE
   BEST VEC:COUNT 0 ?do
      i at <  i at k + >=  or if BEST i VEC:AT  TRY VEC:PUSH COPY-DRAW then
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

\ Whether BEST's draw n starts an element.
: MARKED? ( n -- bool )
   {: at:n :}
   at BEST VEC:COUNT < if BEST at VEC:AT DRAW-MARK @ else false then ;

\ The kth element start in BEST after n, else BEST's count.
: SPAN-END ( n n -- n )
   {: at:n k:n :}
   k BEST VEC:COUNT at 1+ ?do
      i MARKED? if 1- dup 0= if drop i unloop exit then then
   loop drop BEST VEC:COUNT ;

\ After a failed deletion of k elements, 2k, or 0 once it reached the end.
: WIDER ( n n -- n )
   {: k:n end:n :}
   end BEST VEC:COUNT < if k 2 * else 0 then ;

\ The element pass from start n; after a deletion holds, from n again.
: DROP-FROM ( [ -- bool ] n -- )
   {: p at:n :}
   1 begin dup 0 >  at MARKED? and while
      {: k:n :}
      at k SPAN-END {: end:n :}
      at end at - WITHOUT
      p ACCEPT? if 1 else k end WIDER then
   repeat drop ;

: ELEMENT-PASS ( [ -- bool ] -- )
   {: p :}
   BEST VEC:COUNT 1- POS !
   begin POS @ 0 >= while
      POS @ MARKED? if p POS @ DROP-FROM then
      POS @ 1-  BEST VEC:COUNT 1-  min POS !
   repeat ;

\ TRY becomes BEST with draw n set to the value of rank n in its range.
: WITH ( n n -- )
   {: at:n k:n :}
   BEST TRY COPY  TRY at VEC:AT {: d:^ :}
   d DRAW-LO @  d DRAW-HI @  k RANKED  d DRAW-VAL ! ;

: GAP? ( n n -- bool )
   {: at:n lo:n :}
   at BEST VEC:COUNT < if BEST at VEC:AT RANK@ lo - 1 > else false then ;

: LOWER ( [ -- bool ] n -- )
   {: p at:n :}
   at BEST VEC:COUNT >= if exit then
   BEST at VEC:AT RANK@ 0= if exit then
   at 0 WITH  p ACCEPT? drop
   0 begin at over GAP? while
      dup BEST at VEC:AT RANK@ + 2 / {: lo:n mid:n :}
      at mid WITH  p ACCEPT? if lo else mid then
   repeat drop ;

: LOWER-PASS ( [ -- bool ] -- )
   {: p :}
   BEST VEC:COUNT 0 ?do
      i BEST VEC:COUNT < if p i LOWER then
   loop ;

\ Whether BEST failed on its last replay, which leaves its code and reason.
: REDUCE ( [ -- bool ] -- bool )
   {: p :}
   SEEN BEST COPY  HOLD
   REPLAYING MODE !
   begin
      false CHANGED !
      p ELEMENT-PASS  p DELETE-PASS  p LOWER-PASS
   CHANGED @ 0= until
   BEST TRY COPY  p FAILS? ;

\ How a failing run ended: FAIL's reason, false answered, or another throw's
\ code, its name and the text it stated.
: ENDED ( n str -- )
   {: code:n why:str :}
   code E-CASE-FAILED = if s" failed: " type why type exit then
   code 0= if s" answered false" type exit then
   s" threw " type code FMT:.INT space
   code ERROR:NAME$ type
   why STR:LEN 0<> if s" : " type why type then ;

\ How BEST's last replay ended, when not as BEST's own run did.
: STATEFUL ( bool -- )
   {: failed:bool :}
   s" prop:   the property keeps state between runs: on replay the reduced"
   type s"  case " type
   failed if CODE @ REASON VEC:BYTES ENDED else s" passed" type then cr ;

\ The seed is the LCG's state when the failing case began, so a CHECK from it
\ draws that case first.
: REPORT ( n n n bool -- )
   {: seed:n at:n count:n failed:bool :}
   s" prop: case " type at 1+ FMT:.INT s"  of " type count FMT:.INT
   s"  failed, seed " type seed FMT:.INT
   s" ; its smallest failing form:" type cr
   NOTED VEC:COUNT 0 > if s" prop:   " type NOTED VEC:BYTES type cr then
   HELD-CODE @ 0<> if
      s" prop:   " type HELD-CODE @ HELD VEC:BYTES ENDED cr
   then
   failed  CODE @ HELD-CODE @ =  and 0= if failed STATEFUL then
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
         seed i count  p REDUCE  REPORT
         drop false leave
      then
   loop
   PLAIN MODE ! ;

;package
