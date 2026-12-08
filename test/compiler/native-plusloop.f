\ The counted loops against a model of their rule. `+loop`
\ ends when the index crosses the boundary between limit-1
\ and limit in the step's direction (Forth 2012 6.1.0140);
\ `loop` steps while index < limit, signed, unlike the
\ standard's; `do` takes its first turn, `?do … loop` enters
\ while start < limit and `?do … +loop` skips equal bounds
\ only. The model reads the crossing off unsigned offsets
\ from the limit: a step up crosses when the offset wraps
\ past zero, a step down when the offset was below the
\ step's size.
\ TRIP-OK? draws bounds and a step for each opener and
\ closer, start often on the boundary opposite the limit,
\ and compares the turns, the count the loop carries on the
\ stack, and the first and last index with the model's, up
\ to TRIP-CAP turns. NEST-OK? draws nests 1 to 4 deep of
\ literal bounds whose turns record i and j, add one to a
\ count the nest carries on the stack, and may leave, unloop
\ and exit, or throw; it compiles each as source and
\ compares the record, the count, the code and the caller's
\ own index with the model's.
require src/lib/test/assert.f
require src/lib/fmt.f
require src/lib/property.f
require test/t0-spelling.f

package NPL-FIXTURE
public

300 constant TRIP-CAP
200 constant REC-CAP
6999 constant CAP-CODE  \ REC's throw past REC-CAP records

variable TURNS
variable FIRST-I
variable LAST-I

\ Records a turn's index; true at TRIP-CAP turns.
: TURN ( n -- bool ) {: x:n :}
   TURNS @ 0= if x FIRST-I ! then
   x LAST-I !
   TURNS @ 1+ TURNS !
   TURNS @ TRIP-CAP = ;

\ Each trip answers the turns it counted on the stack.
: LOOP-TRIP ( n n -- n ) {: lim:n st:n :}
   0 lim st do 1+ i TURN if leave then loop ;
: QLOOP-TRIP ( n n -- n ) {: lim:n st:n :}
   0 lim st ?do 1+ i TURN if leave then loop ;
: PLUS-TRIP ( n n n -- n ) {: lim:n st:n step:n :}
   0 lim st do 1+ i TURN if leave then step +loop ;
: QPLUS-TRIP ( n n n -- n ) {: lim:n st:n step:n :}
   0 lim st ?do 1+ i TURN if leave then step +loop ;

\ A step computed from the index each turn.
: DOUBLING ( n -- n ) {: lim:n :}
   0 lim 0 do 1 + i 1+ +loop ;

\ A nest's record, how many cells and their hash, then the
\ code NPL-CATCH-k caught, the count the nest answered and
\ NPL-CATCH-k's own index.
variable RECS
variable HASH
variable CODE
variable COUNT
variable OUTER

: REC ( n -- ) {: x:n :}
   RECS @ REC-CAP >= if CAP-CODE throw then
   RECS @ 1+ RECS !
   HASH @ 31 * x + HASH ! ;

: CODE! ( n -- ) CODE ! ;
: COUNT! ( n -- ) COUNT ! ;
: OUTER! ( n -- ) OUTER ! ;

\ An inner loop a throw unwinds between two reads of the outer index.
: INNER ( -- ) 20 10 do i 12 = if 5 throw then loop ;
: UNWOUND ( -- n )
   0 3 0 do i + ['] INNER catch drop i 10 * + loop ;

\ Twenty-four step loops nested, two turns each, so the body runs 2^24 times.
\ Every level's frame is live across the update in the body and the pool cannot
\ hold them all, so the allocator evicts on the order of depth^2 classes; the
\ fit reads what the evicted classes need as one count per position and file,
\ so each eviction costs one pass over the line, not a recount of every class
\ evicted before it at every position. The frame passes 4095 bytes, past one
\ add/sub immediate, so its reservation takes the two-word form.
: DEEP ( -- n )
   0 TURNS !
   2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do
   2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do
   2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do 2 0 ?do
   1 TURNS +!
   1 +loop 1 +loop 1 +loop 1 +loop 1 +loop 1 +loop 1 +loop 1 +loop
   1 +loop 1 +loop 1 +loop 1 +loop 1 +loop 1 +loop 1 +loop 1 +loop
   1 +loop 1 +loop 1 +loop 1 +loop 1 +loop 1 +loop 1 +loop 1 +loop
   TURNS @ ;

16 constant STRIDE-BYTES
create STRIDE-BUF STRIDE-BYTES allot
: COPY-DATA ( ^u8 -- ) {: p:^ :}
   16 0 ?do p i + c@ drop 4 +loop ;
: CONDITIONAL ( ^u8 n -- ) {: p:^ n:n :}
   n 1 = if 16 0 ?do p i + c@ drop 4 +loop exit then
   p c@ drop ;
: STRIDE-SUM ( ^u8 -- n ) {: p:^ :}
   0 16 0 ?do p i + c@ + 4 +loop ;

;package

package NPL-TEST
private

$8000000000000000 constant MIN-N
500 constant TRIP-CASES
300 constant NEST-CASES
4 constant MOST-LEVELS
1 constant EXITED  \ MODEL-LEVEL's answer after an exit
7000 constant THROW-BASE  \ level l throws THROW-BASE + l

\ A kind is a bit set: 1 for `?do`, 2 for `+loop`.
1 constant K-QDO
2 constant K-PLUS

TYPED-VARIABLE TRIP-RUN PROP:config
TYPED-VARIABLE NEST-RUN PROP:config

: ENTERS? ( n n n -- bool ) {: kind:n lim:n st:n :}
   kind K-QDO and 0= if true exit then
   kind K-PLUS and 0<> if st lim <> exit then
   st lim < ;

\ The index after a turn, and whether the loop takes
\ another.
: ADVANCE ( n n n n -- n bool )
   {: kind:n idx:n lim:n step:n :}
   kind K-PLUS and 0= if idx 1+ dup lim < exit then
   idx lim - {: x:n :}
   idx step +
   step 0< if x step negate U< 0= exit then
   x step + x U< 0= ;

\ ---- trip counts -----------------------------------------
variable M-TURNS
variable M-LAST
variable M-COUNT  \ a nest's turns, all levels
variable M-IDX
variable M-GO

\ The model's turns and last index, up to the cap.
: MODEL-TRIP ( n n n n -- n n )
   {: kind:n lim:n st:n step:n :}
   0 M-TURNS !  0 M-LAST !
   kind lim st ENTERS? M-GO !
   st M-IDX !
   begin M-GO @ while
      M-IDX @ M-LAST !
      M-TURNS @ 1+ M-TURNS !
      M-TURNS @ NPL-FIXTURE:TRIP-CAP = if
         false M-GO !
      else
         kind M-IDX @ lim step ADVANCE M-GO ! M-IDX !
      then
   repeat
   M-TURNS @ M-LAST @ ;

: SMALL ( -- n )
   9 PROP:RND% {: k:n :}
   k 1+ 2 / k 1 and 0= if negate then ;

: BOUND ( -- n )
   3 PROP:RND% {: k:n :}
   k 0 = if SMALL exit then
   k 1 = if MIN-N SMALL + exit then
   T0-SPELLING:VALUE ;

\ A start beside the limit, across the circle from it, or
\ anywhere.
: START ( n -- n ) {: lim:n :}
   3 PROP:RND% {: k:n :}
   k 0 = if lim SMALL + exit then
   k 1 = if lim MIN-N + SMALL + exit then
   T0-SPELLING:VALUE ;

: STEP ( -- n )
   2 PROP:RND% 0= if SMALL exit then T0-SPELLING:VALUE ;

: TRIP ( n n n n -- n ) {: kind:n lim:n st:n step:n :}
   0 NPL-FIXTURE:TURNS !  0 NPL-FIXTURE:FIRST-I !
   0 NPL-FIXTURE:LAST-I !
   kind 0 = if lim st NPL-FIXTURE:LOOP-TRIP exit then
   kind K-QDO = if lim st NPL-FIXTURE:QLOOP-TRIP exit then
   kind K-PLUS = if
      lim st step NPL-FIXTURE:PLUS-TRIP exit
   then
   lim st step NPL-FIXTURE:QPLUS-TRIP ;

: TRIP. ( n n n n n -- )
   {: kind:n lim:n st:n step:n count:n :}
   s" kind " PROP:NOTE  kind FMT:INT$ PROP:NOTE
   s"  limit " PROP:NOTE  lim FMT:INT$ PROP:NOTE
   s"  start " PROP:NOTE  st FMT:INT$ PROP:NOTE
   s"  step " PROP:NOTE  step FMT:INT$ PROP:NOTE
   s"  turns " PROP:NOTE
   NPL-FIXTURE:TURNS @ FMT:INT$ PROP:NOTE
   s"  count " PROP:NOTE  count FMT:INT$ PROP:NOTE ;

: TRIP-OK? ( -- bool )
   4 PROP:RND% BOUND {: kind:n lim:n :}
   lim START STEP {: st:n step:n :}
   kind lim st step TRIP {: count:n :}
   kind lim st step MODEL-TRIP {: turns:n last:n :}
   NPL-FIXTURE:TURNS @ turns =
   count turns = and
   turns 0= NPL-FIXTURE:FIRST-I @ st = or and
   NPL-FIXTURE:LAST-I @ last = and
   dup 0= if kind lim st step count TRIP. then ;

\ ---- nests -----------------------------------------------
\ Level l's opener and closer, bounds, step and action
\ (0 none, 1 leave, 2 unloop and exit, 3 throw), taken every
\ turn when ALWAYS, else at index AT.
create N-KIND MOST-LEVELS cells allot
create N-LIM MOST-LEVELS cells allot
create N-ST MOST-LEVELS cells allot
create N-STEP MOST-LEVELS cells allot
create N-ACT MOST-LEVELS cells allot
create N-ALWAYS MOST-LEVELS cells allot
create N-AT MOST-LEVELS cells allot
\ the model's index at each level
create N-IDX MOST-LEVELS cells allot
variable LEVELS
variable NAMES

: AT@ ( ^n n -- n ) cells + @ ;
: AT! ( n ^n n -- ) cells + ! ;

: DRAW-LEVEL ( n -- ) {: l:n :}
   4 PROP:RND% N-KIND l AT!
   SMALL N-LIM l AT!
   SMALL N-ST l AT!
   SMALL N-STEP l AT!
   4 PROP:RND% N-ACT l AT!
   2 PROP:RND% N-ALWAYS l AT!
   SMALL N-AT l AT! ;

: MORE? ( -- bool )
   LEVELS @ MOST-LEVELS < if 3 PROP:RND% 0<> exit then
   false ;

: DRAW-NEST ( -- )
   0 DRAW-LEVEL  1 LEVELS !
   begin MORE? while
      LEVELS @ DRAW-LEVEL  LEVELS @ 1+ LEVELS !
   repeat ;

: N+ ( n -- ) s"  " PROP:BUF+  FMT:INT$ PROP:BUF+ ;

: ACT-TEXT ( n -- ) {: l:n :}
   N-ACT l AT@ {: act:n :}
   act 0= if exit then
   N-ALWAYS l AT@ 0= if
      s"  i" PROP:BUF+  N-AT l AT@ N+  s"  = if" PROP:BUF+
   then
   act 1 = if s"  leave" PROP:BUF+ then
   act 2 = if
      l 1+ 0 ?do s"  unloop" PROP:BUF+ loop
      s"  exit" PROP:BUF+
   then
   act 3 = if THROW-BASE l + N+  s"  throw" PROP:BUF+ then
   N-ALWAYS l AT@ 0= if s"  then" PROP:BUF+ then ;

: ACTS? ( n -- bool ) {: l:n :}
   N-ALWAYS l AT@ 0<>  N-ACT l AT@ 0<>  and ;

\ Whether level l never ends normally: a `do` whose every
\ turn exits or throws, so the checker rejects the text
\ after it as dead and its `+loop` takes no step.
: STUCK? ( n -- bool ) {: l:n :}
   l LEVELS @ >= if false exit then
   N-KIND l AT@ K-QDO and 0<> if false exit then
   l 1+ RECURSE if true exit then
   l ACTS?  N-ACT l AT@ 2 >=  and ;

\ Whether NPL-NEST-k never returns: level 0 never ends
\ normally and no level's text holds an exit.
: NEVER-RETURNS? ( -- bool )
   0 STUCK?
   LEVELS @ 0 ?do
      N-ACT i AT@ 2 =  i 1+ STUCK? 0=  and if drop false then
   loop ;

: LEVEL-TEXT ( n -- ) {: l:n :}
   N-LIM l AT@ N+  N-ST l AT@ N+
   N-KIND l AT@ K-QDO and 0<> if s"  ?do" else s"  do" then
   PROP:BUF+
   s"  1+ i NPL-FIXTURE:REC" PROP:BUF+
   l 0 > if s"  j NPL-FIXTURE:REC" PROP:BUF+ then
   l 1+ LEVELS @ < if l 1+ RECURSE then
   l 1+ STUCK? {: dead:bool :}
   dead 0= if l ACT-TEXT then
   N-KIND l AT@ K-PLUS and 0= if
      s"  loop" PROP:BUF+ exit
   then
   dead l ACTS? or 0= if N-STEP l AT@ N+ then
   s"  +loop" PROP:BUF+ ;

\ NPL-NEST-k runs the nest and answers its count;
\ NPL-CATCH-k calls it under a catch inside a loop of its
\ own and keeps the code, the count unless it threw, and its
\ own index. A nest that never returns leaves its catch no
\ count.
: NEST-TEXT ( -- )
   NAMES @ 1+ NAMES !
   PROP:BUF-RESET
   s" : NPL-NEST-" PROP:BUF+  NAMES @ FMT:INT$ PROP:BUF+
   s"  ( -- n ) 0" PROP:BUF+
   0 LEVEL-TEXT  s"  ;" PROP:BUF+
   s"  : NPL-CATCH-" PROP:BUF+  NAMES @ FMT:INT$ PROP:BUF+
   s"  ( -- ) 2 1 do ['] NPL-NEST-" PROP:BUF+
   NAMES @ FMT:INT$ PROP:BUF+
   s"  catch {: code:n :} code NPL-FIXTURE:CODE!" PROP:BUF+
   NEVER-RETURNS? 0= if
      s"  code 0= if NPL-FIXTURE:COUNT! else drop then"
      PROP:BUF+
   then
   s"  i NPL-FIXTURE:OUTER! loop ;" PROP:BUF+
   s"  NPL-CATCH-" PROP:BUF+  NAMES @ FMT:INT$ PROP:BUF+ ;

\ Level l by the model: 0, or EXITED once an exit ran; a
\ throw throws. Each turn adds one to M-COUNT.
: MODEL-LEVEL ( n -- n ) {: l:n :}
   N-KIND l AT@ N-LIM l AT@ N-ST l AT@
   {: kind:n lim:n st:n :}
   kind lim st ENTERS? 0= if 0 exit then
   st N-IDX l AT!
   begin
      N-IDX l AT@ {: idx:n :}
      M-COUNT @ 1+ M-COUNT !
      idx NPL-FIXTURE:REC
      l 0 > if N-IDX l 1- AT@ NPL-FIXTURE:REC then
      l 1+ LEVELS @ < if
         l 1+ RECURSE EXITED = if EXITED exit then
      then
      N-ACT l AT@ {: act:n :}
      N-ALWAYS l AT@ 0<>  idx N-AT l AT@ =  or
      act 0<>  and if
         act 1 = if 0 exit then
         act 2 = if EXITED exit then
         THROW-BASE l + throw
      then
      kind idx lim N-STEP l AT@ ADVANCE swap N-IDX l AT!
   0= until
   0 ;

: RECORD-RESET ( -- )
   0 NPL-FIXTURE:RECS !  0 NPL-FIXTURE:HASH ! ;

: NEST-OK? ( -- bool )
   DRAW-NEST
   RECORD-RESET  0 M-COUNT !
   [: 0 MODEL-LEVEL drop ;] catch {: want-code:n :}
   NPL-FIXTURE:RECS @ NPL-FIXTURE:HASH @
   {: want-recs:n want-hash:n :}
   RECORD-RESET  -1 NPL-FIXTURE:CODE!  -1 NPL-FIXTURE:COUNT!
   0 NPL-FIXTURE:OUTER!
   NEST-TEXT
   [: PROP:BUF$ evaluate-closed ;] catch 0=
   NPL-FIXTURE:CODE @ want-code = and
   want-code 0<>  NPL-FIXTURE:COUNT @ M-COUNT @ =  or and
   NPL-FIXTURE:RECS @ want-recs = and
   NPL-FIXTURE:HASH @ want-hash = and
   NPL-FIXTURE:OUTER @ 1 = and
   dup 0= if PROP:BUF$ PROP:NOTE then ;

: RUN-CONFIG ( n ^PROP:config -- )
   {: count:n cfg:^PROP:config :}
   count cfg PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED cfg PROP-CONFIG:SEED ! ;

: TRIP-CASE ( -- )
   s" each opener and closer takes the turns the loop rule gives" T-LABEL
   TRIP-CASES TRIP-RUN RUN-CONFIG
   TRIP-RUN [: TRIP-OK? ;] PROP:CHECK TTRUE
   s" a step computed from the index each turn" T-LABEL
   10 NPL-FIXTURE:DOUBLING 4 T=
   100 NPL-FIXTURE:DOUBLING 7 T= ;

: NEST-CASE ( -- )
   s" nests 1 to 4 deep with j, leave, unloop and throw run as the model" T-LABEL
   NEST-CASES NEST-RUN RUN-CONFIG
   NEST-RUN [: NEST-OK? ;] PROP:CHECK TTRUE
   s" the outer index survives a throw out of an inner loop" T-LABEL
   NPL-FIXTURE:UNWOUND 33 T= ;

: DEEP-CASE ( -- )
   s" twenty-four nested step loops compile and take every turn" T-LABEL
   NPL-FIXTURE:DEEP 1 24 lshift T= ;

: REPRODUCER-CASE ( -- )
   s" the reproducer strides a real buffer" T-LABEL
   NPL-FIXTURE:STRIDE-BYTES 0 do i >U8 NPL-FIXTURE:STRIDE-BUF i + c! loop
   NPL-FIXTURE:STRIDE-BUF NPL-FIXTURE:COPY-DATA
   NPL-FIXTURE:STRIDE-BUF 1 NPL-FIXTURE:CONDITIONAL
   NPL-FIXTURE:STRIDE-BUF 0 NPL-FIXTURE:CONDITIONAL
   NPL-FIXTURE:STRIDE-BUF NPL-FIXTURE:STRIDE-SUM 24 T= ;

public

: RUN ( -- )
   TRIP-CASE
   NEST-CASE
   DEEP-CASE
   REPRODUCER-CASE ;

;package

T-RESET
NPL-TEST:RUN
T-REPORT
