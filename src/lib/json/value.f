\ value.f - JSON:value, one JSON value inside a text: PARSE makes one, and
\ the other words look values up, walk them and read them. A file of package
\ JSON (src/lib/json.f).
\
\ A value is its document's address, its offset there and its length, so a
\ cursor opened on it counts places from the document's start. A container
\ INDEXED recorded is held instead by its record's address and the distance
\ from there back to its first byte, which is negative as the records lie
\ above the text; the address plus the offset is still the first byte, and
\ PLAIN turns it back into the document's address and offset.
\ PARSE reads the text once and keeps the keys of the objects open at the
\ cursor. At an object's `{` it pushes k, the keys held, as the object's first
\ index lo, and at its `}` pops lo and drops keys lo..k-1. Keys without an
\ escape stay in the key record as raw spans while it has room, each compared
\ on arrival with its object's earlier keys. A key past its room or one with an
\ escape moves them to key storage that grows, which holds every key from then
\ on decoded: at a `}` it finds the first of keys lo..k-1 that repeats one
\ before it. Its lo stack lies in the order's low cells: every enclosing
\ object holds a key below an inner object's lo, so the stack stays below the
\ range a check groups. The repeat earliest in the text is rejected once the
\ whole text has read well formed.
\ GET, FIND, EACH, EACH-MEMBER and the -WHILE forms step over a value in a
\ plain container by its brackets and strings alone, where a backslash escapes
\ the byte after it and a quote closes the string; they open a cursor only to
\ reject, or to decode a name with an escape. Every scan stops at the value's
\ end and steps forward or throws a reader code: on text PARSE checked it
\ answers as the reader would, on any other text WRITTEN takes it may answer
\ wrongly or throw, but reads nothing outside the text.
\ INDEXED checks the text as PARSE does, then copies it into an arena block
\ with one directory cell and one record per container in text order: its place
\ from the text's start, its length and how many containers it holds at any
\ depth. A container's first inner record is the next one, and its next
\ sibling's record is 1 + inner records on. A walk of a recorded container
\ carries the record of the next container in text order: it steps over a
\ child container by that record's length, answers the child anchored at it
\ and moves past the records it holds, so the walks take time linear in the
\ text at any depth. Any other child is read to its end and is plain.
\ Wide arrays have sparse item and record offsets: AT jumps to a checkpoint
\ and returns the child's recorded value, not a cursor's plain copy.
\ WALK runs its quotation while its cursor is open. A value a walk gives
\ borrows the text, so it stays valid after the walk. WALK keeps each open
\ container's start on a stack that grows with its depth, so a walk of any
\ depth takes constant machine stack.
\ STORAGE CLASS. CALLER-OWNED: the caller owns the text a value borrows, the
\ arena INDEXED takes its block from, which a value from INDEXED borrows in
\ place of the text, and the vector APPEND-STRING grows. The cursor and key
\ records live in MEM scopes, the cursor's depth mapping in a mapping of its
\ own, and the key storage that grows, WALK's stack of starts, WITH-STRING's
\ decoded text and AT's decoded token on the heap, all released on return or
\ throw. No module state.

require src/lib/memory.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/adt/option.f
require src/lib/string-option.f
require src/lib/reason.f
require src/lib/json/read.f
require src/lib/json/equal.f
require src/lib/json/pointer.f

package JSON

public

STRUCTURE value OPAQUE
   FIELD doc ^u8
   FIELD offset n
   FIELD len n
;STRUCTURE

private

\ One container of a text INDEXED copied: its place from the text's start,
\ its length and how many containers it holds at any depth.
STRUCTURE nest DERIVE addr
   FIELD start n
   FIELD len n
   FIELD inner n
;STRUCTURE

\ A recorded value's doc is its record's address.
CAST: >NEST ( ^u8 -- ^nest )

\ Whether the value is a container INDEXED recorded.
: RECORDED? ( value -- bool )
   VALUE-UNMAKE {: doc:^ at:n len:n :} at 0< ;

\ The record n records after r.
: NEST-AFTER ( ^nest n -- ^nest )
   [type] nest width>n 1 cells / * record-at ;

\ The value of a container anchored at its record r, its first byte at p.
: ANCHORED ( ^nest ^u8 n -- value ) {: r:^ p:^ len:n :}
   r byte-view  p r byte-view -  len VALUE-MAKE ;

\ The value as its document's address and its offset there.
: PLAIN ( value -- value ) {: v :}
   v VALUE-UNMAKE {: doc:^ at:n len:n :}
   at 0< 0= if v exit then
   doc >NEST NEST-START @ {: start:n :}
   doc at + start - start len VALUE-MAKE ;

\ The record reads to the value's end, so after the value it answers T-END.
: OPEN-AT ( ^cursor value -- ) {: state:^ v :}
   v PLAIN VALUE-UNMAKE {: doc:^ at:n len:n :}
   state doc at len + >str INIT-STATE
   at state CURSOR-POS ! ;

: RUN-BODY ( R ^cursor [ R ^cursor -- S ] -- S )
   execute ;

\ WITH-RECORD zero-fills the record, so it owns no mapping until it grows one.
: CURSOR-SCOPE ( R ^cursor value [ R ^cursor -- S ] -- S )
   {: state:^ v body :}
   state v OPEN-AT
   state body
   [: RUN-BODY ;] [: state MORE-RELEASE ;] finally ;

\ Runs body on a cursor at the value's first byte, released on return or
\ throw.
: WITH-CURSOR ( R value [ R &^cursor -- S ] -- S )
   {: v body :}
   [type] cursor [: v body CURSOR-SCOPE ;] MEM:WITH-RECORD ;

\ Pushes k as the lo of an object opened inside m others.
: OPEN-OBJECT ( ^keys n -- n ) {: keys:^ m:n :}
   keys KEYS-INDICES @ m 1+ VEC:ENSURE-N
   keys TABLE @  keys ORDER m cells + !
   m 1+ ;

\ The earlier of first and the place of the key found, if any.
: EARLIER ( option<n> ^keys n -- n ) {: found keys:^ first:n :}
   found MATCH option
     none OF first ENDOF
     some OF cells keys PLACES + @ first min ENDOF
   ;MATCH ;

\ Pops the innermost object's lo, checks its keys and drops them.
: CLOSE-OBJECT ( ^keys n n -- n n ) {: keys:^ m:n first:n :}
   keys ORDER m 1- cells + @ {: lo:n :}
   keys lo FIRST-REPEAT keys first EARLIER
   lo keys TABLE !
   m 1- swap ;

\ Takes token tok with the keys in the vectors.
: GROWN-STEP ( n n ^cursor ^keys n -- n n )
   {: m:n first:n state:^ keys:^ tok:n :}
   tok T-OBJ = if keys m OPEN-OBJECT first exit then
   tok T-KEY = if state keys RECORD-KEY m first exit then
   tok T-OBJ-END = if keys m first CLOSE-OBJECT exit then
   m first ;

: SPANS ( ^keys -- SPAN:span<n> )
   KEYS-SPANS SPAN:>CELLS ;

: LOWS ( ^keys -- SPAN:span<n> )
   KEYS-LOWS SPAN:>CELLS ;

\ The earlier of first and the current key's place when it repeats, raw,
\ a key of the innermost of m open objects.
: FEW-REPEAT ( ^cursor ^keys n n -- n )
   {: state:^ keys:^ m:n first:n :}
   state RAW-SPAN$ {: key:str :}
   keys SPANS {: spans :}
   state CURSOR-SRC @ {: src:^ :}
   keys KEYS-FEW @  keys LOWS m 1- SPAN:CELL@ ?do
      src spans i 2 * SPAN:CELL@ +  spans i 2 * 1+ SPAN:CELL@ >str
      key STR:= if state TOKEN-START first min unloop exit then
   loop first ;

\ Holds the current key's raw span as the next key.
: HOLD-KEY ( ^cursor ^keys -- )
   {: state:^ keys:^ :}
   keys KEYS-FEW @ {: k:n :}
   keys SPANS {: spans :}
   state CURSOR-TOK-AT @  spans k 2 * SPAN:CELL!
   state CURSOR-TOK-LEN @  spans k 2 * 1+ SPAN:CELL!
   k 1+ keys KEYS-FEW ! ;

\ Makes the vectors and moves into them the held keys, which hold no escape,
\ and the m open objects' firsts.
: SPILL ( ^cursor ^keys n -- )
   {: state:^ keys:^ m:n :}
   keys KEYS-OPEN
   keys SPANS {: spans :}
   state CURSOR-SRC @ {: src:^ :}
   keys KEYS-FEW @ 0 ?do
      src keys  spans i 2 * SPAN:CELL@  spans i 2 * 1+ SPAN:CELL@  SEED-KEY
   loop
   keys KEYS-INDICES @ m VEC:ENSURE-N
   m 0 ?do keys LOWS i SPAN:CELL@  keys ORDER i cells + ! loop ;

\ On a key inside m objects: holds it, or spills before recording it when it
\ has an escape or the record is full.
: FEW-KEY ( n ^cursor ^keys n -- n )
   {: first:n state:^ keys:^ m:n :}
   state CURSOR-ESCAPED @  keys KEYS-FEW @ FEW-MOST =  or if
      state keys m SPILL
      state keys RECORD-KEY
      first exit
   then
   state keys m first FEW-REPEAT
   state keys HOLD-KEY ;

\ Takes token tok with the keys in the record.
: FEW-STEP ( n n ^cursor ^keys n -- n n )
   {: m:n first:n state:^ keys:^ tok:n :}
   tok T-OBJ = if
      keys KEYS-FEW @  keys LOWS m SPAN:CELL!
      m 1+ first exit
   then
   tok T-KEY = if m  first state keys m FEW-KEY exit then
   tok T-OBJ-END = if
      keys LOWS m 1- SPAN:CELL@  keys KEYS-FEW !
      m 1- first exit
   then
   m first ;

\ Takes one token, given m open objects and the earliest repeat's place,
\ the text's length for none; true at the text's end. Two phases: the record
\ until SPILL makes the vectors, then the vectors; never back.
: WALK-STEP ( n n ^cursor ^keys -- n n bool )
   {: m:n first:n state:^ keys:^ :}
   state NEXT-INNER {: tok:n :}
   m first state keys tok
   keys KEYS-TABLE @ NULL-PTR = if FEW-STEP else GROWN-STEP then
   tok T-END = ;

: CHECK-KEYS ( ^cursor ^keys -- ) {: state:^ keys:^ :}
   state CURSOR-SRC-LEN @ {: none:n :}
   0 none begin state keys WALK-STEP until
   nip {: first:n :}
   first none = if exit then
   state first s" a member name not used before in this object"
   s" remove the repeated member" E-MEMBER REJECT-AT ;

\ The byte at index i of a text; E-JSON-READ-EOF at or past its end.
: BYTE ( str n -- n ) {: s:str i:n :}
   i s STR:LEN u< if s STR:DATA i + c@ exit then
   E-JSON-READ-EOF throw ;

\ The value of a text read as one: only white space is around it. A text of
\ white space alone throws E-JSON-READ-EOF; else the byte at `at` ends the
\ backward scan.
: TRIMMED ( str -- value ) {: text:str :}
   text STR:DATA {: p:^ :}  text STR:LEN {: len:n :}
   0 begin
      dup len >= if E-JSON-READ-EOF throw then
      p over + c@ WS?
   while 1+ repeat {: at:n :}
   len begin p over + 1- c@ WS? while 1- repeat {: end:n :}
   p at end at - VALUE-MAKE ;

public

\ A text that is not one JSON value throws the reader's code; a repeated
\ member name, decoded, throws E-MEMBER at the repeat earliest in the text.
: PARSE ( str -- value ) {: text:str :}
   text REQUIRE-SOURCE
   text STR:DATA 0 text STR:LEN VALUE-MAKE
   [: [: CHECK-KEYS ;] WITH-KEYS ;] WITH-CURSOR
   text TRIMMED ;

\ The value of text JSON's writer made, kept intact since, without PARSE's
\ check; any other text goes through PARSE.
: WRITTEN ( str -- value ) {: text:str :}
   text REQUIRE-SOURCE
   text TRIMMED ;

: TEXT$ ( value -- str )
   VALUE-UNMAKE {: doc:^ at:n len:n :}
   doc at + len >str ;

private

\ No value is empty: TRIMMED, PART and the cursor each make one of a byte
\ or more.
: FIRST-BYTE ( value -- n )
   TEXT$ STR:DATA c@ ;

public

: STRING? ( value -- bool )  FIRST-BYTE DQ = ;
: OBJECT? ( value -- bool )  FIRST-BYTE LBRACE = ;
: ARRAY? ( value -- bool )  FIRST-BYTE LBRACK = ;
: NULL? ( value -- bool )  FIRST-BYTE CH-N = ;

: BOOL? ( value -- bool )
   FIRST-BYTE dup CH-T = swap CH-F = or ;

: NUMBER? ( value -- bool )
   FIRST-BYTE dup MINUS = swap STR:DIGIT? or ;

private

\ The negated value of count significant digits from offset f, stepping over
\ the point.
: NEGATED-DIGITS ( ^u8 n n -- n )
   {: p:^ f:n count:n :}
   0 f  count 0 ?do
      p over + c@ ZERO -  rot swap DIGIT-ONTO swap
      i count 1- < if p swap NEXT-DIGIT then
   loop drop ;

\ The negated magnitude of 0.d1..dn * 10^x for x >= n. Each zero appended
\ grows it tenfold, so a large x ends in E-JSON-READ-NUMBER; past 18 zeros
\ any nonzero magnitude leaves a cell, decided before appending any.
: NEGATED-WHOLE ( ^u8 n n n -- n )
   {: p:^ x:n f:n count:n :}
   x count - 18 > if E-JSON-READ-NUMBER throw then
   p f count NEGATED-DIGITS
   x count - 0 ?do 0 DIGIT-ONTO loop ;

\ The lexeme's value from its negated magnitude m.
: SIGNED ( ^u8 n -- n )
   {: p:^ m:n :}
   p NEGATIVE? if m exit then
   m LEAST-N = if E-JSON-READ-NUMBER throw then
   m negate ;

\ Whether a number lexeme has no significant digit: its value is zero.
: ZERO-TEXT? ( str -- bool )
   MANTISSA drop drop drop 0< ;

\ Whether count significant digits with point exponent x leave no fraction.
: WHOLE-DIGITS? ( n n -- bool )
   {: x:n count:n :}
   count x <= ;

\ A number lexeme's value, E-JSON-READ-NUMBER when no signed cell holds
\ it: a fraction, or past a cell.
: WHOLE-OF ( str -- n )
   {: s:str :}
   s ZERO-TEXT? if 0 exit then
   s STR:DATA s STR:LEN DIGITS {: x:n f:n count:n :}
   x count WHOLE-DIGITS? 0= if E-JSON-READ-NUMBER throw then
   s STR:DATA  s STR:DATA x f count NEGATED-WHOLE  SIGNED ;

\ WHOLE-OF's answer replaces the slot under the lexeme, so the quotation
\ under catch leaves the types it was given.
: WHOLE-SLOT ( n str -- n str )
   {: s:str :}
   drop  s WHOLE-OF  s ;

\ Some for a number whose value is whole and fits a signed cell, whatever
\ its spelling (1.0, 1e2, -0).
: WHOLE-VALUE ( value -- option<n> )
   {: v :}
   v NUMBER? 0= if OPTION:NONE exit then
   0 v TEXT$ [: WHOLE-SLOT ;] catch {: code:n :} drop {: n :}
   code 0= if n OPTION:SOME exit then
   code E-JSON-READ-NUMBER = if OPTION:NONE exit then
   code throw ;

\ DIGITS's three results replace the slots under the lexeme, so the
\ quotation under catch leaves the types it was given.
: TEXT-DIGITS ( n n n str -- n n n str )
   {: s:str :}
   drop drop drop  s STR:DATA s STR:LEN DIGITS  s ;

\ Whether the exponent a lexeme states after its mantissa's end m is
\ negative; the lexeme has one.
: NEGATIVE-EXP? ( str n -- bool )
   {: s:str m:n :}
   s m 1+ BYTE MINUS = ;

\ Whether a number lexeme's value has no fractional part. A point exponent no
\ cell holds outweighs every digit, so the stated exponent's sign alone decides.
: WHOLE-TEXT? ( str -- bool )
   {: s:str :}
   s ZERO-TEXT? if true exit then
   0 0 0 s [: TEXT-DIGITS ;] catch {: code:n :}
   drop {: x f count :}
   code 0= if x count WHOLE-DIGITS? exit then
   code E-JSON-READ-NUMBER <> if code throw then
   s  s MANTISSA nip nip nip  NEGATIVE-EXP? 0= ;

public

\ A whole number that also fits a signed cell.
: INTEGER? ( value -- bool )
   WHOLE-VALUE MATCH option
     none OF false ENDOF
     some OF drop true ENDOF
   ;MATCH ;

\ A number whose value has no fractional part, whatever its size.
: INTEGRAL? ( value -- bool )
   {: v :}
   v NUMBER? 0= if false exit then
   v TEXT$ WHOLE-TEXT? ;

private

\ Throws E-MEMBER at the current token, the found part its kind.
: WRONG-KIND ( ^cursor str str -- )
   {: state:^ es:str fs:str :}
   state state TOKEN-START REJECT-HEAD
   es REASON:APPEND
   REASON:FOUND state CURSOR-KIND @ KIND$ REASON:APPEND
   REASON:FIX fs REASON:APPEND
   E-MEMBER REASON:STOP ;

\ The value at the current token; the cursor moves past it.
: TOKEN-VALUE ( ^cursor -- value ) {: state:^ :}
   state TOKEN-START {: at:n :}
   state ANY-SPAN-INNER STR:LEN {: u:n :}
   state CURSOR-SRC @ at u VALUE-MAKE ;

\ The current key as a string value, its quotes included.
: NAME-VALUE ( ^cursor -- value ) {: state:^ :}
   state CURSOR-SRC @ state TOKEN-START
   state CURSOR-TOK-LEN @ 2 + VALUE-MAKE ;

\ Rejects the value, read as a token, for its kind: es is the kind expected.
: NOT-KIND ( value str str -- ) {: v es:str fs:str :}
   v [: dup NEXT-INNER drop es fs WRONG-KIND ;] WITH-CURSOR ;

\ NEST-END, SCALAR-END and WS-END read below the length and answer past it
\ at the end (WS-END at it); VALUE-END and the walks throw E-JSON-READ-EOF.

\ The index after the string or container at i. Or-ing $20 reads `[` as `{`,
\ `]` as `}`, and no byte checked text holds outside a string as `"`.
: NEST-END ( str n -- n ) {: s:str i:n :}
   s STR:DATA {: p:^ :}  s STR:LEN {: len:n :}
   0 i begin dup len < while
      p over + c@ $20 or
      dup DQ = if drop 1+ begin
            p swap len ESCAPE-SKIP
            dup len >= if 2drop len 1+ exit then
            p over + c@ dup DQ <>
         while BACKSLASH = if 2 + else 1+ then repeat drop 1+ else
         dup LBRACE = if drop swap 1+ swap else
         RBRACE = if swap 1- swap then then 1+
      then
      over 0= if nip exit then
   repeat 2drop len 1+ ;

\ The index after the number or literal at i, whose first byte is b; i for
\ none.
: SCALAR-END ( str n n -- n ) {: s:str i:n b:n :}
   b CH-T = b CH-N = or if i 4 + exit then
   b CH-F = if i 5 + exit then
   s STR:DATA {: p:^ :}  s STR:LEN {: len:n :}
   i begin
      dup len >= if drop len 1+ exit then
      p over + c@ NUM-CHAR?
   while 1+ repeat ;

\ E-JSON-READ-EOF for a value the text ends inside, E-JSON-READ-MALFORMED
\ for no value at i.
: VALUE-END ( str n -- n ) {: s:str i:n :}
   s STR:LEN {: len:n :}
   i len >= if E-JSON-READ-EOF throw then
   s STR:DATA i + c@ {: b:n :}
   b DQ = b LBRACE = or b LBRACK = or
   if s i NEST-END else s i b SCALAR-END then
   dup len > if E-JSON-READ-EOF throw then
   dup i = if E-JSON-READ-MALFORMED throw then ;

: WS-END ( str n -- n ) {: s:str i:n :}
   s STR:DATA {: p:^ :}  s STR:LEN {: len:n :}
   i begin
      dup len >= if exit then
      p over + c@ WS?
   while 1+ repeat ;

\ The index of the item after a value that ends at e, or of the close.
: NEXT-ITEM ( str n -- n ) {: s:str e:n :}
   s e WS-END {: j:n :}
   j s STR:LEN >= if E-JSON-READ-EOF throw then
   s STR:DATA j + c@ COMMA = if s j 1+ WS-END exit then
   j ;

\ From a member's name at k: the name's end, and its value's start and end.
: MEMBER-ENDS ( str n -- n n n ) {: s:str k:n :}
   s k NEST-END {: ke:n :}
   s s ke WS-END 1+ WS-END {: i:n :}
   ke i s i VALUE-END ;

\ The value of the bytes from i to e of a plain value's text; a recorded
\ value's doc is its record, so its walks make their values by CHILD and
\ PLAIN-PART instead.
: PART ( value n n -- value ) {: v i:n e:n :}
   v VALUE-UNMAKE {: doc:^ at:n len:n :}
   doc at i + e i - VALUE-MAKE ;

\ The containers outside strings in a checked text.
: NEST-COUNT ( str -- n ) {: s:str :}
   s STR:DATA {: p:^ :}  s STR:LEN {: len:n :}
   0 0 begin dup len < while
      p over + c@ $20 or
      dup DQ = if drop s swap NEST-END else
      LBRACE = if swap 1+ swap then 1+ then
   repeat drop ;

\ Record k opens at i inside open record up, -1 for none: until it closes,
\ its inner holds up.
: NEST-OPEN ( ^nest n n n -- n n ) {: base:^ up:n k:n i:n :}
   base k NEST-AFTER {: r:^ :}
   i r NEST-START !  up r NEST-INNER !
   k k 1+ ;

\ Open record cur closes at i, k records made: it takes its length and the
\ count made since it, and answers its parent.
: NEST-CLOSE ( ^nest n n n -- n n ) {: base:^ cur:n k:n i:n :}
   base cur NEST-AFTER {: r:^ :}
   r NEST-INNER @ {: up:n :}
   i 1+ r NEST-START @ - r NEST-LEN !
   k cur - 1- r NEST-INNER !
   up k ;

\ Fills one record per container of a checked text, in text order, from the
\ block at base.
: NEST-FILL ( str ^nest -- ) {: s:str base:^ :}
   s STR:DATA {: p:^ :}  s STR:LEN {: len:n :}
   -1 0 0 begin dup len < while
      {: cur:n k:n i:n :}
      p i + c@ $20 or {: b:n :}
      b DQ = if cur k s i NEST-END else
      b LBRACE = if base cur k i NEST-OPEN i 1+ else
      b RBRACE = if base cur k i NEST-CLOSE i 1+ else
      cur k i 1+ then then then
   repeat drop drop drop ;

private

\ The plain value of bytes i to e of the text s of the container recorded
\ at r.
: PLAIN-PART ( str n n ^nest -- value ) {: s:str i:n e:n r:^ :}
   r NEST-START @ {: start:n :}
   s STR:DATA start -  start i +  e i -  VALUE-MAKE ;

\ The item at i of the text s of the container recorded at r, given next, the
\ record of the next container from i: the item, its end and the record of
\ the next container after it. A container is anchored at next and ends
\ where next says; any other item is read to its end and is plain.
: CHILD ( str n ^nest ^nest -- value n ^nest ) {: s:str i:n next:^ r:^ :}
   s STR:DATA i + {: p:^ :}
   p c@ $20 or LBRACE = if
      next NEST-LEN @ {: u:n :}
      next p u ANCHORED  i u +  next  next NEST-INNER @ 1+  NEST-AFTER exit
   then
   s i VALUE-END {: e:n :}
   s i e r PLAIN-PART  e  next ;

\ From a member's name at k, given next as CHILD: the name, the member's
\ value, its end and the record of the next container after it.
: MEMBER-AT ( str n ^nest ^nest -- value value n ^nest )
   {: s:str k:n next:^ r:^ :}
   s k NEST-END {: ke:n :}
   s k ke r PLAIN-PART  s  s s ke WS-END 1+ WS-END  next r CHILD ;

\ A recorded value's text and record.
: RECORD-OF ( value -- str ^nest )
   VALUE-UNMAKE {: doc:^ at:n len:n :}
   doc at + len >str  doc >NEST ;

\ Array pointers jump to a recorded checkpoint, then walk only the rest of
\ its short interval. Small arrays need no table. Each directory row is the
\ array's start, its item count, and the checkpoint's first cell in the table.
\ Each pair is the item's byte offset and the next container's record index.
\ One cell before the copied text locates the directory, or zero for none.
32 constant ARRAY-STRIDE
3 constant ARRAY-DIR-CELLS
2 constant ARRAY-SLOT-CELLS

: CELL@-AT ( ^u8 n -- n ) cells + CELL-VIEW @ ;
: CELL!-AT ( n ^u8 n -- ) cells + CELL-VIEW ! ;

: ARRAY-CHECKPOINT ( n ^nest ^nest ^VEC:vector<n> -- )
   {: i:n next:^ r:^ slots:^ :}
   i slots VEC:PUSH !
   next byte-view r byte-view - [type] nest width>n / slots VEC:PUSH ! ;

: ARRAY-ROWS ( str ^nest ^VEC:vector<n> ^VEC:vector<n> -- )
   {: s:str r:^ dirs:^ slots:^ :}
   slots VEC:COUNT {: first:n :}
   0 r 1 NEST-AFTER s 1 WS-END begin
      s STR:DATA over + c@ RBRACK <>
   while
      {: k:n next:^ i:n :}
      k 0 > k ARRAY-STRIDE mod 0= and if i next r slots ARRAY-CHECKPOINT then
      s i next r CHILD {: item e:n after:^ :}
      k 1+ after s e NEXT-ITEM
   repeat drop drop {: count:n :}
   slots VEC:COUNT first = if exit then
   r NEST-START @ dirs VEC:PUSH !
   count dirs VEC:PUSH ! first dirs VEC:PUSH ! ;

: NEST-ARRAYS ( ^u8 ^nest n ^VEC:vector<n> ^VEC:vector<n> -- )
   {: doc:^ base:^ count:n dirs:^ slots:^ :}
   count 0 ?do
      base i NEST-AFTER {: r:^ :}
      doc r NEST-START @ + {: p:^ :}
      p c@ LBRACK = r NEST-LEN @ ARRAY-STRIDE 2 * 3 + >= and if
         p r NEST-LEN @ >str r dirs slots ARRAY-ROWS
      then
   loop ;

: COPY-CELLS ( ^VEC:vector<n> ^u8 -- ) {: v dest:^ :}
   v VEC:COUNT 0 > if v 0 VEC:AT byte-view dest v VEC:COUNT cells BYTE-COPY then ;

\ Store the directory in one arena block, ahead of the checkpoint pairs.
: ARRAY-DIRECTORY ( ^u8 ^ARENA:arena ^VEC:vector<n> ^VEC:vector<n> -- )
   {: doc:^ a:^ dirs:^ slots:^ :}
   dirs VEC:COUNT 0= if exit then
   dirs VEC:COUNT {: dc:n :}
   a dc slots VEC:COUNT + 2 + cells ARENA:ALLOC drop {: blk:^ :}
   dc ARRAY-DIR-CELLS / blk 0 CELL!-AT
   dc 2 + blk 1 CELL!-AT
   dirs blk 2 cells + COPY-CELLS
   slots blk dc 2 + cells + COPY-CELLS
   blk doc - doc 1 cells - CELL-VIEW ! ;

\ An array with a checkpoint has more than ARRAY-STRIDE items, hence at
\ least 2 * ARRAY-STRIDE + 3 bytes even if every item is one byte.
: WIDE-ARRAY? ( ^u8 ^nest n -- bool ) {: doc:^ base:^ count:n :}
   count 0 ?do
      base i NEST-AFTER {: r:^ :}
      r NEST-LEN @ ARRAY-STRIDE 2 * 3 + >= if
         doc r NEST-START @ + c@ LBRACK = if true unloop exit then
      then
   loop false ;

: INDEX-ARRAY-SLOTS ( ^u8 ^nest n ^ARENA:arena ^VEC:vector<n> -- )
   {: doc:^ base:^ count:n a:^ dirs:^ :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: slots:^ :}
   [: doc base count dirs slots NEST-ARRAYS doc a dirs slots ARRAY-DIRECTORY ;]
   [: slots VEC:DELETE ;] finally ;

: INDEX-ARRAYS ( ^u8 ^nest n ^ARENA:arena -- ) {: doc:^ base:^ count:n a:^ :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: dirs:^ :}
   [: doc base count a dirs INDEX-ARRAY-SLOTS ;]
   [: dirs VEC:DELETE ;] finally ;

public

\ As PARSE, but the text is copied into the arena with its container records
\ and sparse array checkpoints. Values borrow only that arena.
: INDEXED ( str ^ARENA:arena -- value ) {: text:str a:^ :}
   text PARSE VALUE-UNMAKE {: doc:^ at:n len:n :}
   text NEST-COUNT {: count:n :}
   text STR:LEN {: size:n :}
   size 1 cells 1- + 1 cells negate and {: pad:n :}
   a 1 cells pad + count [type] nest width>n * + ARENA:ALLOC drop {: block:^ :}
   0 block CELL-VIEW !
   block 1 cells + {: blk:^ :}
   text STR:DATA blk size BYTE-COPY
   blk pad + >NEST {: base:^ :}
   blk size >str base NEST-FILL
   count 0= if blk at len VALUE-MAKE exit then
   blk base count WIDE-ARRAY? if blk base count a INDEX-ARRAYS then
   base blk at + len ANCHORED ;

private

\ Look up this array by its start in the directory's ascending rows.
\ Answer its count and first checkpoint cell, or -1 and zero for no row.
: ARRAY-DIR ( ^u8 n -- n n ) {: block:^ start:n :}
   0 block 0 CELL@-AT begin 2dup < while
      2dup + 2 / {: lo:n hi:n mid:n :}
      mid ARRAY-DIR-CELLS * 2 + {: j:n :}
      block j CELL@-AT start < if mid 1+ hi else lo mid then
   repeat drop {: k:n :}
   k block 0 CELL@-AT >= if -1 0 exit then
   k ARRAY-DIR-CELLS * 2 + {: j:n :}
   block j CELL@-AT start <> if -1 0 exit then
   block j 1+ CELL@-AT block j 2 + CELL@-AT ;

\ Walk only the remaining items after a checkpoint (or from the first).
: ARRAY-WALK ( n str ^nest n ^nest n -- option<value> )
   {: k:n s:str r:^ walked:n next:^ i:n :}
   walked next i begin s STR:DATA over + c@ RBRACK <> while
      {: seen:n cursor:^ at:n :}
      s at cursor r CHILD {: item e:n after:^ :}
      seen k = if item OPTION:SOME exit then
      seen 1+ after s e NEXT-ITEM
   repeat drop drop drop OPTION:NONE ;

: ARRAY-FIRST ( n str ^nest -- option<value> ) {: k:n s:str r:^ :}
   k s r 0 r 1 NEST-AFTER s 1 WS-END ARRAY-WALK ;

\ A large array's checkpoint provides both the text offset and the next
\ container record, without visiting preceding items.
: ARRAY-POINT ( value n -- option<value> ) {: v k:n :}
   v RECORD-OF {: s:str r:^ :}
   s STR:DATA r NEST-START @ - {: doc:^ :}
   doc 1 cells - CELL-VIEW @ {: index:n :}
   index 0= if k s r ARRAY-FIRST exit then
   doc index + {: block:^ :}
   block r NEST-START @ ARRAY-DIR {: count:n first:n :}
   count 0< if k s r ARRAY-FIRST exit then
   k count >= if OPTION:NONE exit then
   k ARRAY-STRIDE / {: slot:n :}
   slot 0= if k s r ARRAY-FIRST exit then
   block 1 CELL@-AT first + slot 1- ARRAY-SLOT-CELLS * + {: j:n :}
   k s r slot ARRAY-STRIDE *
   r block j 1+ CELL@-AT NEST-AFTER block j CELL@-AT ARRAY-WALK ;

\ ELEMENTS of a recorded array: INDEXED checked its text, so no item is past
\ its end.
: RECORDED-ELEMENTS ( R value [ R value -- R bool ] -- R ) {: v body :}
   v RECORD-OF {: s:str r:^ :}
   r 1 NEST-AFTER  s 1 WS-END begin
      s STR:DATA over + c@ RBRACK <>
   while
      {: next:^ i:n :} s i next r CHILD {: item e:n after:^ :}
      item body execute 0= if exit then
      after  s e NEXT-ITEM
   repeat drop drop ;

\ MEMBERS of a recorded object, as RECORDED-ELEMENTS.
: RECORDED-MEMBERS ( R value [ R value value -- R bool ] -- R ) {: v body :}
   v RECORD-OF {: s:str r:^ :}
   r 1 NEST-AFTER  s 1 WS-END begin
      s STR:DATA over + c@ RBRACE <>
   while
      {: next:^ k:n :} s k next r MEMBER-AT {: name item e:n after:^ :}
      name item body execute 0= if exit then
      after  s e NEXT-ITEM
   repeat drop drop ;

\ The str is the fix a wrong kind's rejection gives; it names the caller's
\ walk.
: ELEMENTS ( R value str [ R value -- R bool ] -- R )
   {: v fs:str body :}
   v ARRAY? 0= if v s" an array" fs NOT-KIND then
   v RECORDED? if v body RECORDED-ELEMENTS exit then
   v TEXT$ {: s:str :}
   s 1 WS-END begin
      dup s STR:LEN >= if E-JSON-READ-EOF throw then
      s STR:DATA over + c@ RBRACK <>
   while
      {: i:n :} s i VALUE-END {: e:n :}
      v i e PART body execute 0= if exit then
      s e NEXT-ITEM
   repeat drop ;

\ The str is the fix, as in ELEMENTS.
: MEMBERS ( R value str [ R value value -- R bool ] -- R )
   {: v fs:str body :}
   v OBJECT? 0= if v s" an object" fs NOT-KIND then
   v RECORDED? if v body RECORDED-MEMBERS exit then
   v TEXT$ {: s:str :}
   s 1 WS-END begin
      dup s STR:LEN >= if E-JSON-READ-EOF throw then
      s STR:DATA over + c@ RBRACE <>
   while
      {: k:n :} s k MEMBER-ENDS {: ke:n i:n e:n :}
      v k ke PART v i e PART body execute 0= if exit then
      s e NEXT-ITEM
   repeat drop ;

public

: EACH ( R value [ R value -- R ] -- R ) {: v body :}
   v s" walk only an array with JSON:EACH"
   [: body execute true ;] ELEMENTS ;

\ The name is the key as written, a string value.
: EACH-MEMBER ( R value [ R value value -- R ] -- R )
   {: v body :}
   v s" walk only an object with JSON:EACH-MEMBER"
   [: body execute true ;] MEMBERS ;

: EACH-WHILE ( R value [ R value -- R bool ] -- R )
   {: v body :}
   v s" walk only an array with JSON:EACH-WHILE" body ELEMENTS ;

: EACH-MEMBER-WHILE ( R value [ R value value -- R bool ] -- R )
   {: v body :}
   v s" walk only an object with JSON:EACH-MEMBER-WHILE" body MEMBERS ;

\ An event WALK gives. A name is the member's name as written, a string value;
\ a close carries the whole container that just ended.
ENUM event
   VARIANT open-object ;VARIANT
   VARIANT open-array ;VARIANT
   VARIANT name FIELD value value ;VARIANT
   VARIANT scalar FIELD value value ;VARIANT
   VARIANT close FIELD value value ;VARIANT
;ENUM

private

: PUSH-START ( ^cursor ^VEC:vector<n> -- ) {: state:^ starts:^ :}
   state TOKEN-START starts VEC:PUSH ! ;

\ The container the cursor just closed; its start is popped.
: CLOSED ( ^cursor ^VEC:vector<n> -- value ) {: state:^ starts:^ :}
   starts VEC:COUNT 1- {: top:n :}
   starts top VEC:AT @ {: at:n :}
   starts top VEC:RESIZE-N
   state CURSOR-SRC @ at  state CURSOR-TOK-AT @ 1+ at -  VALUE-MAKE ;

: NEXT-EVENT ( ^cursor ^VEC:vector<n> -- event ) {: state:^ starts:^ :}
   state NEXT-INNER {: tok:n :}
   tok OPENER? if state starts PUSH-START then
   tok T-OBJ = if JSON-EVENT:OPEN-OBJECT exit then
   tok T-ARR = if JSON-EVENT:OPEN-ARRAY exit then
   tok CLOSER? if state starts CLOSED JSON-EVENT:CLOSE exit then
   tok T-KEY = if state NAME-VALUE JSON-EVENT:NAME exit then
   state TOKEN-VALUE JSON-EVENT:SCALAR ;

\ The walk ends after the root's close, or a scalar root's one event, when no
\ container is open.
: EVENTS ( R ^cursor ^VEC:vector<n> [ R event -- R bool ] -- R )
   {: state:^ starts:^ body :}
   begin
      state starts NEXT-EVENT body execute 0= if exit then
      starts VEC:COUNT 0<>
   while repeat ;

public

\ Reads the value once and runs the body on each event in text order: an open
\ before its container's names and values, a name before its member's value, a
\ close after them. It stops after the event the body answers false.
: WALK ( R value [ R event -- R bool ] -- R ) {: v body :}
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: starts:^ :}
   [: v [: starts body EVENTS ;] WITH-CURSOR ;]
   [: starts VEC:DELETE ;] finally ;

private

\ Opens the value the cursor reads next and answers its `{`; any other
\ value is rejected with its kind.
: ENTER-OBJECT ( ^cursor -- n ) {: state:^ :}
   state NEXT-INNER T-OBJ = if state TOKEN-START exit then
   state s" an object" s" write an object here" WRONG-KIND ;

: MISSING ( ^cursor n str -- ) {: state:^ at:n name:str :}
   state at REJECT-HEAD
   s" a member " REASON:APPEND  name REASON:SHOWN REASON:QUOTE
   REASON:FOUND s" none" REASON:APPEND
   REASON:FIX s" add the member to the object" REASON:APPEND
   E-MEMBER REASON:STOP ;

: OFFSET-OF ( value -- n )
   PLAIN VALUE-UNMAKE {: doc:^ at:n len:n :} at ;

\ Throws E-MEMBER at the object's `{`: it has no member of that name.
: ABSENT ( value str -- value ) {: v name:str :}
   v [: v OFFSET-OF name MISSING ;] WITH-CURSOR ;

\ Rejects, as a cursor reading members does, a value that is not an object,
\ then a name no text can be.
: LOOKUP-REJECT ( value str -- ) {: v name:str :}
   v [: dup ENTER-OBJECT drop name REQUIRE-KEY-SPAN ;] WITH-CURSOR ;

: MATCH-AT ( ^cursor str -- bool ) {: state:^ want:str :}
   state NEXT-INNER drop
   state want MATCH-INNER ;

\ A string's text inside its quotes. A value of one quote answers length
\ -1, which QUOTED= answers false for before reading.
: INSIDE$ ( value -- str )
   VALUE-UNMAKE {: doc:^ at:n len:n :}
   doc at + 1+ len 2 - >str ;

\ Whether a value starts with a quote and holds two bytes or more; a lone
\ quote is left to the cursor, which rejects it.
: QUOTED? ( value -- bool ) {: v :}
   v STRING?  v TEXT$ STR:LEN 1 >  and ;

: ESCAPED? ( str -- bool )
   BACKSLASH STR:INDEX-OF MATCH option
     none OF false ENDOF
     some OF drop true ENDOF
   ;MATCH ;

\ Whether a string value decodes to want. Decoding shortens a string with an
\ escape and keeps any other; it streams, so no buffer bounds it.
: QUOTED= ( value str -- bool ) {: v want:str :}
   v INSIDE$ {: raw:str :}
   raw STR:LEN want STR:LEN - {: more:n :}
   more 0< if false exit then
   more 0= if
      raw want STR:= 0= if false exit then  raw ESCAPED? 0= exit
   then
   raw ESCAPED? 0= if false exit then
   v [: want MATCH-AT ;] WITH-CURSOR ;

: POINTED ( ^cursor str ^VEC:vector<u8> -- option<value> )
   {: state:^ s:str out:^ :}
   state s out SEEK {: at:n len:n found:bool :}
   found 0= if OPTION:NONE exit then
   state CURSOR-SRC @ at len VALUE-MAKE OPTION:SOME ;

\ FIND in a recorded object, as RECORDED-ELEMENTS.
: RECORDED-FIND ( value str -- option<value> ) {: v want:str :}
   v RECORD-OF {: s:str r:^ :}
   r 1 NEST-AFTER  s 1 WS-END begin
      s STR:DATA over + c@ RBRACE <>
   while
      {: next:^ k:n :} s k next r MEMBER-AT {: name item e:n after:^ :}
      name want QUOTED= if item OPTION:SOME exit then
      after  s e NEXT-ITEM
   repeat drop drop OPTION:NONE ;

public

\ None for an object without the member; a value that is not an object
\ throws E-MEMBER.
: FIND ( value str -- option<value> ) {: v name:str :}
   v OBJECT? 0= name BAD-KEY? or if v name LOOKUP-REJECT then
   v RECORDED? if v name RECORDED-FIND exit then
   v TEXT$ {: s:str :}
   s 1 WS-END begin
      dup s STR:LEN >= if E-JSON-READ-EOF throw then
      s STR:DATA over + c@ RBRACE <>
   while
      {: k:n :} s k MEMBER-ENDS {: ke:n i:n e:n :}
      v k ke PART name QUOTED= if v i e PART OPTION:SOME exit then
      s e NEXT-ITEM
   repeat drop OPTION:NONE ;

\ The member of that decoded name. A value that is not an object, or an
\ object without the member, throws E-MEMBER.
: GET ( value str -- value ) {: v name:str :}
   v name FIND MATCH option
     none OF v name ABSENT ENDOF
     some OF ENDOF
   ;MATCH ;

\ Whether an object has a member of that decoded name. A value that is not an
\ object throws E-MEMBER.
: MEMBER? ( value str -- bool )
   FIND MATCH option
     none OF false ENDOF
     some OF drop true ENDOF
   ;MATCH ;

private

\ Follow a validated pointer token on a recorded container. Its child keeps
\ the existing record anchor, including when that child is the result.
: RECORDED-DESCEND ( value str -- option<value> ) {: v token:str :}
   v OBJECT? if v token RECORDED-FIND exit then
   v ARRAY? 0= if OPTION:NONE exit then
   token v TEXT$ STR:LEN POINTER-INDEX? 0= if drop OPTION:NONE exit then
   v swap ARRAY-POINT ;

\ Once a pointer reaches a plain scalar there can be no further location.
\ The token bounds/escape validation was done once by AT, not each suffix.
: RECORDED-POINTED ( value str ^VEC:vector<u8> -- option<value> )
   {: v s:str out:^ :}
   v 0 begin dup s STR:LEN < while
      {: current at:n :}
      s at 1+ TOKEN-END {: end:n :}
      current RECORDED? 0= if OPTION:NONE exit then
      current s STR:DATA at 1+ end out UNESCAPE RECORDED-DESCEND
      MATCH option
         none OF OPTION:NONE exit ENDOF
         some OF ENDOF
      ;MATCH end
   repeat drop OPTION:SOME ;

public

\ The value the RFC 6901 pointer names from this one, none for no such place.
\ A pointer POINTER? rejects throws E-JSON-POINTER before anything is read.
: AT ( value str -- option<value> ) {: v s:str :}
   s POINTER? 0= if E-JSON-POINTER throw then
   HEAP:ALLOCATOR s STR:LEN [type] u8 VEC:NEW-N {: out:^ :}
   [: v RECORDED? if v s out RECORDED-POINTED else
         v [: s out POINTED ;] WITH-CURSOR then ;]
   [: out VEC:DELETE ;] finally ;

private

\ Runs body on a listed member; skips another under `*`, else rejects it.
: LISTED-RUN ( R value value str n bool [ R value n -- R ] -- R )
   {: name m list:str count:n wild:bool body :}
   list count [: name swap QUOTED= ;] LISTED-INDEX {: idx:n :}
   idx 0< 0= if m idx body execute exit then
   wild if exit then
   name [: name OFFSET-OF list count UNKNOWN-AT ;] WITH-CURSOR ;

\ The offset of the object's `}`.
: CLOSE-OFFSET ( value -- n )
   PLAIN VALUE-UNMAKE {: doc:^ at:n len:n :} at len + 1- ;

\ Rejects the name at start when it is required and no member has it;
\ answers the next name's start.
: LISTED-PRESENT ( n value str -- n ) {: start:n v list:str :}
   list start NAME-AT {: name:str next:n :}
   name OPTIONAL? if next exit then
   v name MEMBER? if next exit then
   v [: v CLOSE-OFFSET name MISSING-AT ;] WITH-CURSOR ;

public

: EACH-LISTED ( R value str [ R value n -- R ] -- R )
   {: v list:str body :}
   list LISTED {: names:str wild:bool :}
   names READ-NAME-COUNT {: count:n :}
   v s" write an object here"
   [: names count wild body LISTED-RUN true ;] MEMBERS
   0 count 0 ?do v names LISTED-PRESENT loop drop ;

private

: NEXT-STRING ( ^cursor -- ) {: state:^ :}
   state NEXT-INNER T-STR <> if
      state s" a string" s" write a string" WRONG-KIND
   then ;

\ Lends body the next string, decoded into the vector.
: DECODE-RUN ( R ^cursor ^VEC:vector<u8> [ R str -- S ] -- S )
   {: state:^ text:^ body :}
   state NEXT-STRING
   state text DECODED$ body execute ;

\ Throws E-MEMBER at the current token, the found part the token.
: WHOLE-REJECT ( ^cursor -- )
   s" a whole number from -9223372036854775808 to 9223372036854775807"
   s" write a whole number in that range" E-MEMBER REJECT-TOKEN ;

\ Reads the value's token to reject it at its place.
: NOT-WHOLE ( ^cursor -- )
   {: state:^ :}
   state NEXT-INNER drop  state WHOLE-REJECT ;

: BOOL-AT ( ^cursor -- bool ) {: state:^ :}
   state NEXT-INNER {: tok:n :}
   tok T-TRUE = if true exit then
   tok T-FALSE <> if
      state s" true or false" s" write true or false" E-MEMBER
      REJECT-TOKEN
   then
   false ;

public

: STRING= ( value str -- bool ) {: v want:str :}
   v STRING? 0= if false exit then
   v want QUOTED= ;

\ Whether the object's member of that decoded name is the string want; false
\ for a value that is not an object or a member absent or not a string.
: MEMBER= ( value str str -- bool ) {: v name:str want:str :}
   v OBJECT? 0= if false exit then
   v name FIND MATCH option
     none OF false ENDOF
     some OF want STRING= ENDOF
   ;MATCH ;

\ The text is lent for the call only: the bytes inside the quotes when the
\ string holds no escape, else its decoding in a vector of its own.
: WITH-STRING ( R value [ R &str -- S ] -- S ) {: v body :}
   v QUOTED? if
      v INSIDE$ dup ESCAPED? 0= if body execute exit then
      drop
   then
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   [: v [: text body DECODE-RUN ;] WITH-CURSOR ;]
   [: text VEC:DELETE ;] finally ;

\ Appends the string's decoded bytes after the vector's own.
: APPEND-STRING ( value ^VEC:vector<u8> -- ) {: v out:^ :}
   v QUOTED? if
      v INSIDE$ dup ESCAPED? 0= if out VEC:APPEND exit then
      drop
   then
   v [: dup NEXT-STRING out DECODE-APPEND ;] WITH-CURSOR ;

\ A number whose value is whole and fits a signed cell.
: >N ( value -- n )
   {: v :}
   v WHOLE-VALUE MATCH option
     none OF v [: NOT-WHOLE ;] WITH-CURSOR ENDOF
     some OF ENDOF
   ;MATCH ;

\ A value is parsed text, so `t` begins true and `f` false; the cursor
\ rejects any other value at its place.
: >BOOL ( value -- bool ) {: v :}
   v FIRST-BYTE {: b:n :}
   b CH-T = if true exit then
   b CH-F = if false exit then
   v [: BOOL-AT ;] WITH-CURSOR ;

private

: VALUE-REJECT ( ^cursor str str -- ) {: state:^ es:str fs:str :}
   state state CURSOR-POS @ es fs E-MEMBER REJECT-AT ;

public

\ Throws E-MEMBER at the value's first byte with this expected text and fix.
: REJECT ( value str str -- ) {: v es:str fs:str :}
   v [: es fs VALUE-REJECT ;] WITH-CURSOR ;

private

\ ---- containment -----------------------------------------------------------

\ CONTAINS? decides one pair of values at a time, a of the container text and
\ b of the contained one, with no nesting on the return stack. Two objects or
\ two arrays open a probe; two scalars are contained when VALUE= holds, and
\ any other pair is not. A probe steps through b's members or elements, each a
\ pair to decide: an object's against a's member of the same name, an array's
\ against a's elements in turn until one contains it.

\ A container of b held open against a's of its kind, T-OBJ or T-ARR: next
\ is the offset in b's text of b's next member or element, tried the offset
\ in a's text of the element of a an array's is tried against next.
STRUCTURE probe DERIVE addr
   FIELD kind n
   FIELD a value
   FIELD b value
   FIELD next n
   FIELD tried n
;STRUCTURE

\ The search, a record WITH-RECORD lends zeroed: its probes, outermost first,
\ and the pair a and b to decide next.
STRUCTURE search DERIVE addr
   FIELD probes ^VEC:vector<probe>
   FIELD a value
   FIELD b value
;STRUCTURE

\ The search's states: the pair is due; the innermost probe steps on; the
\ pair decided last is contained, or not. Yes or no with no probe open is the
\ answer.
0 constant C-PAIR
1 constant C-STEP
2 constant C-YES
3 constant C-NO

: INNER ( ^search -- ^probe )
   {: s:^ :}
   s SEARCH-PROBES @ {: v:^ :}
   v  v VEC:COUNT 1-  VEC:AT ;

\ Closes the innermost probe, which answers state.
: CLOSE-PROBE ( ^search n -- n )
   {: s:^ state:n :}
   s SEARCH-PROBES @ {: v:^ :}
   v  v VEC:COUNT 1-  VEC:RESIZE-N
   state ;

\ The offset of a container's first member or element, or of its close.
: FIRST-ITEM ( value -- n )
   TEXT$ 1 WS-END ;

\ Whether a container's item at offset i is its close.
: CLOSER-AT? ( value n -- bool )
   {: v i:n :}
   v TEXT$ i BYTE {: c:n :}
   c RBRACE =  c RBRACK =  or ;

\ The element of an array at offset i.
: ITEM ( value n -- value )
   {: v i:n :}
   v i  v TEXT$ i VALUE-END  PART ;

\ The offset of the item after an array's element at offset i.
: ITEM-AFTER ( value n -- n )
   {: v i:n :}
   v TEXT$ {: t:str :}
   t  t i VALUE-END  NEXT-ITEM ;

\ The offset of the item after an object's member at offset k.
: MEMBER-AFTER ( value n -- n )
   {: v k:n :}
   v TEXT$ {: t:str :}
   t  t k MEMBER-ENDS nip nip  NEXT-ITEM ;

\ Opens a probe of kind on the due pair.
: OPEN-PROBE ( ^search n -- n )
   {: s:^ kind:n :}
   s SEARCH-A @  s SEARCH-B @ {: a b :}
   s SEARCH-PROBES @ VEC:PUSH {: p:^ :}
   kind p PROBE-KIND !
   a p PROBE-A !  b p PROBE-B !
   b FIRST-ITEM p PROBE-NEXT !
   a FIRST-ITEM p PROBE-TRIED !
   C-STEP ;

: CONTAINER? ( value -- bool )
   {: v :}
   v OBJECT? v ARRAY? or ;

\ Whether two scalars are equal; a container equals no other kind's value.
: SAME? ( value value -- bool )
   {: a b :}
   a CONTAINER? b CONTAINER? or if false exit then
   a TEXT$ b TEXT$ VALUE= ;

: DECIDE ( ^search -- n )
   {: s:^ :}
   s SEARCH-A @  s SEARCH-B @ {: a b :}
   a OBJECT? b OBJECT? and if s T-OBJ OPEN-PROBE exit then
   a ARRAY? b ARRAY? and if s T-ARR OPEN-PROBE exit then
   a b SAME? if C-YES else C-NO then ;

\ a's member of the decoded name, a string value as written.
: NAMED ( value value -- option<value> )
   {: a name :}
   name [: a swap FIND ;] WITH-STRING ;

\ b's member at the probe's next is due against a's member of its name; none
\ in a answers no.
: OBJECT-STEP ( ^search ^probe -- n )
   {: s:^ p:^ :}
   p PROBE-A @  p PROBE-B @ {: a b :}
   p PROBE-NEXT @ {: k:n :}
   b k CLOSER-AT? if s C-YES CLOSE-PROBE exit then
   b TEXT$ k MEMBER-ENDS {: ke:n i:n e:n :}
   a  b k ke PART  NAMED MATCH option
     none OF s C-NO CLOSE-PROBE ENDOF
     some OF s SEARCH-A !  b i e PART s SEARCH-B !  C-PAIR ENDOF
   ;MATCH ;

\ b's element at the probe's next is due against a's at tried; past a's last
\ element no element of a contains it.
: ARRAY-STEP ( ^search ^probe -- n )
   {: s:^ p:^ :}
   p PROBE-A @  p PROBE-B @ {: a b :}
   p PROBE-NEXT @  p PROBE-TRIED @ {: k:n j:n :}
   b k CLOSER-AT? if s C-YES CLOSE-PROBE exit then
   a j CLOSER-AT? if s C-NO CLOSE-PROBE exit then
   a j ITEM s SEARCH-A !
   b k ITEM s SEARCH-B !
   C-PAIR ;

: OBJECT-BACK ( ^search ^probe n -- n )
   {: s:^ p:^ state:n :}
   state C-NO = if s C-NO CLOSE-PROBE exit then
   p PROBE-B @  p PROBE-NEXT @  MEMBER-AFTER p PROBE-NEXT !
   C-STEP ;

\ No tries a's next element; yes takes b's next element from a's first.
: ARRAY-BACK ( ^search ^probe n -- n )
   {: s:^ p:^ state:n :}
   p PROBE-A @  p PROBE-B @ {: a b :}
   state C-NO = if
      a  p PROBE-TRIED @  ITEM-AFTER p PROBE-TRIED !  C-STEP exit
   then
   b  p PROBE-NEXT @  ITEM-AFTER p PROBE-NEXT !
   a FIRST-ITEM p PROBE-TRIED !
   C-STEP ;

: STEP-ON ( ^search -- n )
   {: s:^ :}
   s INNER {: p:^ :}
   p PROBE-KIND @ T-OBJ = if s p OBJECT-STEP exit then
   s p ARRAY-STEP ;

\ The innermost probe takes the answer to the pair it made due.
: ANSWER-BACK ( ^search n -- n )
   {: s:^ state:n :}
   s INNER {: p:^ :}
   p PROBE-KIND @ T-OBJ = if s p state OBJECT-BACK exit then
   s p state ARRAY-BACK ;

: MOVE-ON ( ^search n -- n )
   {: s:^ state:n :}
   state C-PAIR = if s DECIDE exit then
   state C-STEP = if s STEP-ON exit then
   s state ANSWER-BACK ;

: SETTLED? ( ^search n -- bool )
   {: s:^ state:n :}
   state C-YES >=  s SEARCH-PROBES @ VEC:COUNT 0=  and ;

: SEARCH-RUN ( value value ^search -- bool )
   {: a b s:^ :}
   a s SEARCH-A !  b s SEARCH-B !
   C-PAIR begin s over SETTLED? 0= while s swap MOVE-ON repeat
   C-YES = ;

\ The search in record s; a throw or a halt leaves no probe vector behind.
: SEARCH-IN ( value value ^search -- bool )
   {: a b s:^ :}
   HEAP:ALLOCATOR 0 [type] probe VEC:NEW s SEARCH-PROBES !
   [: a b s SEARCH-RUN ;] [: s SEARCH-PROBES @ VEC:DELETE ;] finally ;

\ Whether some element of array a equals scalar b.
: HAS-ELEMENT? ( value value -- bool )
   {: a b :}
   false a [: nip b SAME? dup 0= ;] EACH-WHILE ;

public

\ Whether the value of text a contains that of text b, as PostgreSQL's jsonb
\ `@>` decides: an object contains an object when each member of b is
\ contained by a's member of the same decoded name; an array contains an array
\ when each element of b is contained by some element of a, in any order, once
\ or more; two scalars when VALUE= holds, so numbers by value and strings by
\ decoded bytes; no other pair. At the top only, as in jsonb, an array also
\ contains a scalar equal to one of its elements. Each text is read whole by
\ PARSE, which throws on a malformed text or a repeated member name. A number
\ whose exponent leaves a cell throws, as in VALUE=, only once the search
\ compares it with a scalar, so [1e99999999999999999999,1] @> [1] throws where
\ [1,1e99999999999999999999] @> [1] holds. No nesting reaches the return stack,
\ and time is at most proportional to the product of the two texts' sizes.
: CONTAINS? ( str str -- bool )
   {: ta:str tb:str :}
   ta PARSE  tb PARSE {: a b :}
   a ARRAY?  b CONTAINER? 0=  and if a b HAS-ELEMENT? exit then
   a b [type] search [: SEARCH-IN ;] MEM:WITH-RECORD ;

;package
