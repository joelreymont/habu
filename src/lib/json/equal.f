\ equal.f - VALUE=, whether two JSON texts hold the same value, and
\ NUMBER-COMPARE, the order of two numbers. A file of package JSON
\ (src/lib/json.f).
\
\ Two numbers are equal when their values are, decided on the lexemes the
\ reader admitted, with no conversion to binary64: a nonzero value is the sign,
\ the significant digits d1..dn (the integer and fraction digits from the first
\ nonzero through the last nonzero) and the point exponent x of
\ 0.d1..dn * 10^x. Every zero has no significant digits and equals every other.
\
\ VALUE= compares text a with text b in two passes: an index pass reads b once
\ into entries; the walk then reads a once against them, and reads again only
\ each string of b it compares. Each number is read once, by the pass that
\ meets it, into what NUMBER= compares. The walk is a record MEM:WITH-RECORD
\ lends zeroed; it holds b's entries, b's keys, a's strings, the member list,
\ its spare and the frames as vectors on HEAP:ALLOCATOR.

require src/lib/memory.f
require src/lib/sort.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/json/read.f

package JSON

private

: NUMERIC? ( n -- bool )
   dup T-INT = swap T-FLOAT = or ;


\ ---- numbers by value -----------------------------------------------------

MEM-MAX-N negate 1- constant LEAST-N
MEM-MAX-N 10 / constant TEN-CUT              \ m * 10 stays a cell for m >= -TEN-CUT
MEM-MAX-N 10 mod 1+ constant TEN-LAST        \ the largest digit after m = -TEN-CUT

: EXP-MARK? ( n -- bool )
   dup EXP-LOWER = swap EXP-UPPER = or ;

: SIGNIFICANT? ( n -- bool )
   dup STR:DIGIT? swap ZERO <> and ;


\ One mantissa byte at offset i onto the offsets of the first and the last
\ significant digit and of the point so far, -1 for none yet. A second point
\ throws E-JSON-READ-MALFORMED: the digit walks step over one.
: MANTISSA-BYTE ( n n n ^u8 n -- n n n n )
   {: f:n l:n dot:n p:^ i:n :}
   p i + c@ {: c:n :}
   c DOT = if
      dot 0< 0= if E-JSON-READ-MALFORMED throw then
      f l i  i 1+ exit
   then
   c SIGNIFICANT? 0= if f l dot  i 1+ exit then
   f 0< if i else f then  i dot  i 1+ ;

\ The offsets of the first and the last significant digit and of the point,
\ each -1 without one, then the mantissa's end: the exponent marker or u.
: MANTISSA ( str -- n n n n )
   {: s:str :}
   -1 -1 -1 0
   begin dup s STR:LEN < if dup s STR:DATA + c@ EXP-MARK? 0= else false then
   while s STR:DATA swap MANTISSA-BYTE repeat ;


\ Digit d onto m, a negated number so far: one past LEAST-N is
\ E-JSON-READ-NUMBER, decided before the product could wrap.
: DIGIT-ONTO ( n n -- n )
   {: m:n d:n :}
   m TEN-CUT negate < if E-JSON-READ-NUMBER throw then
   m TEN-CUT negate =  d TEN-LAST >  and if E-JSON-READ-NUMBER throw then
   m 10 * d - ;


\ The exponent the lexeme states after its mantissa's end m, 0 without one
\ or for a marker that ends the lexeme; one a signed cell cannot hold is
\ E-JSON-READ-NUMBER.
: STATED-EXP ( str n -- n )
   {: s:str m:n :}
   m 1+ {: at:n :}
   at s STR:LEN >= if 0 exit then
   s STR:DATA at + c@ {: sign:n :}
   sign PLUS =  sign MINUS =  or if at 1+ else at then {: from:n :}
   0 s STR:LEN from ?do s STR:DATA i + c@ ZERO - DIGIT-ONTO loop
   sign MINUS = if exit then
   dup LEAST-N = if E-JSON-READ-NUMBER throw then
   negate ;


: EXP+ ( n n -- n )
   {: x:n e:n :}
   e 0 > if x MEM-MAX-N e - > if E-JSON-READ-NUMBER throw then then
   e 0 < if x LEAST-N e - < if E-JSON-READ-NUMBER throw then then
   x e + ;


\ x for the first significant digit at offset f, the point at offset dot (the
\ mantissa's end without one) and the stated exponent e.
: POINT-EXP ( n n n -- n )
   {: dot:n f:n e:n :}
   dot f -  f dot > if 1+ then  e EXP+ ;

\ How many significant digits lie from offset f through offset l, the point
\ at offset dot not counted.
: DIGIT-COUNT ( n n n -- n )
   {: f:n l:n dot:n :}
   l f - 1+  f dot <  dot l <  and if 1- then ;

\ A lexeme's x, first significant digit's offset and digit count, 0 0 0 for a
\ zero whatever its exponent, from one scan; a nonzero's exponent past a cell
\ is E-JSON-READ-NUMBER.
: DIGITS ( ^u8 n -- n n n )
   {: p:^ u:n :}
   p u >str MANTISSA {: f:n l:n dot:n m:n :}
   f 0< if 0 0 0 exit then
   p u >str m STATED-EXP {: e:n :}
   dot 0< if m else dot then {: at:n :}
   at f e POINT-EXP  f  f l at DIGIT-COUNT ;


\ The offset of the digit after the one at offset i, below the last.
: NEXT-DIGIT ( ^u8 n -- n )
   {: p:^ i:n :}
   i 1+ dup p + c@ DOT = if 1+ then ;


\ Whether count significant digits from a and from b are the same, byte for
\ byte, each side stepping over its point.
: SAME-DIGITS? ( ^u8 ^u8 n -- bool )
   {: a:^ b:^ count:n :}
   0 0  count 0 ?do
      over a + c@  over b + c@  <> if 2drop false unloop exit then
      i count 1- < if swap a swap NEXT-DIGIT swap b swap NEXT-DIGIT then
   loop
   2drop true ;


: NEGATIVE? ( ^u8 -- bool )
   c@ MINUS = ;


\ Whether two lexemes have one value, each given by its bytes and what DIGITS
\ answers for it.
: NUMBER= ( ^u8 n n n ^u8 n n n -- bool )
   {: a:^ xa:n fa:n na:n b:^ xb:n fb:n nb:n :}
   na 0=  nb 0= {: za:bool zb:bool :}
   za zb and if true exit then
   za zb or if false exit then
   a NEGATIVE?  b NEGATIVE?  xor if false exit then
   xa xb <>  na nb <>  or if false exit then
   a fa +  b fb +  na SAME-DIGITS? ;


\ -1, 0 or 1 as m is below, equal to or above k.
: CELL-ORDER ( n n -- n )
   {: m:n k:n :}
   m k < if -1 exit then
   m k > if 1 exit then
   0 ;

\ The order of the first count significant digits from a and from b, each side
\ stepping over its point.
: DIGIT-ORDER ( ^u8 ^u8 n -- n )
   {: a:^ b:^ count:n :}
   0 0  count 0 ?do
      over a + c@  over b + c@  CELL-ORDER
      dup 0<> if nip nip unloop exit then drop
      i count 1- < if swap a swap NEXT-DIGIT swap b swap NEXT-DIGIT then
   loop
   2drop 0 ;

\ The order of two nonzero magnitudes, each given by its bytes and what DIGITS
\ answers for it.
: MAGNITUDE-ORDER ( ^u8 n n n ^u8 n n n -- n )
   {: a:^ xa:n fa:n na:n b:^ xb:n fb:n nb:n :}
   xa xb <> if xa xb CELL-ORDER exit then
   a fa +  b fb +  na nb min DIGIT-ORDER {: d:n :}
   d 0<> if d exit then
   na nb CELL-ORDER ;

\ -1, 0 or 1 for a lexeme at p with count significant digits.
: VALUE-SIGN ( ^u8 n -- n )
   {: p:^ count:n :}
   count 0= if 0 exit then
   p NEGATIVE? if -1 exit then
   1 ;

: NUMBER-ORDER ( str str -- n )
   {: a:str b:str :}
   a STR:DATA a STR:LEN DIGITS {: xa:n fa:n na:n :}
   b STR:DATA b STR:LEN DIGITS {: xb:n fb:n nb:n :}
   a STR:DATA na VALUE-SIGN  b STR:DATA nb VALUE-SIGN {: sa:n sb:n :}
   sa sb <> if sa sb CELL-ORDER exit then
   sa 0= if 0 exit then
   a STR:DATA xa fa na b STR:DATA xb fb nb MAGNITUDE-ORDER sa * ;

\ NUMBER-ORDER's answer replaces the slot under the lexemes, so the quotation
\ under catch leaves the types it was given.
: ORDER-SLOT ( n str str -- n str str )
   {: a:str b:str :}
   drop  a b NUMBER-ORDER  a b ;


\ A number whose exponents a cell cannot hold is rejected at its token.
: EXP-REJECT ( ^cursor n -- )
   {: state:^ code:n :}
   code READER-CODE? if
      state s" a number whose exponent a signed cell holds"
      s" write the number with an exponent nearer zero" code REJECT-TOKEN
   then
   code throw ;

\ DIGITS's three results replace the slots under the cursor, so the quotation
\ under catch leaves the types it was given.
: DIGITS-SLOT ( n n n ^cursor -- n n n ^cursor )
   {: state:^ :}
   drop drop drop  state RAW-SPAN$ dup STR:DATA swap STR:LEN DIGITS  state ;

\ The cursor's number token as DIGITS reads it.
: TOKEN-DIGITS ( ^cursor -- n n n )
   {: state:^ :}
   0 0 0 state [: DIGITS-SLOT ;] catch {: code:n :} drop
   code 0<> if state code EXP-REJECT then ;


\ ---- the walk --------------------------------------------------------------

: SAME-KIND? ( n n -- bool )
   {: ka:n kb:n :}
   ka kb =  ka NUMERIC? kb NUMERIC? and  or ;


\ One value of b: start..start+len its bytes, quotes included; next the first
\ entry past its own; parent -1 at the top. count and first: a container's
\ children and an object's first member's place, or a number's digit count and
\ first significant digit's offset, with exp its point exponent (DIGITS).
STRUCTURE entry DERIVE addr
   FIELD kind n
   FIELD start n
   FIELD len n
   FIELD count n
   FIELD next n
   FIELD parent n
   FIELD key-at n
   FIELD key-len n
   FIELD first n
   FIELD exp n
   FIELD matched bool
;STRUCTURE

\ One container open on both sides, kind T-ARR or T-OBJ, against b's entry; due
\ is the entry an array's next element compares with, count the children
\ matched so far.
STRUCTURE frame DERIVE addr
   FIELD kind n
   FIELD entry n
   FIELD due n
   FIELD count n
;STRUCTURE

\ VALUE='s walk, a record WITH-RECORD lends zeroed: every count starts at 0,
\ no cursor owns a stack and no vector is made. keys: b's keys, decoded end
\ to end; buf: a's string or key decoded last. level and peak: b's
\ containers open as the index pass reads, now and at most; num-exp,
\ num-first and num-count: a's number under record a, as an entry holds b's.
STRUCTURE walk DERIVE addr
   FIELD a cursor
   FIELD b cursor
   FIELD s cursor
   FIELD frames ^VEC:vector<frame>
   FIELD depth n
   FIELD entries ^VEC:vector<entry>
   FIELD open n
   FIELD level n
   FIELD peak n
   FIELD members ^VEC:vector<n>
   FIELD spare ^VEC:vector<n>
   FIELD member-n n
   FIELD keys ^VEC:vector<u8>
   FIELD key-at n
   FIELD key-len n
   FIELD due n
   FIELD buf ^VEC:vector<u8>
   FIELD num-exp n
   FIELD num-first n
   FIELD num-count n
;STRUCTURE

\ The walk's states: a value is due under a's cursor and entry due; the
\ innermost frame reads on, past an equal value or into one just opened; the
\ two answers.
0 constant W-VALUE
1 constant W-ON
2 constant W-SAME
3 constant W-DIFFERENT

: ENTRY ( ^walk n -- ^entry )
   {: w:^ i:n :}
   w WALK-ENTRIES @ i VEC:AT ;

: FRAME ( ^walk n -- ^frame )
   {: w:^ i:n :}
   w WALK-FRAMES @ i VEC:AT ;

: TOP ( ^walk -- ^frame )
   {: w:^ :}
   w  w WALK-DEPTH @ 1-  FRAME ;


\ ---- the scratch ------------------------------------------------------------

\ The entries' first room for b's v bytes. n values take at least 2n-1 bytes,
\ so (v+1)/2 entries hold any b of v bytes. ENTRIES-0 is the smaller of that
\ and the larger of v/10+1 entries and ENTRY-FLOOR: a b whose bound is within
\ the floor never grows its entries; a longer one grows them only past v/10+1.
2048 ENTRY-BYTES / constant ENTRY-FLOOR      \ the entries 2048 bytes hold

: ENTRIES-0 ( n -- n )
   {: v:n :}
   v 1+ 2 /  v 10 / 1+ ENTRY-FLOOR max  min ;

\ The entries for b's v bytes, and the vectors b's keys and a's strings decode
\ into.
: WALK-INIT ( ^walk n -- )
   {: w:^ v:n :}
   HEAP:ALLOCATOR {: al:^ :}
   al 0 [type] entry VEC:NEW w WALK-ENTRIES !
   w WALK-ENTRIES @  v ENTRIES-0  VEC:RESERVE-N
   al 0 [type] u8 VEC:NEW w WALK-KEYS !
   al 0 [type] u8 VEC:NEW w WALK-BUF !
   -1 w WALK-OPEN ! ;


\ The member list and its spare, a place per member, and a frame for each
\ level of b's deepest container: a frame is a container open in both texts.
: LAY-LISTS ( ^walk -- )
   {: w:^ :}
   w WALK-MEMBER-N @ {: m:n :}
   HEAP:ALLOCATOR m [type] n VEC:NEW-N w WALK-MEMBERS !
   HEAP:ALLOCATOR m [type] n VEC:NEW-N w WALK-SPARE !
   HEAP:ALLOCATOR w WALK-PEAK @ [type] frame VEC:NEW-N w WALK-FRAMES ! ;


: WALK-FREE ( ^walk -- )
   {: w:^ :}
   w WALK-A MORE-RELEASE
   w WALK-B MORE-RELEASE
   w WALK-S MORE-RELEASE
   w WALK-ENTRIES @ VEC:DELETE
   w WALK-KEYS @ VEC:DELETE
   w WALK-BUF @ VEC:DELETE
   w WALK-MEMBERS @ VEC:DELETE
   w WALK-SPARE @ VEC:DELETE
   w WALK-FRAMES @ VEC:DELETE ;


\ ---- b's members -------------------------------------------------------------

: MEMBER@ ( ^walk n -- n )
   {: w:^ i:n :}
   w WALK-MEMBERS @ i VEC:AT @ ;

: MEMBER-KEY$ ( ^walk n -- str )
   {: w:^ r:n :}
   w r ENTRY {: ent:^ :}
   w WALK-KEYS @ ent ENTRY-KEY-AT @ VEC:AT  ent ENTRY-KEY-LEN @ >str ;


: MEMBER< ( ^walk n n -- bool )
   {: w:^ p:n q:n :}
   w p ENTRY ENTRY-PARENT @  w q ENTRY ENTRY-PARENT @ {: pp:n qp:n :}
   pp qp <> if pp qp < exit then
   w p MEMBER-KEY$  w q MEMBER-KEY$  STR:< ;


\ Whether the merge takes place i of the left run before place j of the right: on a
\ tie the left, so equal keys of one object keep document order.
: LEFT-NEXT? ( ^walk ^VEC:vector<n> n n n n -- bool )
   {: w:^ src:^ i:n j:n mid:n hi:n :}
   i mid >= if false exit then
   j hi >= if true exit then
   w  src j VEC:AT @  src i VEC:AT @  MEMBER< 0= ;


: MERGE-STEP ( n n ^walk ^VEC:vector<n> ^VEC:vector<n> n n n -- n n )
   {: i:n j:n w:^ src:^ dst:^ mid:n hi:n k:n :}
   w src i j mid hi LEFT-NEXT? if
      src i VEC:AT @  dst k VEC:AT !  i 1+ j exit
   then
   src j VEC:AT @  dst k VEC:AT !  i j 1+ ;


: MERGE-RUNS ( ^walk ^VEC:vector<n> ^VEC:vector<n> n n n -- )
   {: w:^ src:^ dst:^ lo:n mid:n hi:n :}
   lo mid
   hi lo ?do w src dst mid hi i MERGE-STEP loop
   2drop ;


: MERGE-PASS ( ^walk ^VEC:vector<n> ^VEC:vector<n> n n -- )
   {: w:^ src:^ dst:^ n:n width:n :}
   n 0 ?do
      w src dst  i  i width + n min  i width 2 * + n min  MERGE-RUNS
   width 2 * +loop ;


: SORT-ROUND ( ^walk n -- )
   {: w:^ width:n :}
   w WALK-MEMBERS @  w WALK-SPARE @ {: src:^ dst:^ :}
   w src dst  w WALK-MEMBER-N @  width MERGE-PASS
   dst w WALK-MEMBERS !
   src w WALK-SPARE ! ;


\ Stores place i in its member's object entry when the member before it has
\ another parent prev; answers its own parent.
: MARK-FIRST ( n ^walk n -- n )
   {: prev:n w:^ i:n :}
   w  w i MEMBER@  ENTRY ENTRY-PARENT @ {: obj:n :}
   obj prev <> if i  w obj ENTRY ENTRY-FIRST ! then
   obj ;


: SORT-MEMBERS ( ^walk -- )
   {: w:^ :}
   1 begin dup w WALK-MEMBER-N @ < while w over SORT-ROUND 2 * repeat drop
   -1  w WALK-MEMBER-N @ 0 ?do w i MARK-FIRST loop drop ;


\ Object entry obj's member whose key decodes to key, or -1. The first of equal keys is found each
\ time, so a key a repeats meets a member already matched and a key b repeats leaves one unmatched.
: FIND-MEMBER ( ^walk n str -- n )
   {: w:^ obj:n key:str :}
   w obj ENTRY {: o:^ :}
   o ENTRY-FIRST @  dup o ENTRY-COUNT @ + {: lo:n hi:n :}
   lo hi
   [: w swap MEMBER@ w swap MEMBER-KEY$ key STR:< ;]
   SORT:PARTITION-POINT {: at:n :}
   at hi = if -1 exit then
   w at MEMBER@ {: q:n :}
   w q MEMBER-KEY$ key STR:= if q else -1 then ;


\ ---- the index pass ----------------------------------------------------------

\ Appends the key under record b to b's keys as the key read last.
: KEEP-KEY ( ^walk -- )
   {: w:^ :}
   w WALK-KEYS @ {: keys:^ :}
   keys VEC:COUNT {: at:n :}
   w WALK-B keys DECODE-APPEND
   at w WALK-KEY-AT !
   keys VEC:COUNT at -  w WALK-KEY-LEN ! ;


\ Appends an entry for the value of kind under record b, a member's when the
\ innermost open entry is an object's, and answers its index.
: ADD-ENTRY ( ^walk n -- n )
   {: w:^ kind:n :}
   w WALK-B {: c:^ :}
   w WALK-ENTRIES @ VEC:COUNT {: r:n :}
   w WALK-OPEN @ {: obj:n :}
   w WALK-ENTRIES @ VEC:PUSH {: ent:^ :}
   kind ent ENTRY-KIND !
   c CURSOR-TOK-AT @  c CURSOR-TOK-LEN @
   kind T-STR = if 2 + swap 1- swap then
   ent ENTRY-LEN !  ent ENTRY-START !
   r 1+ ent ENTRY-NEXT !
   obj ent ENTRY-PARENT !
   obj 0 < if r exit then
   w obj ENTRY {: p:^ :}
   1 p ENTRY-COUNT +!
   p ENTRY-KIND @ T-OBJ = if
      w WALK-KEY-AT @ ent ENTRY-KEY-AT !
      w WALK-KEY-LEN @ ent ENTRY-KEY-LEN !
      1 w WALK-MEMBER-N +!
   then
   r ;


\ b's innermost open container closes: its bytes end past the closer, and
\ the next entry is its sibling's.
: CLOSE-ENTRY ( ^walk -- )
   {: w:^ :}
   w  w WALK-OPEN @  ENTRY {: ent:^ :}
   w WALK-B CURSOR-POS @  ent ENTRY-START @ -  ent ENTRY-LEN !
   w WALK-ENTRIES @ VEC:COUNT ent ENTRY-NEXT !
   ent ENTRY-PARENT @ w WALK-OPEN !
   -1 w WALK-LEVEL +! ;


\ Entry r, a container's, is b's innermost open one.
: OPEN-ENTRY ( ^walk n -- )
   {: w:^ r:n :}
   r w WALK-OPEN !
   1 w WALK-LEVEL +!
   w WALK-LEVEL @  w WALK-PEAK @  max  w WALK-PEAK ! ;


\ Entry r's number as DIGITS reads it.
: KEEP-NUMBER ( ^walk n -- )
   {: w:^ r:n :}
   w r ENTRY {: ent:^ :}
   w WALK-B TOKEN-DIGITS
   ent ENTRY-COUNT !  ent ENTRY-FIRST !  ent ENTRY-EXP ! ;


: INDEX-TOKEN ( ^walk n -- )
   {: w:^ kind:n :}
   kind T-KEY = if w KEEP-KEY exit then
   kind CLOSER? if w CLOSE-ENTRY exit then
   w kind ADD-ENTRY {: r:n :}
   kind NUMERIC? if w r KEEP-NUMBER then
   kind OPENER? if w r OPEN-ENTRY then ;


\ Reads b whole with record b into one entry per value, each number read once;
\ a key or a closer adds no entry and makes no room.
: INDEX ( ^walk str -- )
   {: w:^ b:str :}
   w WALK-B {: c:^ :}
   c b INIT-STATE
   begin c NEXT-INNER dup T-END <> while w swap INDEX-TOKEN repeat
   drop ;


\ Whether entry r is a member: its parent is an object's entry.
: ENTRY-MEMBER? ( ^walk n -- bool )
   {: w:^ r:n :}
   w r ENTRY ENTRY-PARENT @ {: p:n :}
   p 0< if false exit then
   w p ENTRY ENTRY-KIND @ T-OBJ = ;

\ Puts entry r at place at of the member list when it is a member; answers the
\ next place.
: LIST-ENTRY ( n ^walk n -- n )
   {: at:n w:^ r:n :}
   w r ENTRY-MEMBER? 0= if at exit then
   r  w WALK-MEMBERS @ at VEC:AT !  at 1+ ;

\ The member list, in b's order.
: LIST-MEMBERS ( ^walk -- )
   {: w:^ :}
   0  w WALK-ENTRIES @ VEC:COUNT 0 ?do w i LIST-ENTRY loop drop ;


\ ---- a against b's entries ---------------------------------------------------

\ a's number under record a as DIGITS reads it.
: KEEP-A-NUMBER ( ^walk -- )
   {: w:^ :}
   w WALK-A TOKEN-DIGITS
   w WALK-NUM-COUNT !  w WALK-NUM-FIRST !  w WALK-NUM-EXP ! ;

\ a's next token, a number read once.
: A-NEXT ( ^walk -- n )
   {: w:^ :}
   w WALK-A NEXT-INNER
   dup NUMERIC? if w KEEP-A-NUMBER then ;


: OPEN-FRAME ( ^walk n n -- n )
   {: w:^ kind:n r:n :}
   w  w WALK-DEPTH @  FRAME {: f:^ :}
   kind f FRAME-KIND !
   r f FRAME-ENTRY !
   r 1+ f FRAME-DUE !
   0 f FRAME-COUNT !
   w WALK-DEPTH @ 1+ w WALK-DEPTH !
   W-ON ;

: CLOSE-FRAME ( ^walk -- )
   {: w:^ :}
   w WALK-DEPTH @ 1- w WALK-DEPTH ! ;


\ Whether a's number equals entry r's, whose bytes start at raw.
: SAME-NUMBER? ( ^walk ^u8 ^entry -- bool )
   {: w:^ raw:^ r:^ :}
   w WALK-A RAW-SPAN$ STR:DATA
   w WALK-NUM-EXP @  w WALK-NUM-FIRST @  w WALK-NUM-COUNT @
   raw  r ENTRY-EXP @  r ENTRY-FIRST @  r ENTRY-COUNT @  NUMBER= ;


\ Whether a's scalar equals entry r of one kind with it: a string decodes into
\ buf and streams against r's bytes under record s.
: SCALAR= ( ^walk ^entry -- bool )
   {: w:^ r:^ :}
   w WALK-A {: ca:^ :}
   w WALK-B CURSOR-SRC @ r ENTRY-START @ +  r ENTRY-LEN @ >str {: raw:str :}
   ca CURSOR-KIND @ NUMERIC? if w raw STR:DATA r SAME-NUMBER? exit then
   ca CURSOR-KIND @ T-STR <> if true exit then
   ca w WALK-BUF @ DECODED$ {: s:str :}
   w WALK-S raw INIT-STATE
   w WALK-S NEXT-INNER drop
   w WALK-S s MATCH-INNER ;


: ENTER ( ^walk -- n )
   {: w:^ :}
   w WALK-DUE @ {: r:n :}
   w r ENTRY {: ent:^ :}
   w WALK-A CURSOR-KIND @ {: kind:n :}
   kind ent ENTRY-KIND @ SAME-KIND? 0= if W-DIFFERENT exit then
   kind OPENER? if w kind r OPEN-FRAME exit then
   w ent SCALAR= if W-ON else W-DIFFERENT then ;


: ALL-MATCHED? ( ^walk ^frame -- bool )
   {: w:^ f:^ :}
   f FRAME-COUNT @  w  f FRAME-ENTRY @  ENTRY ENTRY-COUNT @  = ;

: CLOSE-ON ( ^walk ^frame -- n )
   {: w:^ f:^ :}
   w f ALL-MATCHED? 0= if W-DIFFERENT exit then
   w CLOSE-FRAME W-ON ;


: NEXT-ELEMENT ( ^walk -- n )
   {: w:^ :}
   w TOP {: f:^ :}
   w A-NEXT T-ARR-END = if w f CLOSE-ON exit then
   w f ALL-MATCHED? if W-DIFFERENT exit then
   f FRAME-DUE @ {: r:n :}
   r w WALK-DUE !
   w r ENTRY ENTRY-NEXT @ f FRAME-DUE !
   1 f FRAME-COUNT +!
   W-VALUE ;


\ A key whose member has matched already is a repeat in a.
: NEXT-MEMBER ( ^walk -- n )
   {: w:^ :}
   w TOP {: f:^ :}
   w A-NEXT T-KEY <> if w f CLOSE-ON exit then
   w WALK-A w WALK-BUF @ DECODED$ {: key:str :}
   w  f FRAME-ENTRY @  key FIND-MEMBER {: q:n :}
   q 0< if W-DIFFERENT exit then
   w q ENTRY {: ent:^ :}
   ent ENTRY-MATCHED @ if W-DIFFERENT exit then
   true ent ENTRY-MATCHED !
   1 f FRAME-COUNT +!
   q w WALK-DUE !
   w A-NEXT drop
   W-VALUE ;


: READ-ON ( ^walk -- n )
   {: w:^ :}
   w WALK-DEPTH @ 0= if W-SAME exit then
   w TOP FRAME-KIND @ T-ARR = if w NEXT-ELEMENT exit then
   w NEXT-MEMBER ;


\ Whether a's value equals b's top entry, one state at a time: the frames live
\ in the scratch, so no nesting reaches the return stack.
: VALUE-EQ? ( ^walk -- bool )
   {: w:^ :}
   w A-NEXT drop
   W-VALUE begin dup W-SAME < while
      W-VALUE = if w ENTER else w READ-ON then
   repeat
   W-SAME = ;


\ The answer stands only once record a has read a to its end.
: EQUAL-SLOT ( bool ^walk str str -- bool ^walk str str )
   {: w:^ a:str b:str :}
   drop
   w b STR:LEN WALK-INIT
   w b INDEX
   w LAY-LISTS
   w LIST-MEMBERS
   w SORT-MEMBERS
   w WALK-A a INIT-STATE
   w VALUE-EQ?
   begin w A-NEXT T-END = until
   w a b ;


\ VALUE= in walk w; a throw or a halt leaves no reader stack or vector behind.
: EQUAL-IN ( str str ^walk -- bool )
   {: a:str b:str w:^ :}
   false w a b [: EQUAL-SLOT ;] [: w WALK-FREE ;] finally
   {: same pw pa pb :}  same ;


: EQUAL-RUN ( str str -- bool )
   {: a:str b:str :}
   a b [type] walk [: EQUAL-IN ;] MEM:WITH-RECORD ;

public

\ False when either side repeats a key. Both texts are read whole: a malformed one throws whatever
\ the answer, as does an exponent past a cell. Time is at most n log n in the two texts' sizes.
: VALUE= ( str str -- bool )
   {: a:str b:str :}
   a REQUIRE-SOURCE
   b REQUIRE-SOURCE
   a b EQUAL-RUN ;

\ Some -1, 0 or 1 as lexeme a's value is below, equal to or above b's; a and
\ b must be number lexemes the reader admits.
: NUMBER-COMPARE ( str str -- option<n> )
   {: a:str b:str :}
   0 a b [: ORDER-SLOT ;] catch {: order pa pb code:n :}
   code 0= if order OPTION:SOME exit then
   code E-JSON-READ-NUMBER = if OPTION:NONE exit then
   code throw ;

;package
