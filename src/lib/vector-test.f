\ vector-test.f - focused tests for the typed vector<t>: its elements, its
\ growth through its allocator, the frees DELETE and a rejected NEW make, and
\ drawn operations checked against a byte model.
\ Run: bin/hb --load src/lib/vector-test.f

require src/lib/error.f
require src/lib/test/assert.f
require src/lib/allocator.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/arena.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/property.f

: VECT-CHECK-REJECTS ( str -- )
   CHECK-QUIET-CANDIDATE! 0 T= ;

DEFLINEAR vect-lin

package VECT-TYPED

STRUCTURE turn DERIVE addr FIELD id n FIELD step n ;STRUCTURE
STRUCTURE place<q> DERIVE addr FIELD x n FIELD y n ;STRUCTURE

: CELLS-N ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" VEC:NEW makes zeroed elements of n that keep what is written" T-LABEL
   al 3 [type] n VEC:NEW {: v:^ :}
   v VEC:COUNT 3 T=
   v 0 VEC:AT @ 0 T=  v 2 VEC:AT @ 0 T=
   5 v 0 VEC:AT !  6 v 2 VEC:AT !
   v 0 VEC:AT @ 5 T=  v 1 VEC:AT @ 0 T=  v 2 VEC:AT @ 6 T=
   v VEC:DELETE ;

: CELLS-R ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" and so of r" T-LABEL
   al 2 [type] r VEC:NEW {: v:^ :}
   2.5 v 1 VEC:AT !
   v 0 VEC:AT @ 0.0 f= TTRUE  v 1 VEC:AT @ 2.5 f= TTRUE ;

: RECORDS ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" and so of a record" T-LABEL
   al 4 [type] turn VEC:NEW {: v:^ :}
   7 v 3 VEC:AT TURN-ID !  8 v 3 VEC:AT TURN-STEP !
   v 3 VEC:AT TURN-ID @ 7 T=  v 3 VEC:AT TURN-STEP @ 8 T=
   v 2 VEC:AT TURN-STEP @ 0 T= ;

: NEW-PLACES ( ALLOC:region<q> -- ^VEC:vector<place<q>> )
   3 [type] place<q> VEC:NEW-IN ;

: PLACES ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" VEC:NEW-IN makes zeroed records that name the region" T-LABEL
   al ALLOC:>REGION NEW-PLACES {: v:^ :}
   v VEC:COUNT 3 T=
   9 v 2 VEC:AT PLACE-Y !
   v 2 VEC:AT PLACE-Y @ 9 T=  v 2 VEC:AT PLACE-X @ 0 T=  v 1 VEC:AT PLACE-Y @ 0 T=
   v VEC:DELETE ;

: EMPTY ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" a vector of no elements has COUNT 0" T-LABEL
   al 0 [type] n VEC:NEW {: v:^ :}
   v VEC:COUNT 0 T=
   v VEC:DELETE ;

: NEW-BYTES ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" VEC:NEW-BYTES makes an empty byte vector that takes appended bytes" T-LABEL
   al VEC:NEW-BYTES {: v:^ :}
   v VEC:COUNT 0 T=
   s" abc" v VEC:APPEND
   v VEC:BYTES s" abc" T$=
   v VEC:DELETE ;

: EMPTY-DATA ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" an empty vector takes pushes, after a VEC:TRIM to 0 and from VEC:NEW" T-LABEL
   al 0 [type] n VEC:NEW {: v:^ :}
   7 v VEC:PUSH !  8 v VEC:PUSH !
   v 0 VEC:RESIZE  v 0 VEC:TRIM
   v VEC:COUNT 0 T=  v VEC:CAP 0 T=
   v VEC:SPAN span> nip 0 T=
   9 v VEC:PUSH !
   v VEC:COUNT 1 T=  v 0 VEC:AT @ 9 T=
   v VEC:DELETE
   al 0 [type] u8 VEC:NEW {: b:^ :}
   b VEC:SPAN span> nip 0 T=
   s" xy" b VEC:APPEND
   b VEC:BYTES s" xy" T$=
   b VEC:DELETE ;

: PUSH-TURNS ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" and pushes records whose fields read back through VEC:AT" T-LABEL
   al 0 [type] turn VEC:NEW {: v:^ :}
   v VEC:PUSH {: a:^ :}  7 a TURN-ID !  8 a TURN-STEP !
   v VEC:PUSH {: b:^ :}  9 b TURN-ID !  10 b TURN-STEP !
   v 0 VEC:AT TURN-ID @ 7 T=  v 0 VEC:AT TURN-STEP @ 8 T=
   v 1 VEC:AT TURN-ID @ 9 T=  v 1 VEC:AT TURN-STEP @ 10 T=
   v VEC:DELETE ;

: SPANS ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" VEC:SPAN covers the elements in place" T-LABEL
   al 0 [type] n VEC:NEW {: e:^ :}
   e VEC:SPAN SPAN:LEN 0 T=
   al 3 [type] n VEC:NEW {: v:^ :}
   9 v 0 VEC:AT !
   v VEC:SPAN {: s :}
   s SPAN:LEN 3 cells T=
   s 0 SPAN:CELL@ 9 T=
   al 2 [type] turn VEC:NEW {: t:^ :}
   t VEC:SPAN SPAN:LEN  [type] turn width>n 2 *  T=
   e VEC:DELETE  v VEC:DELETE  t VEC:DELETE ;

false [if] \ off until dot habu-add-the-checks-a49d054d
: BAD-LENGTHS ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" VEC:APPEND rejects a negative length or one too big" T-LABEL
   al 1 [type] u8 VEC:NEW {: w:^ :}
   [: w 0 VEC:AT -1 >str w VEC:APPEND ;] E-VEC-CAPACITY TTHROWSQ
   [: w 0 VEC:AT $7FFFFFFFFFFFFFF9 >str w VEC:APPEND ;] E-VEC-CAPACITY TTHROWSQ
   w VEC:DELETE ;
[then]

TYPED-VARIABLE NO-VEC ^VEC:vector<n>

: DELETE-NULL ( -- )
   s" VEC:DELETE of NULL-PTR does nothing" T-LABEL
   [: NO-VEC @ VEC:DELETE ;] 0 TTHROWSQ ;

\ An allocator bumping through POOL that records its calls; each resize moves
\ the block and fills the old one with $A5, so a read of it shows.
4096 constant POOL-BYTES
POOL-BYTES BUFFER: POOL
variable TOP
variable ALLOCS
variable RESIZE-CALLS
variable FREES
variable LAST-N
\ The free log is a ring: a case reads only the frees it made, from its own
\ first index, and none makes more than FREED-CAP.
4 constant FREED-CAP
FREED-CAP TYPED-BUFFER FREED n
: FREED-AT ( n -- ^n ) FREED-CAP mod FREED ;
TYPED-VARIABLE AL ALLOC:allocator

: P-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   1 ALLOCS +!  len LAST-N !
   len 2000 >  TOP @ len + POOL-BYTES >  or if E-MEM-SIZE throw then
   st TOP @ +  len 7 + -8 and TOP +! ;

: P-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ block:^ old:n new:n :}
   1 RESIZE-CALLS +!
   st new P-ALLOC {: moved:^ :}
   block moved old new min BYTE-COPY
   $A5 block old SPAN:MAKE SPAN:FILL  moved ;

: P-FREE ( ^u8 ^u8 -- )
   {: st:^ p:^ :}
   p PTR>N st PTR>N - FREES @ FREED-AT !  1 FREES +! ;

: DELETE-SOME ( -- )
   FREES @ {: f0:n :}  TOP @ {: h:n :}  ALLOCS @ {: a0:n :}
   AL 3 [type] n VEC:NEW {: v:^ :}
   ALLOCS @ a0 - 1 T=
   LAST-N @  [type] VEC:vector<n> width>n 3 cells +  >= TTRUE
   v VEC:DELETE  FREES @ f0 - 1 T=  f0 FREED-AT @ h T= ;

\ POOL puts the first growth's block right after the bare header NEW made.
: DELETE-GROWN ( -- )
   FREES @ {: f0:n :}  TOP @ {: h:n :}
   AL 0 [type] n VEC:NEW {: v:^ :}
   v VEC:PUSH drop
   v 0 VEC:AT BYTE-VIEW PTR>N  POOL PTR>N  - {: d:n :}
   v VEC:DELETE  FREES @ f0 - 2 T=
   f0 FREED-AT @ d T=  f0 1 + FREED-AT @ h T= ;

: DELETE-NONE ( -- )
   FREES @ {: f0:n :}  TOP @ {: h:n :}  ALLOCS @ {: a0:n :}
   AL 0 [type] n VEC:NEW {: v:^ :}
   ALLOCS @ a0 - 1 T=
   v VEC:DELETE  FREES @ f0 - 1 T=  f0 FREED-AT @ h T= ;

: DELETES ( -- )
   s" VEC:DELETE frees the header's block, and first the elements' block once growth moved them" T-LABEL
   DELETE-SOME  DELETE-NONE  DELETE-GROWN ;

: REJECTED ( -- )
   s" a rejected request leaves nothing to free" T-LABEL
   FREES @ {: f0:n :}  ALLOCS @ {: a0:n :}
   [: AL 1000 [type] n VEC:NEW drop ;] E-MEM-SIZE TTHROWSQ
   ALLOCS @ a0 - 1 T=  FREES @ f0 - 0 T= ;

: REJECTED-GROWTH ( -- )
   s" a growth the allocator rejects leaves the vector as it was" T-LABEL
   AL 3 [type] n VEC:NEW {: v:^ :}
   1 v 0 VEC:AT !  2 v 1 VEC:AT !  3 v 2 VEC:AT !
   [: v 1000 VEC:ENSURE ;] E-MEM-SIZE TTHROWSQ
   v VEC:COUNT 3 T=
   3 0 ?do v i VEC:AT @ i 1 + T= loop
   v VEC:DELETE ;

false [if] \ off until dot habu-add-the-checks-a49d054d
\ The ceiling is $7FFFFFFFFFFFFFF8 bytes. A count within it reaches POOL, which
\ rejects it as E-MEM-SIZE; one past it never does.
: EDGE ( ^VEC:vector<t> n -- )
   {: v:^ k:n :}
   [: v k VEC:RESERVE ;] E-MEM-SIZE TTHROWSQ
   [: v k 1 + VEC:RESERVE ;] E-VEC-CAPACITY TTHROWSQ ;

: CEILING ( -- )
   s" VEC:RESERVE rejects a count exactly past the ceiling, for widths 1, 8 and 16" T-LABEL
   [type] turn width>n 16 T=
   AL 0 [type] u8 VEC:NEW {: b:^ :}
   AL 0 [type] n VEC:NEW {: c:^ :}
   AL 0 [type] turn VEC:NEW {: t:^ :}
   b $7FFFFFFFFFFFFFF8 EDGE
   c $0FFFFFFFFFFFFFFF EDGE
   t $07FFFFFFFFFFFFFF EDGE
   t VEC:DELETE  c VEC:DELETE  b VEC:DELETE ;
[then]

\ Last on POOL: growth that does not double fills it.
: AMORTIZED ( -- )
   s" sixty-four pushes double the room in at most eight resize calls" T-LABEL
   RESIZE-CALLS @ {: r0:n :}
   AL 0 [type] n VEC:NEW {: v:^ :}
   [: 64 0 ?do v VEC:PUSH drop loop ;] 0 TTHROWSQ
   RESIZE-CALLS @ r0 - 8 <= TTRUE
   v VEC:DELETE ;

\ ---- drawn operations against a byte model ------------------------------------
\ A case makes a vector through MOVER and runs drawn operations on it and on
\ MODEL, the bytes it should hold. After each, COUNT and every element read
\ through AT match MODEL, and an operation that asks for no more than the room
\ moves nothing. MOVER moves the block on every resize and fills the old one
\ with $A5, so a read of moved bytes shows.

1000 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config

64 constant MOST
24 constant OPS-MOST
MOST CELL * constant MODEL-BYTES
MODEL-BYTES BUFFER: MODEL
variable MODEL-LEN

\ NEW makes one block and an operation at most one, of under twice MOST
\ elements.
OPS-MOST 1 +  MODEL-BYTES 2 * CELL +  * constant MOVER-BYTES
MOVER-BYTES BUFFER: MOVER-POOL
variable MOVER-TOP
TYPED-VARIABLE MOVER ALLOC:allocator

32 constant OUTSIDE-BYTES
OUTSIDE-BYTES BUFFER: OUTSIDE

variable BEFORE-BASE
variable BEFORE-CAP

: WIPE ( ^u8 n -- )
   {: p:^ len:n :}
   0 p len SPAN:MAKE SPAN:FILL ;

: M-ALLOC ( ^u8 n -- ^u8 )
   {: st:^ len:n :}
   MOVER-TOP @ len + MOVER-BYTES > if E-MEM-SIZE throw then
   st MOVER-TOP @ + {: p:^ :}
   p len WIPE  len 7 + -8 and MOVER-TOP +!  p ;

: M-RESIZE ( ^u8 ^u8 n n -- ^u8 )
   {: st:^ block:^ old:n new:n :}
   st new M-ALLOC {: moved:^ :}
   block moved old new min BYTE-COPY
   $A5 block old SPAN:MAKE SPAN:FILL  moved ;

: M-FREE ( ^u8 ^u8 -- ) drop drop ;

: MODEL-AT ( n -- ^u8 ) MODEL + ;

\ MODEL holds n bytes; added ones are zero.
: MODEL-RESIZE ( n -- )
   {: len:n :}
   len MODEL-LEN @ > if MODEL-LEN @ MODEL-AT  len MODEL-LEN @ -  WIPE then
   len MODEL-LEN ! ;

\ Notes "label a b; ".
: NOTE-2 ( str n n -- )
   {: label:str a:n b:n :}
   label PROP:NOTE  a FMT:INT$ PROP:NOTE  s"  " b PROP:NOTE-N ;

: DATA-AT ( ^VEC:vector<t> -- n ) 0 VEC:AT BYTE-VIEW PTR>N ;

: MARK ( ^VEC:vector<t> -- )
   {: v:^ :}
   v DATA-AT BEFORE-BASE !  v VEC:CAP BEFORE-CAP ! ;

\ Room for n elements was held, so the block neither grew nor moved.
: STAYED? ( ^VEC:vector<t> n -- bool )
   {: v:^ k:n :}
   k BEFORE-CAP @ > if true exit then
   v DATA-AT BEFORE-BASE @ =  v VEC:CAP BEFORE-CAP @ =  and ;

\ Element i's w bytes are MODEL's at i * w.
: ELEM-SAME? ( ^VEC:vector<t> n n -- bool )
   {: v:^ w:n i:n :}
   v i VEC:AT BYTE-VIEW w >str  i w * MODEL-AT w >str  STR:= ;

: SAME? ( ^VEC:vector<t> n -- bool )
   {: v:^ w:n :}
   v VEC:COUNT w *  MODEL-LEN @ <> if false exit then
   v VEC:CAP v VEC:COUNT < if false exit then
   true v VEC:COUNT 0 ?do v w i ELEM-SAME? and loop ;

\ The bounds of octave o around room r: within it, past it to twice it, then
\ to four times it.
: BAND ( n n -- n n )
   {: r:n o:n :}
   o 0= if 0 r exit then
   o 1 = if r 1+  r 2 * 1+ exit then
   r 2 * 2 +  r 4 * 3 + ;

: DRAWN-COUNT ( ^VEC:vector<t> -- u32 )
   VEC:CAP 3 PROP:RND% BAND {: lo:n hi:n :}
   hi lo - 1+ PROP:RND% lo +  MOST min >U32 ;

: OP-SET ( ^VEC:vector<t> n -- bool )
   {: v:^ w:n :}
   v VEC:COUNT 0= if true exit then
   v VEC:COUNT PROP:RND% w * w PROP:RND% + {: at:n :}
   255 PROP:RND% 1+ >U8 {: x:u8 :}
   s" SET " at x NOTE-2
   x  v 0 VEC:AT BYTE-VIEW at +  c!
   x  at MODEL-AT  c!
   true ;

: OP-PUSH ( ^VEC:vector<t> n -- bool )
   {: v:^ w:n :}
   v VEC:COUNT {: old:n :}
   old MOST = if true exit then
   s" PUSH; " PROP:NOTE
   v VEC:PUSH BYTE-VIEW {: a:^ :}
   old 1+ w * MODEL-RESIZE
   a  v old VEC:AT BYTE-VIEW =  v old 1+ STAYED?  and ;

: OP-RESIZE ( ^VEC:vector<t> n -- bool )
   {: v:^ w:n :}
   v DRAWN-COUNT {: k:u32 :}
   s" RESIZE " k PROP:NOTE-N
   v k VEC:RESIZE  k w * MODEL-RESIZE
   v k STAYED? ;

: OP-ENSURE ( ^VEC:vector<t> n -- bool )
   {: v:^ w:n :}
   v DRAWN-COUNT {: k:u32 :}
   s" ENSURE " k PROP:NOTE-N
   v k VEC:ENSURE  k w *  MODEL-LEN @ max MODEL-RESIZE
   v k STAYED? ;

: OP-RESERVE ( ^VEC:vector<t> n -- bool )
   {: v:^ w:n :}
   v DRAWN-COUNT {: k:u32 :}
   s" RESERVE " k PROP:NOTE-N
   v k VEC:RESERVE
   v VEC:CAP k >=  v k STAYED?  and ;

: OP-EXTEND ( ^VEC:vector<t> n -- bool )
   {: v:^ w:n :}
   v VEC:COUNT {: old:n :}
   v DRAWN-COUNT old - 0 max >U32 {: k:u32 :}
   s" EXTEND " k PROP:NOTE-N
   v k VEC:EXTEND span> {: at:^ len:n :}
   old k + w * MODEL-RESIZE
   len k w * =  at BYTE-VIEW v old VEC:AT BYTE-VIEW =  and
   v old k + STAYED?  and ;

: OP-TRIM ( ^VEC:vector<t> n -- bool )
   {: v:^ w:n :}
   v DRAWN-COUNT {: k:u32 :}
   s" TRIM " k PROP:NOTE-N
   v k VEC:TRIM
   v VEC:CAP  k v VEC:COUNT max  = ;

\ An address off bytes into the vector's block, or into OUTSIDE.
: ADDR-IN ( ^VEC:vector<t> n bool -- ^u8 )
   {: v:^ off:n inside:bool :}
   inside if v 0 VEC:AT BYTE-VIEW off + exit then
   OUTSIDE off OUTSIDE-BYTES mod + ;

: NOTE-IN ( str bool n n -- )
   {: label:str inside:bool a:n b:n :}
   label PROP:NOTE
   inside if s" in " else s" out " then a b NOTE-2 ;

\ MAKE-ROOM of an address in the old block, its end included, or outside it.
: OP-MAKE-ROOM ( ^VEC:vector<t> n -- bool )
   {: v:^ w:n :}
   v DRAWN-COUNT {: k:u32 :}
   v VEC:CAP w * {: held:n :}
   held 1+ PROP:RND% {: off:n :}
   2 PROP:RND% 0= {: inside:bool :}
   s" MAKE-ROOM " inside k off NOTE-IN
   v off inside ADDR-IN {: s:^ :}
   v k s VEC:MAKE-ROOM {: got:^ :}
   inside  off held <  and if v off true ADDR-IN else s then
   got =  v VEC:CAP k >=  and  v k STAYED?  and ;

: OP ( ^VEC:vector<t> n n -- bool )
   {: v:^ w:n op:n :}
   op 0= if v w OP-SET exit then
   op 1 = if v w OP-PUSH exit then
   op 2 = if v w OP-RESIZE exit then
   op 3 = if v w OP-ENSURE exit then
   op 4 = if v w OP-RESERVE exit then
   op 5 = if v w OP-EXTEND exit then
   op 6 = if v w OP-TRIM exit then
   v w OP-MAKE-ROOM ;

8 constant OP-KINDS

\ APPEND of a slice of the vector's own bytes or of OUTSIDE.
: OP-APPEND ( ^VEC:vector<u8> -- bool )
   {: v:^ :}
   v VEC:COUNT {: old:n :}
   2 PROP:RND% 0= {: own:bool :}
   own if old else OUTSIDE-BYTES then {: avail:n :}
   avail 1+ PROP:RND% {: off:n :}
   avail off - 1+ PROP:RND%  MOST old - min {: len:n :}
   s" APPEND " own off len NOTE-IN
   v off own ADDR-IN {: s:^ :}
   own if off MODEL-AT else s then  old MODEL-AT  len BYTE-COPY
   s len >str  v VEC:APPEND
   old len + MODEL-LEN !
   v old len + STAYED? ;

: U8-STEP ( ^VEC:vector<u8> -- bool )
   {: v:^ :}
   v MARK
   OP-KINDS 1+ PROP:RND% {: op:n :}
   op OP-KINDS = if v OP-APPEND else v 1 op OP then
   v 1 SAME?  and ;

: N-STEP ( ^VEC:vector<n> -- bool )
   {: v:^ :}
   v MARK
   v CELL OP-KINDS PROP:RND% OP
   v CELL SAME?  and ;

: RUN-OPS ( [ -- bool ] -- bool )
   {: step :}
   0 begin dup OPS-MOST <  8 PROP:MORE?  and while
      step execute 0= if drop false exit then
      1+
   repeat drop true ;

\ A case's vector starts with up to eight zeroed elements and room for them.
: FRESH ( -- u32 )
   0 MOVER-TOP !  0 MODEL-LEN !
   9 PROP:RND% >U32 {: k:u32 :}
   s" NEW " k PROP:NOTE-N
   k ;

: U8-OK? ( -- bool )
   s" u8: " PROP:NOTE  FRESH {: k:u32 :}
   MOVER k [type] u8 VEC:NEW {: v:^ :}
   k MODEL-RESIZE
   v 1 SAME?  v VEC:CAP k =  and  [: v U8-STEP ;] RUN-OPS  and ;

: N-OK? ( -- bool )
   s" n: " PROP:NOTE  FRESH {: k:u32 :}
   MOVER k [type] n VEC:NEW {: v:^ :}
   k CELL * MODEL-RESIZE
   v CELL SAME?  v VEC:CAP k =  and  [: v N-STEP ;] RUN-OPS  and ;

: MODELED ( -- )
   MOVER-POOL [: M-ALLOC ;] [: M-RESIZE ;] [: M-FREE ;] MOVER ALLOC:INIT
   OUTSIDE-BYTES 0 ?do i 1+ >U8 OUTSIDE i + c! loop
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" drawn operations on a vector of u8 match a byte model" T-LABEL
   PROPERTY-RUN [: U8-OK? ;] PROP:CHECK TTRUE
   s" and so on a vector of n" T-LABEL
   PROPERTY-RUN [: N-OK? ;] PROP:CHECK TTRUE ;

public

: RUN ( -- )
   POOL [: P-ALLOC ;] [: P-RESIZE ;] [: P-FREE ;] AL ALLOC:INIT
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR {: al:^ :}
   al CELLS-N  al CELLS-R  al RECORDS  al PLACES  al EMPTY  al NEW-BYTES
   al EMPTY-DATA  al PUSH-TURNS  al SPANS  DELETE-NULL
   DELETES  REJECTED  REJECTED-GROWTH  AMORTIZED
   MODELED
   a ARENA:RELEASE ;

;package

: VECT-RUN ( -- )
   T-RESET
   VECT-TYPED:RUN
   s" VOK-TAT ( ^VEC:vector<n> -- ^n ) 0 VEC:AT" CHECK-QUIET-CANDIDATE! -1 T=
   s" VOK-PUSH ( ^VEC:vector<n> -- ^n ) VEC:PUSH"
   CHECK-QUIET-CANDIDATE! -1 T=
   s" VLIN-AT ( ^VEC:vector<vect-lin> -- ^vect-lin ) 0 VEC:AT" VECT-CHECK-REJECTS
   s" a literal count below 0 or from 2^32 is rejected when the program is compiled" T-LABEL
   s" VNEG-NEW ( ^ALLOC:allocator -- ^VEC:vector<n> ) -1 [type] n VEC:NEW" VECT-CHECK-REJECTS
   s" VEDGE-NEW ( ^ALLOC:allocator -- ^VEC:vector<n> ) $100000000 [type] n VEC:NEW"
   VECT-CHECK-REJECTS
   s" VNEG-ENSURE ( ^VEC:vector<n> -- ) -1 VEC:ENSURE" VECT-CHECK-REJECTS
   s" VNEG-RESIZE ( ^VEC:vector<n> -- ) -1 VEC:RESIZE" VECT-CHECK-REJECTS
   s" VBIG-ENSURE ( ^VEC:vector<n> -- ) $2000000000000001 VEC:ENSURE" VECT-CHECK-REJECTS
   s" VNEG-RESERVE ( ^VEC:vector<n> -- ) -1 VEC:RESERVE" VECT-CHECK-REJECTS
   s" VBIG-RESERVE ( ^VEC:vector<n> -- ) $2000000000000001 VEC:RESERVE" VECT-CHECK-REJECTS
   s" VNEG-TRIM ( ^VEC:vector<n> -- ) -1 VEC:TRIM" VECT-CHECK-REJECTS
   s" VBIG-TRIM ( ^VEC:vector<n> -- ) $2000000000000001 VEC:TRIM" VECT-CHECK-REJECTS
   T-REPORT ;

VECT-RUN

false [if] \ off until dot habu-add-the-checks-a49d054d
: VECT-BOUNDS ( ^ALLOC:allocator -- )
   {: al:^ :}
   s" VEC:AT rejects an index outside 0 to COUNT - 1" T-LABEL
   al 4 [type] n VEC:NEW {: v:^ :}
   [: v 4 VEC:AT drop ;] E-VEC-BOUNDS TTHROWSQ
   [: v -1 VEC:AT drop ;] E-VEC-BOUNDS TTHROWSQ
   v 2 VEC:RESIZE
   [: v 2 VEC:AT drop ;] E-VEC-BOUNDS TTHROWSQ
   v 0 VEC:RESIZE
   [: v 0 VEC:AT drop ;] E-VEC-BOUNDS TTHROWSQ
   v VEC:DELETE ;
[then]
