\ json-pointer-test.f - focused tests for JSON:POINTER?, JSON:POINTER-SPAN,
\ JSON:POINTER-STEP and JSON:POINTER-INDEX?.
\ Run: bin/hb --load src/lib/json-pointer-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/json.f
require src/lib/json/pointer.f
require src/lib/json/read.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/fmt.f
require src/lib/property.f

package JSON-POINTER-TEST
private

\ RFC 6901 section 5's document.
: DOC$ ( -- str )
   s\" {\"foo\":[\"bar\",\"baz\"],\"\":0,\"a/b\":1,\"c%d\":2,\"e^f\":3,\"g|h\":4,\"i\\\\j\":5,\"k\\\"l\":6,\" \":7,\"m~n\":8}" ;

\ A slash, then a byte no UTF-8 text holds.
create BAD-UTF8 47 c, 255 c,
: BAD-UTF8$ ( -- str ) BAD-UTF8 2 >str ;

\ The bytes the pointer names in DOC$.
: PLACE$ ( str -- str )
   {: s:str :}
   DOC$ s JSON:POINTER-SPAN TTRUE {: at:n len:n :}
   DOC$ STR:DATA at + len >str ;

: NO-PLACE ( str -- )
   {: s:str :}
   DOC$ s JSON:POINTER-SPAN TFALSE 0 T= 0 T= ;

\ Section 5's pointers and the values it gives for them, but for those the
\ property draws: an index and the ~1 and ~0 escapes.
: TEST-RFC ( -- )
   s" " PLACE$ DOC$ T$=
   s" /foo" PLACE$ s\" [\"bar\",\"baz\"]" T$=
   s" /" PLACE$ s" 0" T$=
   s" /c%d" PLACE$ s" 2" T$=
   s" /e^f" PLACE$ s" 3" T$=
   s" /g|h" PLACE$ s" 4" T$=
   s\" /i\\j" PLACE$ s" 5" T$=
   s\" /k\"l" PLACE$ s" 6" T$=
   s" / " PLACE$ s" 7" T$= ;

\ A token on a scalar names no place.
: TEST-NO-PLACE ( -- )
   s" /foo/0/x" NO-PLACE ;

: TEST-POINTER? ( -- )
   s" a" JSON:POINTER? TFALSE
   s" /~" JSON:POINTER? TFALSE
   s" /~2" JSON:POINTER? TFALSE
   BAD-UTF8$ JSON:POINTER? TFALSE
   s" " JSON:POINTER? TTRUE
   s" /m~0n" JSON:POINTER? TTRUE ;

\ ---- drawn documents and pointers ---------------------------------------------
\ The document is an object of members whose keys are drawn from a ~ / 0 1, each
\ holding an array whose element k is the number 1000 * member + k, so the text
\ a pointer names tells which place it is. Up to 120 elements give indexes of
\ two and three digits. The pointer names a member's key or a drawn one, escaped,
\ then an index, the index after a leading zero, - or nothing.

500 constant PROPERTY-CASES
8 constant MEMBERS-MOST
6 constant KEY-MOST
5 constant ENTRY-CELLS \ key at, key length, element count, array at, array length

TYPED-VARIABLE PROPERTY-RUN PROP:config
TYPED-VARIABLE DOC ^VEC:vector<u8>
TYPED-VARIABLE PTR ^VEC:vector<u8>
TYPED-VARIABLE KEYS ^VEC:vector<u8>     \ the members' keys back to back
TYPED-VARIABLE TARGET ^VEC:vector<u8>   \ the key the pointer names
TYPED-VARIABLE ENTRIES ^VEC:vector<n>   \ ENTRY-CELLS per member
TYPED-VARIABLE WANT ^VEC:vector<u8>     \ the bytes the pointer names

: PUT ( n ^VEC:vector<u8> -- ) swap >U8 swap VEC:PUSH c! ;

: ENTRY@ ( n n -- n ) swap ENTRY-CELLS * + ENTRIES @ swap VEC:AT @ ;

: ENTRY+ ( n -- ) ENTRIES @ VEC:PUSH ! ;

: KEY-BYTE ( -- n )
   5 PROP:RND% {: i:n :}
   i 0= if 97 exit then
   i 1 = if 126 exit then
   i 2 = if 47 exit then
   i 3 = if 48 exit then
   49 ;

\ Draws a key onto out.
: KEY+ ( ^VEC:vector<u8> -- ) {: out:^ :}
   0 begin dup KEY-MOST <  3 PROP:MORE?  and while KEY-BYTE out PUT 1+ repeat drop ;

: MEMBER-KEY$ ( n -- str ) {: m:n :}
   KEYS @ VEC:BYTES STR:DATA m 0 ENTRY@ +  m 1 ENTRY@ >str ;

\ Member m's key in the document, a slash raw or as \/.
: DOC-KEY+ ( n -- ) {: m:n :}
   34 DOC @ PUT
   m MEMBER-KEY$ {: k:str :}
   k STR:LEN 0 ?do
      k STR:DATA i + c@ {: c:n :}
      c 47 =  2 PROP:RND% 0<>  and if 92 DOC @ PUT then
      c DOC @ PUT
   loop
   34 DOC @ PUT ;

: ELEMENTS+ ( n n -- ) {: m:n count:n :}
   91 DOC @ PUT
   count 0 ?do
      i 0 > if 44 DOC @ PUT then
      m 1000 * i + FMT:INT$ DOC @ VEC:APPEND
   loop
   93 DOC @ PUT ;

: MEMBER+ ( n -- ) {: m:n :}
   m 0 > if 44 DOC @ PUT then
   KEYS @ VEC:COUNT ENTRY+
   KEYS @ KEY+
   KEYS @ VEC:COUNT  m 0 ENTRY@ - ENTRY+
   3 PROP:RND% 0= if 121 else 12 then PROP:RND% {: count:n :}
   count ENTRY+
   m DOC-KEY+  58 DOC @ PUT
   DOC @ VEC:COUNT {: at:n :}
   at ENTRY+
   m count ELEMENTS+
   DOC @ VEC:COUNT at - ENTRY+ ;

: DRAW-DOC ( -- n )
   DOC @ 0 VEC:RESIZE  KEYS @ 0 VEC:RESIZE  ENTRIES @ 0 VEC:RESIZE
   123 DOC @ PUT
   0 begin dup MEMBERS-MOST <  4 PROP:MORE?  and while dup MEMBER+ 1+ repeat
   125 DOC @ PUT ;

\ The first member whose key is the target, -1 for none.
: FIRST-MEMBER ( n -- n ) {: members:n :}
   members 0 ?do i MEMBER-KEY$ TARGET @ VEC:BYTES STR:= if i unloop exit then loop
   -1 ;

\ The target's token: ~ as ~0, / as ~1.
: TOKEN+ ( -- )
   TARGET @ VEC:BYTES {: k:str :}
   47 PTR @ PUT
   k STR:LEN 0 ?do
      k STR:DATA i + c@ {: c:n :}
      c 126 = if 126 PTR @ PUT 48 PTR @ PUT else
      c 47 = if 126 PTR @ PUT 49 PTR @ PUT else
      c PTR @ PUT then then
   loop ;

\ Draws the pointer into PTR and the bytes it names into WANT; answers whether
\ it names a place.
: DRAW-POINTER ( n -- bool ) {: members:n :}
   PTR @ 0 VEC:RESIZE  TARGET @ 0 VEC:RESIZE  WANT @ 0 VEC:RESIZE
   members 0 >  2 PROP:RND% 0<>  and if
      members PROP:RND% MEMBER-KEY$ TARGET @ VEC:APPEND
   else
      TARGET @ KEY+
   then
   TOKEN+
   members FIRST-MEMBER {: m:n :}
   m 0< if 120 else m 2 ENTRY@ then {: count:n :}
   4 PROP:RND% {: how:n :}
   count 3 + PROP:RND% {: k:n :}
   how 3 = if
      m 0< if false exit then
      DOC @ VEC:BYTES STR:DATA m 3 ENTRY@ +  m 4 ENTRY@ >str WANT @ VEC:APPEND
      true exit
   then
   47 PTR @ PUT
   how 2 = if 45 PTR @ PUT false exit then
   how 1 = if 48 PTR @ PUT then
   k FMT:INT$ PTR @ VEC:APPEND
   m 0<  how 1 =  or  k count >=  or if false exit then
   m 1000 * k + FMT:INT$ WANT @ VEC:APPEND
   true ;

\ POINTER-SPAN names the drawn place or none.
: POINTER-OK? ( -- bool )
   DRAW-DOC {: members:n :}
   members DRAW-POINTER {: found:bool :}
   PTR @ VEC:BYTES PROP:NOTE  s"  in " PROP:NOTE  DOC @ VEC:BYTES PROP:NOTE
   DOC @ VEC:BYTES  PTR @ VEC:BYTES  JSON:POINTER-SPAN {: at:n len:n hit:bool :}
   hit bool>n  found bool>n  s" found" PROP:AGREE
   found if
      DOC @ VEC:BYTES STR:DATA at + len >str  WANT @ VEC:BYTES  s" span" PROP:AGREE$
   then true ;

: BYTES ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

: TEST-PROPERTY ( -- )
   BYTES DOC !  BYTES PTR !  BYTES KEYS !  BYTES TARGET !  BYTES WANT !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW ENTRIES !
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" POINTER-SPAN names an array's element or a member's value" T-LABEL
   PROPERTY-RUN [: POINTER-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR
   DOC @ VEC:DELETE  PTR @ VEC:DELETE  KEYS @ VEC:DELETE  TARGET @ VEC:DELETE
   WANT @ VEC:DELETE  ENTRIES @ VEC:DELETE ;

\ The text is read whole, so a malformed one throws though the place is found.
: TEST-THROWS ( -- )
   [: DOC$ s" /~2" JSON:POINTER-SPAN drop 2drop ;] E-JSON-POINTER TTHROWSQ
   [: s\" {\"a\":1," s" /a" JSON:POINTER-SPAN drop 2drop ;]
   E-JSON-READ-EOF TTHROWSQ ;

\ A walk takes each token in turn, decoded, and ends on the empty pointer.
: TEST-STEP ( -- )
   BYTES {: out:^ :}
   s" " out JSON:POINTER-STEP TFALSE s" " T$= s" " T$=
   s" /a/b" out JSON:POINTER-STEP TTRUE {: rest:str :} s" a" T$=
   rest s" /b" T$=
   rest out JSON:POINTER-STEP TTRUE {: last:str :} s" b" T$=
   last out JSON:POINTER-STEP TFALSE s" " T$= s" " T$=
   s" /" out JSON:POINTER-STEP TTRUE s" " T$= s" " T$=
   s" /~01/x" out JSON:POINTER-STEP TTRUE s" /x" T$= s" ~1" T$=
   out VEC:DELETE ;

: STEP-ONCE ( str -- )
   {: s:str :} BYTES {: out:^ :}
   [: s out JSON:POINTER-STEP drop 2drop ;] [: out VEC:DELETE ;] finally ;

\ A missing leading slash and a bad escape in a later token throw.
: TEST-STEP-THROWS ( -- )
   [: s" a/b" STEP-ONCE ;] E-JSON-POINTER TTHROWSQ
   [: s" /a/~2" STEP-ONCE ;] E-JSON-POINTER TTHROWSQ ;

: TEST-INDEX ( -- )
   s" 12" 13 JSON:POINTER-INDEX? TTRUE 12 T=
   s" 0" 1 JSON:POINTER-INDEX? TTRUE 0 T=
   s" 13" 13 JSON:POINTER-INDEX? TFALSE 0 T=
   s" 99999999999999999999999" 13 JSON:POINTER-INDEX? TFALSE 0 T=
   s" 01" 13 JSON:POINTER-INDEX? TFALSE 0 T=
   s" -" 13 JSON:POINTER-INDEX? TFALSE 0 T= ;

public

: RUN ( -- )
   TEST-RFC
   TEST-NO-PLACE
   TEST-PROPERTY
   TEST-POINTER?
   TEST-THROWS
   TEST-STEP
   TEST-STEP-THROWS
   TEST-INDEX ;

;package

T-RESET
JSON-POINTER-TEST:RUN
T-REPORT
s" json-pointer-test: ok" type cr
