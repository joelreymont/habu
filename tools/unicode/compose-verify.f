\ compose-verify.f - exhaustive verifier for the Unicode composition tables.
\ UnicodeData.txt and CompositionExclusions.txt are read again, here, by this
\ file's own field splitter and hex parser. The class table must give every
\ scalar its field 3, and every value beside the scalars none. Each field 5 of
\ two scalars and no tag whose scalar is not listed, has class 0 and whose
\ first scalar has class 0 must be a pair entry composing to that scalar, and
\ the pair entries must number exactly those. Both tables must be sorted, and
\ the generator must render compose-data.f byte for byte.

require src/lib/prelude.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/unicode/table.f
require src/lib/unicode/compose-data.f
require tools/unicode/class-generate.f
require tools/unicode/compose-generate.f

package UNICODE-COMPOSE-VERIFY

private

-7804 s" the Unicode source data is malformed or disagrees with the composition tables" ERROR:FAULT E-MISMATCH

$10FFFF constant SCALAR-MAX
$110000 constant SCALAR-COUNT
4096 constant PAIR-CAPACITY
10 constant LINE-FEED
32 constant SPACE
35 constant HASH
59 constant SEMICOLON
60 constant LESS-THAN

\ Each scalar's field 3, and whether CompositionExclusions.txt lists it.
DYNAMIC-BUFFER CLASS-TRUTH n
DYNAMIC-BUFFER LISTED n
PAIR-CAPACITY TYPED-BUFFER PAIR-CP n
PAIR-CAPACITY TYPED-BUFFER PAIR-FIRST n
PAIR-CAPACITY TYPED-BUFFER PAIR-SECOND n
variable PAIR-N
variable PREVIOUS

: UNICODE-PATH$ ( -- str )
   s" data/unicode/16.0.0/UnicodeData.txt" ;

: EXCLUSIONS-PATH$ ( -- str )
   s" data/unicode/16.0.0/CompositionExclusions.txt" ;

: DATA-PATH$ ( -- str )
   s" src/lib/unicode/compose-data.f" ;

: EXPECTED-UNICODE-DIGEST$ ( -- str )
   s" ff58e5823bd095166564a006e47d111130813dcf8bf234ef79fa51a870edb48f" ;

: EXPECTED-EXCLUSIONS-DIGEST$ ( -- str )
   s" 89e83cf9cc8bef6c1f8bf77e42cf6f0341dfa42e66261f4dbe9b492e7a23c8ee" ;

: MISMATCH ( -- )
   E-MISMATCH throw ;

: READ-INPUT ( str -- str )
   dup FS:FILE-SIZE 1+ MEM-ALLOC-64K-SPAN {: path:str buf:str :}
   path buf STR:DATA buf STR:LEN FS:READ-ALL {: got:n :}
   buf STR:DATA got >str ;

\ A UnicodeData.txt row holds fifteen fields.
14 constant SEPARATORS

: DIGIT ( n n -- n bool ) {: c:n base:n :}
   c 48 >= c 57 <= and if c 48 - true exit then
   base 16 <> if 0 false exit then
   c 65 >= c 70 <= and if c 55 - true exit then
   c 97 >= c 102 <= and if c 87 - true exit then
   0 false ;

: FOLD-DIGITS ( str n n n -- n ) {: s:str base:n pos:n acc:n :}
   pos s STR:LEN >= if acc exit then
   s STR:DATA pos + c@ base DIGIT 0= if drop MISMATCH then {: digit:n :}
   s base pos 1+ acc base * digit + recurse ;

: PARSE-HEX ( str -- n ) {: s:str :}
   s STR:LEN 0= s STR:LEN 6 > or if MISMATCH then
   s 16 0 0 FOLD-DIGITS ;

: PARSE-DECIMAL ( str -- n ) {: s:str :}
   s STR:LEN 0= s STR:LEN 3 > or if MISMATCH then
   s 10 0 0 FOLD-DIGITS ;

: NEXT-FIELD ( str n -- str n ) {: s:str start:n :}
   s SEMICOLON start STR:SPLIT-NEXT {: f:str next:n valid:bool :}
   valid 0= next s STR:LEN > or if MISMATCH then
   f next ;

\ The field after `count` separators of a row, trimmed.
: FIELD ( str n -- str ) {: s:str count:n :}
   0 count 0 ?do s swap NEXT-FIELD nip loop {: start:n :}
   s start NEXT-FIELD drop STR:TRIM ;

\ The index of the first byte c in a text, or its length.
: BYTE-INDEX ( str n -- n ) {: s:str c:n :}
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ c = if exit then
      1+
   repeat ;

\ Each line of a text, in order.
: LINES ( str [ str -- ] -- ) {: s:str q :}
   0 begin dup s STR:LEN <= while
      {: start:n :}
      s LINE-FEED start STR:SPLIT-NEXT {: line:str next:n valid:bool :}
      valid 0= if MISMATCH then
      line q execute
      next
   repeat drop ;

\ Keeps a field 5 of exactly two scalars and no tag.
: PAIR+ ( n str -- ) {: cp:n field:str :}
   field STR:DATA c@ LESS-THAN = if exit then
   field SPACE BYTE-INDEX {: gap:n :}
   gap field STR:LEN = if exit then
   field STR:DATA gap + 1+ field STR:LEN gap - 1- >str {: rest:str :}
   rest SPACE BYTE-INDEX rest STR:LEN <> if MISMATCH then
   PAIR-N @ PAIR-CAPACITY >= if MISMATCH then
   cp PAIR-N @ PAIR-CP !
   field STR:DATA gap >str PARSE-HEX PAIR-N @ PAIR-FIRST !
   rest PARSE-HEX PAIR-N @ PAIR-SECOND !
   1 PAIR-N +! ;

: UNICODE-ROW ( str -- ) {: line:str :}
   line STR:TRIM {: row:str :}
   row STR:LEN 0= if exit then
   row SEMICOLON STR:COUNT-CHAR SEPARATORS <> if MISMATCH then
   row 0 FIELD PARSE-HEX {: cp:n :}
   cp SCALAR-MAX > cp PREVIOUS @ <= or if MISMATCH then
   cp PREVIOUS !
   row 3 FIELD PARSE-DECIMAL cp CLASS-TRUTH !
   row 5 FIELD {: field:str :}
   field STR:LEN 0= if exit then
   cp field PAIR+ ;

: EXCLUSION-ROW ( str -- ) {: line:str :}
   line STR:DATA line HASH BYTE-INDEX >str STR:TRIM {: row:str :}
   row STR:LEN 0= if exit then
   row PARSE-HEX {: cp:n :}
   cp SCALAR-MAX > if MISMATCH then
   1 cp LISTED ! ;

: TABLE-CLASS ( n -- n )
   UNICODE-COMPOSE-DATA:CLASSES 3 UNICODE-TABLE:RANGE-ENTRY
   if 2 cells + @ else drop 0 then ;

\ Ranges ascend and are disjoint, each of one nonzero class.
: CHECK-CLASS-RANGES ( -- )
   UNICODE-COMPOSE-DATA:CLASSES {: ranges:^ count:n :}
   -1 count 0 ?do
      {: prev:n :}
      ranges i 3 * cells + {: range:^ :}
      range @ prev <= if MISMATCH then
      range cell+ @ range @ < if MISMATCH then
      range 2 cells + @ 0= if MISMATCH then
      range cell+ @
   loop
   SCALAR-MAX > if MISMATCH then ;

: CHECK-CLASSES ( -- )
   CHECK-CLASS-RANGES
   0 begin dup SCALAR-MAX <= while
      dup TABLE-CLASS over CLASS-TRUTH @ <> if MISMATCH then
      1+
   repeat drop
   -1 TABLE-CLASS 0<> if MISMATCH then
   SCALAR-COUNT TABLE-CLASS 0<> if MISMATCH then ;

: COMPOSES? ( n -- bool ) {: idx:n :}
   idx PAIR-CP @ {: cp:n :}
   cp LISTED @ 0<> if false exit then
   cp CLASS-TRUTH @ 0<> if false exit then
   idx PAIR-FIRST @ CLASS-TRUTH @ 0= ;

\ Each composing field 5 is a pair entry, and no other pair entry exists.
: CHECK-PAIRS ( -- )
   UNICODE-COMPOSE-DATA:PAIRS {: pairs:^ count:n :}
   -1 count 0 ?do
      pairs i 2 * cells + @ tuck >= if MISMATCH then
   loop drop
   0 PAIR-N @ 0 ?do
      i COMPOSES? if
         i PAIR-FIRST @ i PAIR-SECOND @ UNICODE-COMPOSE-DATA:KEY
         pairs count UNICODE-TABLE:PAIR 0= if MISMATCH then
         i PAIR-CP @ <> if MISMATCH then
         1+
      then
   loop
   count <> if MISMATCH then ;

: CHECK-REGENERATION ( -- )
   UNICODE-COMPOSE-TOOL:RENDER {: generated:str :}
   DATA-PATH$ READ-INPUT generated STR:= 0= if MISMATCH then ;

public

: VERIFY ( -- )
   UNICODE-PATH$ EXPECTED-UNICODE-DIGEST$ UNICODE-CLASS-TOOL:CHECK-FILE-DIGEST
   EXCLUSIONS-PATH$ EXPECTED-EXCLUSIONS-DIGEST$ UNICODE-CLASS-TOOL:CHECK-FILE-DIGEST
   SCALAR-COUNT CLASS-TRUTH-RESERVE
   SCALAR-COUNT LISTED-RESERVE
   0 begin dup SCALAR-MAX <= while
      0 over CLASS-TRUTH ! 0 over LISTED ! 1+
   repeat drop
   0 PAIR-N ! -1 PREVIOUS !
   UNICODE-PATH$ READ-INPUT [: UNICODE-ROW ;] LINES
   EXCLUSIONS-PATH$ READ-INPUT [: EXCLUSION-ROW ;] LINES
   CHECK-CLASSES
   CHECK-PAIRS
   CHECK-REGENERATION ;

;package
