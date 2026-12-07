\ compose-generate.f - deterministic Unicode composition source generator.
\ UnicodeData.txt field 3 gives each scalar's canonical combining class; each
\ run of scalars sharing a nonzero class is one range entry. A field 5 of two
\ scalars and no tag gives the pair's canonical composition, the entry's
\ scalar, unless that scalar is a full composition exclusion: listed in
\ CompositionExclusions.txt, or its class or its first scalar's is nonzero.
\ A one-scalar mapping never composes. Pairs are sorted by first scalar, then
\ second, and a composite's UTF-8 is never longer than its pair's.

require src/lib/prelude.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/codegen.f
require src/lib/sort.f
require src/lib/utf8-scalar.f
require tools/unicode/class-parse.f
require tools/unicode/class-generate.f

package UNICODE-COMPOSE-TOOL

private

-7810 s" a canonical composite's UTF-8 is longer than its pair's, which UNICODE:NFC cannot compose in place" ERROR:FAULT E-WIDE-COMPOSITE

$110000 constant SCALAR-COUNT
256 constant CLASS-LIMIT
2048 constant RANGE-CAPACITY
4096 constant PAIR-CAPACITY
256 constant EXCLUDED-CAPACITY
21 constant SCALAR-BITS
$1FFFFF constant SCALAR-MASK
10 constant LINE-FEED
32 constant SPACE
35 constant HASH
60 constant LESS-THAN

DYNAMIC-BUFFER CLASS n
PAIR-CAPACITY TYPED-BUFFER PAIR-CP n
PAIR-CAPACITY TYPED-BUFFER PAIR-FIRST n
PAIR-CAPACITY TYPED-BUFFER PAIR-SECOND n
variable PAIR-N
\ Each kept pair as its first scalar times SCALAR-COUNT plus its second,
\ shifted up SCALAR-BITS over its composite, so sorting sorts by pair.
PAIR-CAPACITY TYPED-BUFFER PACKED n
variable PACKED-N
EXCLUDED-CAPACITY TYPED-BUFFER EXCLUDED n
variable EXCLUDED-N
RANGE-CAPACITY TYPED-BUFFER RANGE-LO n
RANGE-CAPACITY TYPED-BUFFER RANGE-HI n
RANGE-CAPACITY TYPED-BUFFER RANGE-CLASS n
variable RANGE-N
variable PREVIOUS
CODEGEN:BUFFER OUTPUT

: UNICODE-PATH$ ( -- str )
   s" data/unicode/16.0.0/UnicodeData.txt" ;

: EXCLUSIONS-PATH$ ( -- str )
   s" data/unicode/16.0.0/CompositionExclusions.txt" ;

: OUTPUT-PATH$ ( -- str )
   s" src/lib/unicode/compose-data.f" ;

: EXPECTED-UNICODE-DIGEST$ ( -- str )
   s" ff58e5823bd095166564a006e47d111130813dcf8bf234ef79fa51a870edb48f" ;

: EXPECTED-EXCLUSIONS-DIGEST$ ( -- str )
   s" 89e83cf9cc8bef6c1f8bf77e42cf6f0341dfa42e66261f4dbe9b492e7a23c8ee" ;

: SYNTAX ( -- )
   UNICODE-CLASS-TOOL:E-SYNTAX throw ;

: FULL ( -- )
   UNICODE-CLASS-TOOL:E-CAPACITY throw ;

\ The whole file, in a buffer the process keeps.
: READ-INPUT ( str -- str )
   dup FS:FILE-SIZE 1+ MEM-ALLOC-64K-SPAN {: path:str buf:str :}
   path buf STR:DATA buf STR:LEN FS:READ-ALL {: got:n :}
   buf STR:DATA got >str ;

\ The trimmed field of a value at an index.
: FIELD ( str n -- str ) {: s:str idx:n :}
   0 idx 0 ?do s swap UNICODE-CLASS-TOOL:NEXT-FIELD nip loop {: start:n :}
   s start UNICODE-CLASS-TOOL:NEXT-FIELD drop STR:TRIM ;

\ The index of the first byte c in a text, or its length.
: BYTE-INDEX ( str n -- n ) {: s:str c:n :}
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ c = if exit then
      1+
   repeat ;

: CLASS-VALUE ( str -- n )
   STR:PARSE-POS MATCH option
      none OF SYNTAX ENDOF
      some OF ENDOF
   ;MATCH
   dup CLASS-LIMIT >= if SYNTAX then ;

\ Keeps a field 5 of two scalars and no tag as a candidate pair.
: PAIR+ ( n str -- ) {: cp:n field:str :}
   field STR:DATA c@ LESS-THAN = if exit then
   field SPACE 0 STR:SPLIT-NEXT {: one:str next:n valid:bool :}
   valid 0= if SYNTAX then
   next field STR:LEN > if exit then
   field SPACE next STR:SPLIT-NEXT {: two:str after:n ok:bool :}
   ok 0= after field STR:LEN <= or if SYNTAX then
   PAIR-N @ PAIR-CAPACITY >= if FULL then
   cp PAIR-N @ PAIR-CP !
   one UNICODE-CLASS-TOOL:PARSE-HEX PAIR-N @ PAIR-FIRST !
   two UNICODE-CLASS-TOOL:PARSE-HEX PAIR-N @ PAIR-SECOND !
   1 PAIR-N +! ;

\ s holds the fields after a row's code: field 3 at index 2, field 5 at 4.
: UNICODE-ROW ( n n str -- ) {: lo:n hi:n s:str :}
   lo hi <> if SYNTAX then
   lo PREVIOUS @ <= lo SCALAR-COUNT >= or if UNICODE-CLASS-TOOL:E-RANGE throw then
   lo PREVIOUS !
   s 2 FIELD CLASS-VALUE lo CLASS !
   s 4 FIELD {: field:str :}
   field STR:LEN 0= if exit then
   lo lo UNICODE-CLASS-TOOL:SCALAR-RANGE
   lo field PAIR+ ;

: EXCLUSION-ROW ( str -- ) {: line:str :}
   line STR:DATA line HASH BYTE-INDEX >str STR:TRIM {: row:str :}
   row STR:LEN 0= if exit then
   EXCLUDED-N @ EXCLUDED-CAPACITY >= if FULL then
   row UNICODE-CLASS-TOOL:PARSE-HEX EXCLUDED-N @ EXCLUDED !
   1 EXCLUDED-N +! ;

: EXCLUSION-ROWS ( str -- ) {: s:str :}
   0 begin dup s STR:LEN <= while
      {: start:n :}
      s LINE-FEED start STR:SPLIT-NEXT {: line:str next:n valid:bool :}
      valid 0= if SYNTAX then
      line EXCLUSION-ROW
      next
   repeat drop ;

: LISTED? ( n -- bool ) {: cp:n :}
   EXCLUDED-N @ 0 ?do i EXCLUDED @ cp = if true unloop exit then loop
   false ;

: COMPOSES? ( n -- bool ) {: idx:n :}
   idx PAIR-CP @ {: cp:n :}
   cp LISTED? if false exit then
   cp CLASS @ 0<> if false exit then
   idx PAIR-FIRST @ CLASS @ 0= ;

: KEEP-PAIR ( n -- ) {: idx:n :}
   idx PAIR-CP @ {: cp:n :}
   idx PAIR-FIRST @ {: first:n :}
   idx PAIR-SECOND @ {: second:n :}
   cp UTF8:SCALAR-WIDTH
   first UTF8:SCALAR-WIDTH second UTF8:SCALAR-WIDTH + >
   if E-WIDE-COMPOSITE throw then
   first SCALAR-COUNT * second + SCALAR-BITS lshift cp or
   PACKED-N @ PACKED !
   1 PACKED-N +! ;

: KEEP-PAIRS ( -- )
   0 PACKED-N !
   PAIR-N @ 0 ?do i COMPOSES? if i KEEP-PAIR then loop
   0 PACKED PACKED-N @ [: < ;] SORT:SORT! ;

\ The runs of one nonzero class, in scalar order.
: CLASS-RANGES ( -- )
   0 RANGE-N !
   0 begin dup SCALAR-COUNT < while
      {: lo:n :}
      lo CLASS @ {: class:n :}
      lo 1+ begin dup SCALAR-COUNT < if dup CLASS @ class = else false then while
         1+
      repeat {: next:n :}
      class 0<> if
         RANGE-N @ RANGE-CAPACITY >= if FULL then
         lo RANGE-N @ RANGE-LO !
         next 1- RANGE-N @ RANGE-HI !
         class RANGE-N @ RANGE-CLASS !
         1 RANGE-N +!
      then
      next
   repeat drop ;

: LOAD-PINNED ( -- )
   UNICODE-PATH$ EXPECTED-UNICODE-DIGEST$ UNICODE-CLASS-TOOL:CHECK-FILE-DIGEST
   EXCLUSIONS-PATH$ EXPECTED-EXCLUSIONS-DIGEST$ UNICODE-CLASS-TOOL:CHECK-FILE-DIGEST
   SCALAR-COUNT CLASS-RESERVE
   0 begin dup SCALAR-COUNT < while 0 over CLASS ! 1+ repeat drop
   0 PAIR-N ! 0 EXCLUDED-N ! -1 PREVIOUS !
   UNICODE-PATH$ READ-INPUT
   [: UNICODE-ROW ;] UNICODE-CLASS-TOOL:RANGE-ROWS
   EXCLUSIONS-PATH$ READ-INPUT EXCLUSION-ROWS
   KEEP-PAIRS
   CLASS-RANGES ;

: OUT$ ( str -- )
   OUTPUT CODEGEN:APPEND-STRING ;

: OUT-N ( n -- )
   OUTPUT CODEGEN:APPEND-DECIMAL ;

: OUT-LINE ( str -- )
   OUT$
   LINE-FEED OUTPUT CODEGEN:APPEND-BYTE ;

: OUT-PREAMBLE ( -- )
   s" \ compose-data.f - generated Unicode 16.0.0 canonical combining classes and" OUT-LINE
   s" \ canonical compositions, from UnicodeData.txt and CompositionExclusions.txt." OUT-LINE
   s" \ Generated by tools/unicode/compose-generate.f; do not edit." OUT-LINE
   s" \ Each class entry holds the first and last scalar of a run sharing a nonzero" OUT-LINE
   s" \ canonical combining class, then the class. Each pair entry holds the KEY of" OUT-LINE
   s" \ the scalars a canonical composition takes, then the scalar it makes. Entries" OUT-LINE
   s" \ are sorted by their first cell." OUT-LINE
   s" " OUT-LINE
   s" require src/lib/prelude.f" OUT-LINE
   s" " OUT-LINE
   s" package UNICODE-COMPOSE-DATA" OUT-LINE
   s" " OUT-LINE
   s" public" OUT-LINE
   s" " OUT-LINE
   s" \ A pair's first scalar, then its second, as one sortable number." OUT-LINE
   s" : KEY ( n n -- n )" OUT-LINE
   s"    swap $110000 * + ;" OUT-LINE
   s" " OUT-LINE
   s" private" OUT-LINE
   s" " OUT-LINE
   s" : C, ( ^n n n n -- ^n )" OUT-LINE
   s"    {: at:^ lo:n hi:n class:n :}" OUT-LINE
   s"    lo at !  hi at cell+ !  class at 2 cells + !" OUT-LINE
   s"    at 3 cells + ;" OUT-LINE
   s" " OUT-LINE
   s" : P, ( ^n n n n -- ^n )" OUT-LINE
   s"    {: at:^ first:n second:n cp:n :}" OUT-LINE
   s"    first second KEY at !  cp at cell+ !" OUT-LINE
   s"    at 2 cells + ;" OUT-LINE
   s" " OUT-LINE ;

: OUT-CLASSES ( -- )
   RANGE-N @ OUT-N s"  constant CLASS-TABLE-COUNT" OUT-LINE
   RANGE-N @ 3 * OUT-N s"  TYPED-BUFFER CLASS-TABLE n" OUT-LINE
   s" 0 CLASS-TABLE" OUT-LINE
   RANGE-N @ 0 ?do
      s"    " OUT$ i RANGE-LO @ OUT-N
      s"  " OUT$ i RANGE-HI @ OUT-N
      s"  " OUT$ i RANGE-CLASS @ OUT-N s"  C," OUT-LINE
   loop
   s" drop" OUT-LINE
   s" " OUT-LINE ;

: OUT-PAIRS ( -- )
   PACKED-N @ OUT-N s"  constant PAIR-TABLE-COUNT" OUT-LINE
   PACKED-N @ 2 * OUT-N s"  TYPED-BUFFER PAIR-TABLE n" OUT-LINE
   s" 0 PAIR-TABLE" OUT-LINE
   PACKED-N @ 0 ?do
      i PACKED @ {: packed:n :}
      packed SCALAR-BITS rshift {: key:n :}
      s"    " OUT$ key SCALAR-COUNT / OUT-N
      s"  " OUT$ key SCALAR-COUNT mod OUT-N
      s"  " OUT$ packed SCALAR-MASK and OUT-N s"  P," OUT-LINE
   loop
   s" drop" OUT-LINE
   s" " OUT-LINE ;

: OUT-ACCESSORS ( -- )
   s" public" OUT-LINE
   s" " OUT-LINE
   s" : CLASSES ( -- ^n n )" OUT-LINE
   s"    0 CLASS-TABLE CLASS-TABLE-COUNT ;" OUT-LINE
   s" " OUT-LINE
   s" : PAIRS ( -- ^n n )" OUT-LINE
   s"    0 PAIR-TABLE PAIR-TABLE-COUNT ;" OUT-LINE
   s" " OUT-LINE
   s" ;package" OUT-LINE ;

public

\ The source text of compose-data.f, from the pinned UnicodeData.txt and
\ CompositionExclusions.txt.
: RENDER ( -- str )
   LOAD-PINNED
   OUTPUT CODEGEN:RESET
   OUT-PREAMBLE
   OUT-CLASSES
   OUT-PAIRS
   OUT-ACCESSORS
   OUTPUT CODEGEN:CONTENTS ;

: WRITE-PINNED ( -- )
   OUTPUT-PATH$ RENDER FS:ATOMIC-WRITE-FILE ;

;package
