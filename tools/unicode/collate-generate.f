\ collate-generate.f - deterministic generator of the CLDR root collation
\ table, src/lib/unicode/collate-data.f. Each allkeys_CLDR.txt row of one
\ scalar gives a single entry, each of two or three a contraction entry; their
\ collation elements go to one pool in row order. The implicit-weight ranges
\ are those of UTS #10 section 10.1.3: Unified_Ideograph ranges from
\ PropList.txt, and runs of the scalars UnicodeData.txt assigns in the
\ Tangut, Tangut Components, Tangut Supplement, Khitan Small Script and Nushu
\ blocks.

require src/lib/prelude.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/codegen.f
require src/lib/sort.f
require tools/unicode/class-parse.f
require tools/unicode/class-generate.f

package UNICODE-COLLATE-GENERATE

private

49152 constant SINGLE-CAPACITY
2048 constant CONTRACTION-CAPACITY
131072 constant ELEMENT-CAPACITY
256 constant IMPLICIT-CAPACITY
3 constant CONTRACTION-MAX
\ An element packs primary * 2^16 + secondary * 2^5 + tertiary.
16 constant PRIMARY-SHIFT
5 constant SECONDARY-SHIFT
$10000 constant PRIMARY-LIMIT
$800 constant SECONDARY-LIMIT
$20 constant TERTIARY-LIMIT
\ An entry's value packs element offset * 2^9 + CONTRACTS-BIT when a
\ contraction starts with the scalar + element count.
9 constant OFFSET-SHIFT
$100 constant CONTRACTS-BIT
256 constant COUNT-LIMIT
\ A contraction key packs its scalars 21 bits each, the first from bit 42.
21 constant SCALAR-BITS
42 constant FIRST-SHIFT
\ SINGLE-ORDER packs a scalar above its row index.
20 constant INDEX-BITS
$FFFFF constant INDEX-MASK
$FB40 constant CORE-HAN-BASE
$FB80 constant OTHER-HAN-BASE
$FB00 constant TANGUT-BASE
$FB01 constant NUSHU-BASE
$FB02 constant KHITAN-BASE
$110000 constant SCALAR-END
8 constant ELEMENTS-PER-LINE
10 constant LINE-FEED
32 constant SPACE
35 constant HASH
42 constant STAR
46 constant DOT
64 constant AT-SIGN
91 constant OPEN-BRACKET
93 constant CLOSE-BRACKET

SINGLE-CAPACITY TYPED-BUFFER SINGLE-OFF n
SINGLE-CAPACITY TYPED-BUFFER SINGLE-LEN n
SINGLE-CAPACITY TYPED-BUFFER SINGLE-ORDER n
variable SINGLE-N
CONTRACTION-CAPACITY TYPED-BUFFER CONTRACTION-KEY n
CONTRACTION-CAPACITY TYPED-BUFFER CONTRACTION-OFF n
CONTRACTION-CAPACITY TYPED-BUFFER CONTRACTION-LEN n
CONTRACTION-CAPACITY TYPED-BUFFER CONTRACTION-ORDER n
variable CONTRACTION-N
ELEMENT-CAPACITY TYPED-BUFFER ELEMENT n
variable ELEMENT-N
IMPLICIT-CAPACITY TYPED-BUFFER IMPLICIT-LO n
IMPLICIT-CAPACITY TYPED-BUFFER IMPLICIT-HI n
IMPLICIT-CAPACITY TYPED-BUFFER IMPLICIT-BASE n
IMPLICIT-CAPACITY TYPED-BUFFER IMPLICIT-START n
IMPLICIT-CAPACITY TYPED-BUFFER IMPLICIT-ORDER n
variable IMPLICIT-N
\ The siniform run being gathered, RUN-LO -1 for none, and the scalar of
\ the First row of a UnicodeData.txt range.
variable RUN-LO
variable RUN-HI
variable RUN-BLOCK
variable RUN-BASE
variable RUN-START
variable RANGE-FIRST
\ The next contraction, in key order, whose first scalar no single passed.
variable NEXT-CONTRACTION
variable LAST-CONTRACTS
CODEGEN:BUFFER OUTPUT

: KEYS-PATH$ ( -- str )
   s" data/cldr/46.0/allkeys_CLDR.txt" ;

: KEYS-DIGEST$ ( -- str )
   s" 4867f8a1569ac9913fe0ca2a4c06937261f0ffe7143e2eb7ecceb212ec0cb90b" ;

: PROPERTIES-PATH$ ( -- str )
   s" data/unicode/16.0.0/PropList.txt" ;

: PROPERTIES-DIGEST$ ( -- str )
   s" 53d614508e2a0b2305a8aa21cd60d993de9326cdf65993660dfcce4503548583" ;

: UNICODE-PATH$ ( -- str )
   s" data/unicode/16.0.0/UnicodeData.txt" ;

: UNICODE-DIGEST$ ( -- str )
   s" ff58e5823bd095166564a006e47d111130813dcf8bf234ef79fa51a870edb48f" ;

: OUTPUT-PATH$ ( -- str )
   s" src/lib/unicode/collate-data.f" ;

: SYNTAX ( -- )
   UNICODE-CLASS-TOOL:E-SYNTAX throw ;

: FULL ( -- )
   UNICODE-CLASS-TOOL:E-CAPACITY throw ;

: RANGE ( -- )
   UNICODE-CLASS-TOOL:E-RANGE throw ;

\ The whole file, in a buffer the process keeps.
: READ-INPUT ( str -- str )
   dup FS:FILE-SIZE 1+ MEM-ALLOC-64K-SPAN {: path:str buf:str :}
   path buf STR:DATA buf STR:LEN FS:READ-ALL {: got:n :}
   buf STR:DATA got >str ;

\ The index of the first byte c in a text, or its length.
: BYTE-INDEX ( str n -- n )
   {: s:str c:n :}
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ c = if exit then
      1+
   repeat ;

\ The text from an index to the end.
: AFTER ( str n -- str )
   {: s:str at:n :}
   s STR:DATA at + s STR:LEN at - >str ;

\ Calls q with each line of a text.
: LINES ( str [ str -- ] -- )
   {: s:str q :}
   0 begin dup s STR:LEN <= while
      {: start:n :}
      s LINE-FEED start STR:SPLIT-NEXT {: line:str next:n valid:bool :}
      valid 0= if SYNTAX then
      line q execute
      next
   repeat drop ;

: PACK ( n n n -- n )
   {: p:n sec:n t:n :}
   p PRIMARY-LIMIT >= sec SECONDARY-LIMIT >= or t TERTIARY-LIMIT >= or
   if RANGE then
   p PRIMARY-SHIFT lshift sec SECONDARY-SHIFT lshift or t or ;

: ELEMENT+ ( n -- )
   ELEMENT-N @ ELEMENT-CAPACITY >= if FULL then
   ELEMENT-N @ ELEMENT ! 1 ELEMENT-N +! ;

\ An element's body, `.PPPP.SSSS.TTTT` or `*PPPP.SSSS.TTTT`: non-ignorable
\ weighting reads a variable element as any other.
: ELEMENT-BODY ( str -- n )
   {: s:str :}
   s STR:LEN 0= if SYNTAX then
   s STR:DATA c@ {: mark:n :}
   mark DOT <> mark STAR <> and if SYNTAX then
   s 1 AFTER {: w:str :}
   w DOT 0 STR:SPLIT-NEXT {: p:str n1:n v1:bool :}
   w DOT n1 STR:SPLIT-NEXT {: sec:str n2:n v2:bool :}
   w DOT n2 STR:SPLIT-NEXT {: t:str n3:n v3:bool :}
   v1 v2 and v3 and 0= n3 w STR:LEN <= or if SYNTAX then
   p UNICODE-CLASS-TOOL:PARSE-HEX sec UNICODE-CLASS-TOOL:PARSE-HEX
   t UNICODE-CLASS-TOOL:PARSE-HEX PACK ;

\ Appends each `[...]` element of a row's weights; answers their count.
: ELEMENTS+ ( str -- n )
   {: s:str :}
   0 0 begin dup s STR:LEN < while
      {: count:n at:n :}
      s STR:DATA at + c@ OPEN-BRACKET <> if SYNTAX then
      s at AFTER {: rest:str :}
      rest CLOSE-BRACKET BYTE-INDEX {: close:n :}
      close rest STR:LEN >= if SYNTAX then
      rest STR:DATA 1+ close 1- >str ELEMENT-BODY ELEMENT+
      count 1+ at close + 1+
   repeat drop
   dup 0= if SYNTAX then
   dup COUNT-LIMIT >= if FULL then ;

\ The packed key of a row's scalars, one space apart, and their count.
: SCALARS ( str -- n n )
   {: s:str :}
   0 0 0 begin dup s STR:LEN <= while
      {: key:n count:n start:n :}
      s SPACE start STR:SPLIT-NEXT {: f:str next:n valid:bool :}
      valid 0= f STR:LEN 0= or if SYNTAX then
      count CONTRACTION-MAX >= if SYNTAX then
      f UNICODE-CLASS-TOOL:PARSE-HEX {: cp:n :}
      cp cp UNICODE-CLASS-TOOL:SCALAR-RANGE
      key cp FIRST-SHIFT count SCALAR-BITS * - lshift or
      count 1+ next
   repeat drop ;

: SINGLE+ ( n n n -- )
   {: cp:n off:n len:n :}
   SINGLE-N @ SINGLE-CAPACITY >= if FULL then
   off SINGLE-N @ SINGLE-OFF ! len SINGLE-N @ SINGLE-LEN !
   cp INDEX-BITS lshift SINGLE-N @ or SINGLE-N @ SINGLE-ORDER !
   1 SINGLE-N +! ;

: CONTRACTION+ ( n n n -- )
   {: key:n off:n len:n :}
   CONTRACTION-N @ CONTRACTION-CAPACITY >= if FULL then
   key CONTRACTION-N @ CONTRACTION-KEY !
   off CONTRACTION-N @ CONTRACTION-OFF !
   len CONTRACTION-N @ CONTRACTION-LEN !
   CONTRACTION-N @ CONTRACTION-N @ CONTRACTION-ORDER !
   1 CONTRACTION-N +! ;

\ A row `XXXX [YYYY [ZZZZ]] ; [.PPPP.SSSS.TTTT]...`, after any comment.
: KEYS-ROW ( str -- )
   {: line:str :}
   line STR:DATA line HASH BYTE-INDEX >str STR:TRIM {: row:str :}
   row STR:LEN 0= if exit then
   row STR:DATA c@ AT-SIGN = if exit then
   row 0 UNICODE-CLASS-TOOL:NEXT-FIELD {: left:str next:n :}
   left STR:TRIM SCALARS {: key:n count:n :}
   ELEMENT-N @ {: off:n :}
   row next AFTER STR:TRIM ELEMENTS+ {: len:n :}
   count 1 = if
      key FIRST-SHIFT rshift off len SINGLE+
   else
      key off len CONTRACTION+
   then ;

: IMPLICIT+ ( n n n n -- )
   {: lo:n hi:n base:n start:n :}
   IMPLICIT-N @ IMPLICIT-CAPACITY >= if FULL then
   lo IMPLICIT-N @ IMPLICIT-LO ! hi IMPLICIT-N @ IMPLICIT-HI !
   base IMPLICIT-N @ IMPLICIT-BASE ! start IMPLICIT-N @ IMPLICIT-START !
   IMPLICIT-N @ IMPLICIT-N @ IMPLICIT-ORDER !
   1 IMPLICIT-N +! ;

: WITHIN? ( n n n n -- bool )
   {: lo:n hi:n first:n last:n :}
   lo first >= hi last <= and ;

: TOUCHES? ( n n n n -- bool )
   {: lo:n hi:n first:n last:n :}
   lo last <= hi first >= and ;

\ The core Han blocks, CJK Unified Ideographs and CJK Compatibility
\ Ideographs, take FB40; every other Unified_Ideograph FB80.
: HAN-BASE ( n n -- n )
   {: lo:n hi:n :}
   lo hi $4E00 $9FFF WITHIN? lo hi $F900 $FAFF WITHIN? or
   if CORE-HAN-BASE exit then
   lo hi $4E00 $9FFF TOUCHES? lo hi $F900 $FAFF TOUCHES? or if RANGE then
   OTHER-HAN-BASE ;

\ A Han range's start is 0: its primary adds the scalar's bits above 15.
: HAN-ROW ( n n str -- )
   {: lo:n hi:n prop:str :}
   prop s" Unified_Ideograph" STR:= 0= if exit then
   lo hi lo hi HAN-BASE 0 IMPLICIT+ ;

\ A siniform block holding a scalar: its first scalar, its base primary and
\ the scalar its second primary counts from.
: SINIFORM ( n -- n n n bool )
   {: cp:n :}
   cp cp $17000 $187FF WITHIN? if $17000 TANGUT-BASE $17000 true exit then
   cp cp $18800 $18AFF WITHIN? if $18800 TANGUT-BASE $17000 true exit then
   cp cp $18B00 $18CFF WITHIN? if $18B00 KHITAN-BASE $18B00 true exit then
   cp cp $18D00 $18D7F WITHIN? if $18D00 TANGUT-BASE $17000 true exit then
   cp cp $1B170 $1B2FF WITHIN? if $1B170 NUSHU-BASE $1B170 true exit then
   0 0 0 false ;

: FLUSH-RUN ( -- )
   RUN-LO @ 0 < if exit then
   RUN-LO @ RUN-HI @ RUN-BASE @ RUN-START @ IMPLICIT+
   -1 RUN-LO ! ;

\ Gathers an assigned range into the run of its siniform block.
: ASSIGNED ( n n -- )
   {: lo:n hi:n :}
   lo SINIFORM {: block:n base:n start:n in:bool :}
   in 0= if exit then
   hi SINIFORM {: last-block:n b2:n s2:n in2:bool :}
   in2 0= last-block block <> or if RANGE then
   RUN-LO @ 0 >= RUN-BLOCK @ block = and RUN-HI @ 1+ lo = and if
      hi RUN-HI ! exit
   then
   FLUSH-RUN
   lo RUN-LO ! hi RUN-HI ! block RUN-BLOCK ! base RUN-BASE ! start RUN-START ! ;

\ A UnicodeData.txt row; a range's First row is held for its Last row.
: UNICODE-ROW ( n n str -- )
   {: lo:n hi:n s:str :}
   s 0 UNICODE-CLASS-TOOL:NEXT-FIELD drop STR:TRIM {: name:str :}
   name s" , First>" STR:ENDS-WITH? if lo RANGE-FIRST ! exit then
   name s" , Last>" STR:ENDS-WITH? if RANGE-FIRST @ hi ASSIGNED exit then
   lo hi ASSIGNED ;

: SORT-ROWS ( -- )
   0 SINGLE-ORDER SINGLE-N @ [: < ;] SORT:SORT!
   0 CONTRACTION-ORDER CONTRACTION-N @
   [: CONTRACTION-KEY @ swap CONTRACTION-KEY @ swap < ;] SORT:SORT!
   0 IMPLICIT-ORDER IMPLICIT-N @
   [: IMPLICIT-LO @ swap IMPLICIT-LO @ swap < ;] SORT:SORT! ;

: CONTRACTION-AT ( n -- n )
   CONTRACTION-ORDER @ ;

\ Entries are unique and in order: each single's scalar above the last,
\ each contraction's key, each implicit range past the last.
: CHECK-ORDER ( -- )
   SINGLE-N @ 1 ?do
      i 1- SINGLE-ORDER @ INDEX-BITS rshift
      i SINGLE-ORDER @ INDEX-BITS rshift >= if SYNTAX then
   loop
   CONTRACTION-N @ 1 ?do
      i 1- CONTRACTION-AT CONTRACTION-KEY @
      i CONTRACTION-AT CONTRACTION-KEY @ >= if SYNTAX then
   loop
   IMPLICIT-N @ 1 ?do
      i 1- IMPLICIT-ORDER @ IMPLICIT-HI @
      i IMPLICIT-ORDER @ IMPLICIT-LO @ >= if RANGE then
   loop ;

: LOAD-PINNED ( -- )
   KEYS-PATH$ KEYS-DIGEST$ UNICODE-CLASS-TOOL:CHECK-FILE-DIGEST
   PROPERTIES-PATH$ PROPERTIES-DIGEST$ UNICODE-CLASS-TOOL:CHECK-FILE-DIGEST
   UNICODE-PATH$ UNICODE-DIGEST$ UNICODE-CLASS-TOOL:CHECK-FILE-DIGEST
   0 SINGLE-N ! 0 CONTRACTION-N ! 0 ELEMENT-N ! 0 IMPLICIT-N !
   -1 RUN-LO !
   KEYS-PATH$ READ-INPUT [: KEYS-ROW ;] LINES
   PROPERTIES-PATH$ READ-INPUT [: HAN-ROW ;] UNICODE-CLASS-TOOL:RANGE-ROWS
   UNICODE-PATH$ READ-INPUT [: UNICODE-ROW ;] UNICODE-CLASS-TOOL:RANGE-ROWS
   FLUSH-RUN
   SORT-ROWS CHECK-ORDER ;

\ CONTRACTS-BIT when a contraction starts with cp, else 0. Contractions are
\ passed in key order; one whose first scalar no single holds is refused.
: CONTRACTS ( n -- n )
   {: cp:n :}
   begin NEXT-CONTRACTION @ CONTRACTION-N @ < while
      NEXT-CONTRACTION @ CONTRACTION-AT CONTRACTION-KEY @
      FIRST-SHIFT rshift {: first:n :}
      first cp = if cp LAST-CONTRACTS ! CONTRACTS-BIT exit then
      first cp > if 0 exit then
      first LAST-CONTRACTS @ <> if SYNTAX then
      1 NEXT-CONTRACTION +!
   repeat 0 ;

: OUT$ ( str -- )
   OUTPUT CODEGEN:APPEND-STRING ;

: OUT-N ( n -- )
   OUTPUT CODEGEN:APPEND-DECIMAL ;

: OUT-SP-N ( n -- )
   s"  " OUT$ OUT-N ;

: OUT-LINE ( str -- )
   OUT$
   LINE-FEED OUTPUT CODEGEN:APPEND-BYTE ;

: VALUE ( n n n -- n )
   {: off:n contracts:n len:n :}
   off OFFSET-SHIFT lshift contracts or len or ;

\ The head of a table named name of count entries of width cells.
: OUT-TABLE ( n n str str -- )
   {: count:n width:n count-name:str name:str :}
   count OUT-N s"  constant " OUT$ count-name OUT-LINE
   count width * OUT-N s"  TYPED-BUFFER " OUT$ name OUT$ s"  n" OUT-LINE
   s" 0 " OUT$ name OUT-LINE
   s" UNICODE-TABLE:ENTRIES" OUT-LINE ;

: OUT-TABLE-END ( -- )
   s" ;ENTRIES" OUT-LINE
   s" drop" OUT-LINE
   s" " OUT-LINE ;

: OUT-SINGLES ( -- )
   SINGLE-N @ 2 s" SINGLE-COUNT" s" SINGLE-TABLE" OUT-TABLE
   0 NEXT-CONTRACTION ! -1 LAST-CONTRACTS !
   SINGLE-N @ 0 ?do
      i SINGLE-ORDER @ {: order:n :}
      order INDEX-BITS rshift {: cp:n :}
      order INDEX-MASK and {: row:n :}
      s"   " OUT$ cp OUT-SP-N
      row SINGLE-OFF @ cp CONTRACTS row SINGLE-LEN @ VALUE OUT-SP-N
      s" " OUT-LINE
   loop
   SCALAR-END CONTRACTS drop
   OUT-TABLE-END ;

: OUT-CONTRACTIONS ( -- )
   CONTRACTION-N @ 2 s" CONTRACTION-COUNT" s" CONTRACTION-TABLE"
   OUT-TABLE
   CONTRACTION-N @ 0 ?do
      i CONTRACTION-AT {: row:n :}
      s"   " OUT$ row CONTRACTION-KEY @ OUT-SP-N
      row CONTRACTION-OFF @ 0 row CONTRACTION-LEN @ VALUE OUT-SP-N
      s" " OUT-LINE
   loop
   OUT-TABLE-END ;

: OUT-ELEMENTS ( -- )
   ELEMENT-N @ 1 s" ELEMENT-COUNT" s" ELEMENT-TABLE" OUT-TABLE
   ELEMENT-N @ 0 ?do
      i ELEMENTS-PER-LINE mod 0= if s"   " OUT$ then
      i ELEMENT @ OUT-SP-N
      i 1+ ELEMENTS-PER-LINE mod 0= i 1+ ELEMENT-N @ = or
      if s" " OUT-LINE then
   loop
   OUT-TABLE-END ;

: OUT-IMPLICITS ( -- )
   IMPLICIT-N @ 4 s" IMPLICIT-COUNT" s" IMPLICIT-TABLE" OUT-TABLE
   IMPLICIT-N @ 0 ?do
      i IMPLICIT-ORDER @ {: row:n :}
      s"   " OUT$ row IMPLICIT-LO @ OUT-SP-N row IMPLICIT-HI @ OUT-SP-N
      row IMPLICIT-BASE @ OUT-SP-N row IMPLICIT-START @ OUT-SP-N
      s" " OUT-LINE
   loop
   OUT-TABLE-END ;

: OUT-PREAMBLE ( -- )
   s" \ collate-data.f - generated CLDR 46 root collation (allkeys_CLDR.txt, UCA" OUT-LINE
   s" \ 16.0.0) and the UTS #10 implicit-weight ranges of Unicode 16.0.0." OUT-LINE
   s" \ Generated by tools/unicode/collate-generate.f; do not edit." OUT-LINE
   s" \ A single entry holds a scalar and its value: element offset * 2^9, plus" OUT-LINE
   s" \ 2^8 when a contraction starts with the scalar, plus its element count." OUT-LINE
   s" \ A contraction entry holds its two or three scalars, 21 bits each from" OUT-LINE
   s" \ bit 42 down, and its value. An element packs primary * 2^16 +" OUT-LINE
   s" \ secondary * 2^5 + tertiary. An implicit entry holds its first and last" OUT-LINE
   s" \ scalar, its base primary and the scalar a siniform script's second" OUT-LINE
   s" \ primary counts from, 0 for Han. Each table is sorted by its first cell." OUT-LINE
   s" " OUT-LINE
   s" require src/lib/prelude.f" OUT-LINE
   s" require src/lib/unicode/table.f" OUT-LINE
   s" " OUT-LINE
   s" package UNICODE-COLLATE-DATA" OUT-LINE
   s" " OUT-LINE
   s" private" OUT-LINE
   s" " OUT-LINE ;

: OUT-ACCESSORS ( -- )
   s" public" OUT-LINE
   s" " OUT-LINE
   s" : SINGLES ( -- ^n n )" OUT-LINE
   s"    0 SINGLE-TABLE SINGLE-COUNT ;" OUT-LINE
   s" " OUT-LINE
   s" : CONTRACTIONS ( -- ^n n )" OUT-LINE
   s"    0 CONTRACTION-TABLE CONTRACTION-COUNT ;" OUT-LINE
   s" " OUT-LINE
   s" : ELEMENTS ( -- ^n )" OUT-LINE
   s"    0 ELEMENT-TABLE ;" OUT-LINE
   s" " OUT-LINE
   s" : IMPLICITS ( -- ^n n )" OUT-LINE
   s"    0 IMPLICIT-TABLE IMPLICIT-COUNT ;" OUT-LINE
   s" " OUT-LINE
   s" ;package" OUT-LINE ;

public

\ The source text of collate-data.f, from the pinned inputs.
: RENDER ( -- str )
   LOAD-PINNED
   OUTPUT CODEGEN:RESET
   OUT-PREAMBLE
   OUT-SINGLES
   OUT-CONTRACTIONS
   OUT-ELEMENTS
   OUT-IMPLICITS
   OUT-ACCESSORS
   OUTPUT CODEGEN:CONTENTS ;

: WRITE-PINNED ( -- )
   OUTPUT-PATH$ RENDER FS:ATOMIC-WRITE-FILE ;

;package
