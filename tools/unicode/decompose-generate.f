\ decompose-generate.f - deterministic Unicode decomposition source generator.
\ Each UnicodeData.txt row with a field 5 gives an entry of its scalar, its
\ decomposition type (no tag is canonical, else the tag's type) and the UTF-8
\ of its one-level mapping, appended to a byte pool in entry order.

require src/lib/prelude.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/codegen.f
require src/lib/utf8-scalar.f
require tools/unicode/class-parse.f
require tools/unicode/class-generate.f

package UNICODE-DECOMPOSE-TOOL

private

4 constant UTF8-MAX
10 constant OUTPUT-LINE-FEED
32 constant SPACE
60 constant LESS-THAN
62 constant GREATER-THAN

DYNAMIC-BUFFER MAPPING-CP n
DYNAMIC-BUFFER MAPPING-TYPE n
DYNAMIC-BUFFER MAPPING-OFF n
DYNAMIC-BUFFER MAPPING-LEN n
variable MAPPING-N
DYNAMIC-BUFFER POOL u8
variable POOL-N
variable PREVIOUS
CODEGEN:BUFFER OUTPUT

: UNICODE-PATH$ ( -- str )
   s" data/unicode/16.0.0/UnicodeData.txt" ;

: OUTPUT-PATH$ ( -- str )
   s" src/lib/unicode/decompose-data.f" ;

: EXPECTED-UNICODE-DIGEST$ ( -- str )
   s" ff58e5823bd095166564a006e47d111130813dcf8bf234ef79fa51a870edb48f" ;

: SYNTAX ( -- )
   UNICODE-CLASS-TOOL:E-SYNTAX throw ;

\ The whole file, in a buffer the process keeps.
: READ-INPUT ( str -- str )
   dup FS:FILE-SIZE 1+ MEM-ALLOC-64K-SPAN {: path:str buf:str :}
   path buf STR:DATA buf STR:LEN FS:READ-ALL {: got:n :}
   buf STR:DATA got >str ;

\ The trimmed field of a value at an index.
: FIELD ( str n -- str ) {: s:str idx:n :}
   0 idx 0 ?do s swap UNICODE-CLASS-TOOL:NEXT-FIELD nip loop {: start:n :}
   s start UNICODE-CLASS-TOOL:NEXT-FIELD drop STR:TRIM ;

\ A UAX #44 decomposition tag's type, numbered as UNICODE-DECOMPOSE's DT-
\ constants: no tag is 1 (DT-CANONICAL), then the tags in this order from 2.
: TAG-TYPE ( str -- n ) {: tag:str :}
   tag s" font" STR:= if 2 exit then
   tag s" noBreak" STR:= if 3 exit then
   tag s" initial" STR:= if 4 exit then
   tag s" medial" STR:= if 5 exit then
   tag s" final" STR:= if 6 exit then
   tag s" isolated" STR:= if 7 exit then
   tag s" circle" STR:= if 8 exit then
   tag s" super" STR:= if 9 exit then
   tag s" sub" STR:= if 10 exit then
   tag s" vertical" STR:= if 11 exit then
   tag s" wide" STR:= if 12 exit then
   tag s" narrow" STR:= if 13 exit then
   tag s" small" STR:= if 14 exit then
   tag s" square" STR:= if 15 exit then
   tag s" fraction" STR:= if 16 exit then
   tag s" compat" STR:= if 17 exit then
   SYNTAX ;

\ The index of the first byte c in a text, or its length.
: BYTE-INDEX ( str n -- n ) {: s:str c:n :}
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ c = if exit then
      1+
   repeat ;

\ A field 5's type and the scalars after its tag.
: SPLIT-TAG ( str -- n str ) {: s:str :}
   s STR:DATA c@ LESS-THAN <> if 1 s exit then
   s GREATER-THAN BYTE-INDEX {: close:n :}
   close s STR:LEN >= if SYNTAX then
   s STR:DATA 1+ close 1- >str TAG-TYPE
   s STR:DATA close + 1+ s STR:LEN close - 1- >str STR:TRIM ;

\ Appends one scalar's UTF-8 to the pool.
: POOL-SCALAR ( n -- ) {: cp:n :}
   cp cp UNICODE-CLASS-TOOL:SCALAR-RANGE
   POOL-N @ UTF8-MAX + POOL-RESERVE
   cp POOL-N @ POOL UTF8:SCALAR! drop
   cp UTF8:SCALAR-WIDTH POOL-N +! ;

\ Appends one or more hex scalars, one space apart, to the pool.
: POOL-SCALARS ( str -- ) {: s:str :}
   s STR:LEN 0= if SYNTAX then
   0 begin dup s STR:LEN <= while
      {: start:n :}
      s SPACE start STR:SPLIT-NEXT {: f:str next:n valid:bool :}
      valid 0= if SYNTAX then
      f UNICODE-CLASS-TOOL:PARSE-HEX POOL-SCALAR
      next
   repeat drop ;

: MAPPING+ ( n n n n -- ) {: cp:n type:n off:n len:n :}
   MAPPING-N @ 1+ {: count:n :}
   count MAPPING-CP-RESERVE count MAPPING-TYPE-RESERVE
   count MAPPING-OFF-RESERVE count MAPPING-LEN-RESERVE
   cp MAPPING-N @ MAPPING-CP !
   type MAPPING-N @ MAPPING-TYPE !
   off MAPPING-N @ MAPPING-OFF !
   len MAPPING-N @ MAPPING-LEN !
   MAPPING-N @ 1+ MAPPING-N ! ;

\ s holds the fields after a row's code, field 5 at index 4; the First and Last
\ rows of a range, the surrogates' included, have no field 5.
: UNICODE-ROW ( n n str -- ) {: lo:n hi:n s:str :}
   lo hi <> if SYNTAX then
   lo PREVIOUS @ <= if UNICODE-CLASS-TOOL:E-RANGE throw then
   lo PREVIOUS !
   s 4 FIELD {: field:str :}
   field STR:LEN 0= if exit then
   lo lo UNICODE-CLASS-TOOL:SCALAR-RANGE
   field SPLIT-TAG {: type:n rest:str :}
   POOL-N @ {: off:n :}
   rest POOL-SCALARS
   lo type off POOL-N @ off - MAPPING+ ;

\ The mappings of a UnicodeData.txt text.
: READ-MAPPINGS ( str -- )
   0 MAPPING-N ! 0 POOL-N ! -1 PREVIOUS !
   [: UNICODE-ROW ;] UNICODE-CLASS-TOOL:RANGE-ROWS ;

: LOAD-PINNED ( -- )
   UNICODE-PATH$ EXPECTED-UNICODE-DIGEST$ UNICODE-CLASS-TOOL:CHECK-FILE-DIGEST
   UNICODE-PATH$ READ-INPUT READ-MAPPINGS ;

: OUT$ ( str -- )
   OUTPUT CODEGEN:APPEND-STRING ;

: OUT-N ( n -- )
   OUTPUT CODEGEN:APPEND-DECIMAL ;

: OUT-LINE ( str -- )
   OUT$
   OUTPUT-LINE-FEED OUTPUT CODEGEN:APPEND-BYTE ;

: OUT-PREAMBLE ( -- )
   s" \ decompose-data.f - generated Unicode 16.0.0 decomposition mappings, UnicodeData.txt" OUT-LINE
   s" \ field 5. Generated by tools/unicode/decompose-generate.f; do not edit." OUT-LINE
   s" \ Each mapping entry holds a scalar twice (a one-scalar range), its decomposition" OUT-LINE
   s" \ type as UNICODE-DECOMPOSE numbers it, and the offset and length of its one-level" OUT-LINE
   s" \ mapping's UTF-8 in the byte pool; entries are sorted by scalar. The pool holds" OUT-LINE
   s" \ each entry's UTF-8, one line per entry, in entry order." OUT-LINE
   s" " OUT-LINE
   s" require src/lib/prelude.f" OUT-LINE
   s" require src/lib/unicode/table.f" OUT-LINE
   s" " OUT-LINE
   s" package UNICODE-DECOMPOSE-DATA" OUT-LINE
   s" " OUT-LINE
   s" private" OUT-LINE
   s" " OUT-LINE ;

: OUT-MAPPINGS ( -- )
   MAPPING-N @ OUT-N s"  constant MAPPING-TABLE-COUNT" OUT-LINE
   MAPPING-N @ 5 * OUT-N s"  TYPED-BUFFER MAPPING-TABLE n" OUT-LINE
   s" 0 MAPPING-TABLE" OUT-LINE
   s" UNICODE-TABLE:ENTRIES" OUT-LINE
   MAPPING-N @ 0 ?do
      s"    " OUT$ i MAPPING-CP @ OUT-N s"  " OUT$ i MAPPING-CP @ OUT-N
      s"  " OUT$ i MAPPING-TYPE @ OUT-N s"  " OUT$ i MAPPING-OFF @ OUT-N
      s"  " OUT$ i MAPPING-LEN @ OUT-N s" " OUT-LINE
   loop
   s" ;ENTRIES" OUT-LINE
   s" drop" OUT-LINE
   s" " OUT-LINE ;

: OUT-POOL ( -- )
   POOL-N @ OUT-N s"  constant POOL-LENGTH" OUT-LINE
   s" create POOL POOL-LENGTH allot" OUT-LINE
   s" POOL UNICODE-TABLE:BYTES" OUT-LINE
   MAPPING-N @ 0 ?do
      s"   " OUT$
      i MAPPING-OFF @ i MAPPING-LEN @ + i MAPPING-OFF @ ?do
         s"  " OUT$ i POOL c@ OUT-N
      loop
      s" " OUT-LINE
   loop
   s" ;BYTES" OUT-LINE
   s" drop" OUT-LINE
   s" " OUT-LINE ;

: OUT-ACCESSORS ( -- )
   s" public" OUT-LINE
   s" " OUT-LINE
   s" : MAPPINGS ( -- ^n n )" OUT-LINE
   s"    0 MAPPING-TABLE MAPPING-TABLE-COUNT ;" OUT-LINE
   s" " OUT-LINE
   s" : BYTES ( -- str )" OUT-LINE
   s"    POOL POOL-LENGTH >str ;" OUT-LINE
   s" " OUT-LINE
   s" ;package" OUT-LINE ;

\ The source text of decompose-data.f, from the mappings read.
: MAPPINGS-TEXT ( -- str )
   OUTPUT CODEGEN:RESET
   OUT-PREAMBLE
   OUT-MAPPINGS
   OUT-POOL
   OUT-ACCESSORS
   OUTPUT CODEGEN:CONTENTS ;

public

\ The source text of decompose-data.f, from the pinned UnicodeData.txt.
: RENDER ( -- str )
   LOAD-PINNED MAPPINGS-TEXT ;

: WRITE-PINNED ( -- )
   OUTPUT-PATH$ RENDER FS:ATOMIC-WRITE-FILE ;

;package
