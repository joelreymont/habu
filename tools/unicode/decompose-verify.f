\ decompose-verify.f - exhaustive verifier for the Unicode decomposition table.
\ Each UnicodeData.txt row's field 5 is read again, here, by this file's own
\ field splitter and hex parser, and compared with
\ UNICODE-DECOMPOSE:MAPPING: the type against the public DT- constant its tag
\ names, and the mapping's UTF-8, decoded by UTF8:NEXT, against the field's
\ scalars. Every other scalar, and the values beside the scalars, must answer
\ DT-NONE and an empty str. The table must be sorted, its pool spans adjacent
\ in table order, and the generator must render decompose-data.f byte for byte.

require src/lib/prelude.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/utf8-scalar.f
require src/lib/unicode/decompose.f
require src/lib/unicode/decompose-data.f
require tools/unicode/class-generate.f
require tools/unicode/decompose-generate.f

package UNICODE-DECOMPOSE-VERIFY

private

-7803 s" the Unicode source data is malformed or disagrees with the decomposition table" ERROR:FAULT E-MISMATCH

$10FFFF constant SCALAR-MAX
$110000 constant SCALAR-COUNT
5 constant MAPPING-WIDTH
10 constant LINE-FEED
32 constant SPACE
59 constant SEMICOLON
60 constant LESS-THAN
62 constant GREATER-THAN

\ Each scalar's mark: nonzero once its UnicodeData.txt row has a field 5.
DYNAMIC-BUFFER LISTED n
variable PREVIOUS

: UNICODE-PATH$ ( -- str )
   s" data/unicode/16.0.0/UnicodeData.txt" ;

: DATA-PATH$ ( -- str )
   s" src/lib/unicode/decompose-data.f" ;

: EXPECTED-UNICODE-DIGEST$ ( -- str )
   s" ff58e5823bd095166564a006e47d111130813dcf8bf234ef79fa51a870edb48f" ;

: MISMATCH ( -- )
   E-MISMATCH throw ;

: READ-INPUT ( str -- str )
   dup FS:FILE-SIZE 1+ MEM-ALLOC-64K-SPAN {: path:str buf:str :}
   path buf STR:DATA buf STR:LEN FS:READ-ALL {: got:n :}
   buf STR:DATA got >str ;

: TAG-TYPE ( str -- n ) {: tag:str :}
   tag s" font" STR:= if UNICODE-DECOMPOSE:DT-FONT exit then
   tag s" noBreak" STR:= if UNICODE-DECOMPOSE:DT-NO-BREAK exit then
   tag s" initial" STR:= if UNICODE-DECOMPOSE:DT-INITIAL exit then
   tag s" medial" STR:= if UNICODE-DECOMPOSE:DT-MEDIAL exit then
   tag s" final" STR:= if UNICODE-DECOMPOSE:DT-FINAL exit then
   tag s" isolated" STR:= if UNICODE-DECOMPOSE:DT-ISOLATED exit then
   tag s" circle" STR:= if UNICODE-DECOMPOSE:DT-CIRCLE exit then
   tag s" super" STR:= if UNICODE-DECOMPOSE:DT-SUPER exit then
   tag s" sub" STR:= if UNICODE-DECOMPOSE:DT-SUB exit then
   tag s" vertical" STR:= if UNICODE-DECOMPOSE:DT-VERTICAL exit then
   tag s" wide" STR:= if UNICODE-DECOMPOSE:DT-WIDE exit then
   tag s" narrow" STR:= if UNICODE-DECOMPOSE:DT-NARROW exit then
   tag s" small" STR:= if UNICODE-DECOMPOSE:DT-SMALL exit then
   tag s" square" STR:= if UNICODE-DECOMPOSE:DT-SQUARE exit then
   tag s" fraction" STR:= if UNICODE-DECOMPOSE:DT-FRACTION exit then
   tag s" compat" STR:= if UNICODE-DECOMPOSE:DT-COMPAT exit then
   MISMATCH ;

\ A UnicodeData.txt row holds fifteen fields.
14 constant SEPARATORS

: HEX-DIGIT ( n -- n bool ) {: c:n :}
   c 48 >= c 57 <= and if c 48 - true exit then
   c 65 >= c 70 <= and if c 55 - true exit then
   c 97 >= c 102 <= and if c 87 - true exit then
   0 false ;

: HEX-FOLD ( str n n -- n ) {: s:str pos:n acc:n :}
   pos s STR:LEN >= if acc exit then
   s STR:DATA pos + c@ HEX-DIGIT 0= if drop MISMATCH then {: digit:n :}
   s pos 1+ acc 16 * digit + recurse ;

: PARSE-HEX ( str -- n ) {: s:str :}
   s STR:LEN 0= s STR:LEN 6 > or if MISMATCH then
   s 0 0 HEX-FOLD ;

: NEXT-FIELD ( str n -- str n ) {: s:str start:n :}
   s SEMICOLON start STR:SPLIT-NEXT {: f:str next:n valid:bool :}
   valid 0= next s STR:LEN > or if MISMATCH then
   f next ;

\ The field after `count` separators of a row, trimmed.
: FIELD ( str n -- str ) {: s:str count:n :}
   0 count 0 ?do s swap NEXT-FIELD nip loop {: start:n :}
   s start NEXT-FIELD drop STR:TRIM ;

\ The scalar MAPPING's UTF-8 holds at a cursor, and the next cursor.
: MAPPED-SCALAR ( str n -- n n ) {: bytes:str at:n :}
   at bytes STR:LEN >= if MISMATCH then
   bytes at UTF8:NEXT
   MATCH UTF8:scalar-step
      scalar OF ENDOF
      raw-byte OF 2drop MISMATCH ENDOF
   ;MATCH ;

\ Each hex scalar of a field, one space apart, against the UTF-8 in order.
: CHECK-SCALARS ( str str -- ) {: field:str bytes:str :}
   field STR:LEN 0= if MISMATCH then
   0 0 begin dup field STR:LEN <= while
      {: at:n start:n :}
      field SPACE start STR:SPLIT-NEXT {: f:str next:n valid:bool :}
      valid 0= if MISMATCH then
      bytes at MAPPED-SCALAR {: got:n after:n :}
      f PARSE-HEX got <> if MISMATCH then
      after next
   repeat drop
   bytes STR:LEN <> if MISMATCH then ;

\ The index of the first byte c in a text, or its length.
: BYTE-INDEX ( str n -- n ) {: s:str c:n :}
   0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ c = if exit then
      1+
   repeat ;

: CHECK-ROW ( str -- ) {: line:str :}
   line STR:TRIM {: row:str :}
   row STR:LEN 0= if exit then
   row SEMICOLON STR:COUNT-CHAR SEPARATORS <> if MISMATCH then
   row 0 FIELD PARSE-HEX {: cp:n :}
   cp SCALAR-MAX > cp PREVIOUS @ <= or if MISMATCH then
   cp PREVIOUS !
   row 5 FIELD {: field:str :}
   field STR:LEN 0= if exit then
   1 cp LISTED !
   cp UNICODE-DECOMPOSE:MAPPING {: type:n bytes:str :}
   field STR:DATA c@ LESS-THAN <> if
      type UNICODE-DECOMPOSE:DT-CANONICAL <> if MISMATCH then
      field bytes CHECK-SCALARS exit
   then
   field GREATER-THAN BYTE-INDEX {: close:n :}
   close field STR:LEN >= if MISMATCH then
   field STR:DATA 1+ close 1- >str TAG-TYPE type <> if MISMATCH then
   field STR:DATA close + 1+ field STR:LEN close - 1- >str STR:TRIM
   bytes CHECK-SCALARS ;

: CHECK-ROWS ( str -- ) {: s:str :}
   0 begin dup s STR:LEN <= while
      {: start:n :}
      s LINE-FEED start STR:SPLIT-NEXT {: line:str next:n valid:bool :}
      valid 0= if MISMATCH then
      line CHECK-ROW
      next
   repeat drop ;

: CHECK-NONE ( n -- ) {: cp:n :}
   cp UNICODE-DECOMPOSE:MAPPING {: type:n bytes:str :}
   type UNICODE-DECOMPOSE:DT-NONE <> if MISMATCH then
   bytes STR:LEN 0<> if MISMATCH then ;

: CHECK-UNLISTED ( -- )
   0 begin dup SCALAR-MAX <= while
      dup LISTED @ 0= if dup CHECK-NONE then
      1+
   repeat drop
   -1 CHECK-NONE
   SCALAR-MAX 1+ CHECK-NONE ;

\ Mappings ascend by scalar, each a one-scalar range, and their pool spans are
\ adjacent in table order and cover the pool.
: CHECK-TABLE ( -- )
   UNICODE-DECOMPOSE-DATA:MAPPINGS {: mappings:^ count:n :}
   -1 0 count 0 ?do
      {: prev:n off:n :}
      mappings i MAPPING-WIDTH * cells + {: mapping:^ :}
      mapping @ prev <= if MISMATCH then
      mapping cell+ @ mapping @ <> if MISMATCH then
      mapping 3 cells + @ off <> if MISMATCH then
      mapping 4 cells + @ 1 < if MISMATCH then
      mapping @ off mapping 4 cells + @ +
   loop
   UNICODE-DECOMPOSE-DATA:BYTES STR:LEN <> if MISMATCH then drop ;

: CHECK-REGENERATION ( -- )
   UNICODE-DECOMPOSE-TOOL:RENDER {: generated:str :}
   DATA-PATH$ READ-INPUT generated STR:= 0= if MISMATCH then ;

public

: VERIFY ( -- )
   UNICODE-PATH$ EXPECTED-UNICODE-DIGEST$ UNICODE-CLASS-TOOL:CHECK-FILE-DIGEST
   SCALAR-COUNT LISTED-RESERVE
   0 begin dup SCALAR-MAX <= while 0 over LISTED ! 1+ repeat drop
   -1 PREVIOUS !
   CHECK-TABLE
   UNICODE-PATH$ READ-INPUT CHECK-ROWS
   CHECK-UNLISTED
   CHECK-REGENERATION ;

;package
