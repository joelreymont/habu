\ unicode-nfc-test.f - UNICODE:NFC against the pinned NormalizationTest.txt,
\ every part: NFC of columns 1 to 3 is column 2 and of columns 4 and 5 is
\ column 4, and their NFD columns 3 and 5, as the file's header states.

require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/string-option.f
require src/lib/utf8-scalar.f
require src/lib/unicode.f

package UNICODE-NFC-TEST

10 constant NFC-LINE-FEED
32 constant NFC-SPACE
35 constant NFC-HASH
59 constant NFC-SEMICOLON
5 constant NFC-COLUMNS
\ The data rows of every part.
19965 constant NFC-ROWS

TYPED-VARIABLE NFC-OUT ^VEC:vector<u8>
TYPED-VARIABLE NFC-TEXT ^VEC:vector<u8>
\ Where each column starts in NFC-TEXT, then where the last ends.
6 TYPED-BUFFER NFC-EDGE n
variable NFC-ROW-N

: NFC-PATH$ ( -- str )
   s" data/unicode/16.0.0/NormalizationTest.txt" ;

: NFC-READ ( str -- str )
   dup FS:FILE-SIZE 1+ MEM-ALLOC-64K-SPAN {: path:str buf:str :}
   path buf STR:DATA buf STR:LEN FS:READ-ALL {: got:n :}
   buf STR:DATA got >str ;

: NFC-HEX ( str -- n )
   STR:HEX>NUMBER? MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

\ Appends a column's hex scalars, one space apart, as UTF-8.
: NFC-COLUMN+ ( str -- )
   {: field:str :}
   0 begin dup field STR:LEN <= while
      {: start:n :}
      field NFC-SPACE start STR:SPLIT-NEXT {: f:str next:n valid:bool :}
      valid TTRUE
      f NFC-HEX NFC-TEXT @ UTF8:APPEND-SCALAR
      next
   repeat drop ;

: NFC-COLUMN ( n -- str )
   {: k:n :}
   NFC-TEXT @ VEC:BYTES STR:DATA k NFC-EDGE @ +
   k 1+ NFC-EDGE @ k NFC-EDGE @ - >str ;

: NFC= ( str str -- )
   {: source:str expected:str :}
   NFC-OUT @ 0 VEC:RESIZE
   source NFC-OUT @ UNICODE:NFC
   NFC-OUT @ VEC:BYTES expected T$= ;

: NFD= ( str str -- )
   {: source:str expected:str :}
   NFC-OUT @ 0 VEC:RESIZE
   source NFC-OUT @ UNICODE:NFD
   NFC-OUT @ VEC:BYTES expected T$= ;

: NFC-CHECK-ROW ( -- )
   NFC-COLUMNS 0 ?do
      i NFC-COLUMN i 3 < if 1 else 3 then NFC-COLUMN NFC=
      i NFC-COLUMN i 3 < if 2 else 4 then NFC-COLUMN NFD=
   loop ;

\ A data row: five columns, each ended by a semicolon.
: NFC-ROW ( str -- )
   {: line:str :}
   NFC-TEXT @ 0 VEC:RESIZE
   0 NFC-COLUMNS 0 ?do
      NFC-TEXT @ VEC:COUNT i NFC-EDGE !
      {: start:n :}
      line NFC-SEMICOLON start STR:SPLIT-NEXT {: f:str next:n valid:bool :}
      valid TTRUE
      f STR:TRIM NFC-COLUMN+
      next
   loop drop
   NFC-TEXT @ VEC:COUNT NFC-COLUMNS NFC-EDGE !
   NFC-CHECK-ROW
   1 NFC-ROW-N +! ;

: NFC-LINE ( str -- )
   {: line:str :}
   line STR:LEN 0= if exit then
   line STR:DATA c@ {: lead:n :}
   lead NFC-HASH = lead [char] @ = or if exit then
   line NFC-ROW ;

: NFC-LINES ( str -- )
   {: s:str :}
   0 begin dup s STR:LEN <= while
      {: start:n :}
      s NFC-LINE-FEED start STR:SPLIT-NEXT {: line:str next:n valid:bool :}
      valid TTRUE
      line NFC-LINE
      next
   repeat drop ;

: NFC-NEW-VECTORS ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW NFC-OUT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW NFC-TEXT ! ;

: NFC-DELETE-VECTORS ( -- )
   NFC-OUT @ VEC:DELETE NFC-TEXT @ VEC:DELETE ;

: NFC-APPEND ( -- )
   NFC-OUT @ 0 VEC:RESIZE s" ab" NFC-OUT @ VEC:APPEND
   [: s\" a\xCC" NFC-OUT @ UNICODE:NFC ;] UNICODE:E-UTF8 TTHROWSQ
   NFC-OUT @ VEC:BYTES s" ab" T$=
   s\" Schva\xCC\x81lene\xCC\x81" NFC-OUT @ UNICODE:NFC
   NFC-OUT @ VEC:BYTES s" abSchválené" T$= ;

NFC-NEW-VECTORS
0 NFC-ROW-N !
NFC-PATH$ NFC-READ NFC-LINES
NFC-ROW-N @ NFC-ROWS T=
NFC-APPEND
NFC-DELETE-VECTORS
T-REPORT
;package
