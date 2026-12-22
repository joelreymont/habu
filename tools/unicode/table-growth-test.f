\ table-growth-test.f - a parser, a generator and a verifier of the Unicode
\ tools each read a fixture of thousands of entries whole: their tables grow
\ to what the input holds.
\ Run: bin/hb --load tools/unicode/table-growth-test.f

require src/lib/test/assert.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/codegen.f
require tools/unicode/class-parse.f
require tools/unicode/decompose-generate.f
require tools/unicode/script-verify.f

package TABLE-GROWTH-TEST
private
EXPORT UNICODE-DECOMPOSE-TOOL:READ-MAPPINGS
EXPORT UNICODE-DECOMPOSE-TOOL:MAPPINGS-TEXT
EXPORT UNICODE-SCRIPT-VERIFY:READ-NAMES
EXPORT UNICODE-SCRIPT-VERIFY:NAME-INDEX

1500 constant LETTERS
9000 constant MAPPINGS
300 constant NAMES
10 constant LINE-FEED

CODEGEN:BUFFER LETTER-ROWS
CODEGEN:BUFFER MAPPING-ROWS
CODEGEN:BUFFER ALIAS-ROWS

\ UnicodeData.txt rows of Lu at every even scalar from 0: no two touch.
: LETTER-FIXTURE ( -- str )
   LETTER-ROWS CODEGEN:RESET
   LETTERS 0 ?do
      i 2 * 4 FMT:HEX-WIDTH$ LETTER-ROWS CODEGEN:APPEND-STRING
      s" ;N;Lu;0;L;;;;;N;;;;;" LETTER-ROWS CODEGEN:APPEND-STRING
      LINE-FEED LETTER-ROWS CODEGEN:APPEND-BYTE
   loop
   LETTER-ROWS CODEGEN:CONTENTS ;

: CLASS-CASE ( -- )
   s" class-parse ranges" T-LABEL
   LETTER-FIXTURE UNICODE-CLASS-TOOL:PARSE-UNICODE
   UNICODE-CLASS-TOOL:LETTER-COUNT LETTERS T=
   UNICODE-CLASS-TOOL:UPPERCASE-LETTER-COUNT LETTERS T=
   LETTERS 1- UNICODE-CLASS-TOOL:LETTER-RANGE@
   LETTERS 1- 2 * T= LETTERS 1- 2 * T= ;

\ UnicodeData.txt rows from U+10000, each mapping to three 3-byte scalars.
: MAPPING-FIXTURE ( -- str )
   MAPPING-ROWS CODEGEN:RESET
   MAPPINGS 0 ?do
      $10000 i + 5 FMT:HEX-WIDTH$ MAPPING-ROWS CODEGEN:APPEND-STRING
      s" ;N;Lo;0;L;4E00 4E01 4E02;;;;N;;;;;" MAPPING-ROWS CODEGEN:APPEND-STRING
      LINE-FEED MAPPING-ROWS CODEGEN:APPEND-BYTE
   loop
   MAPPING-ROWS CODEGEN:CONTENTS ;

: DECOMPOSE-CASE ( -- )
   s" decompose-generate mappings and pool" T-LABEL
   MAPPING-FIXTURE READ-MAPPINGS
   MAPPINGS-TEXT {: text:str :}
   text s" 9000 constant MAPPING-TABLE-COUNT" STR:CONTAINS? TTRUE
   text s" 81000 constant POOL-LENGTH" STR:CONTAINS? TTRUE
   text s"    74535 74535 1 80991 9" STR:CONTAINS? TTRUE ;

\ PropertyValueAliases.txt Script rows named S0, S1 and on.
: ALIAS-FIXTURE ( -- str )
   ALIAS-ROWS CODEGEN:RESET
   NAMES 0 ?do
      s" sc ; " ALIAS-ROWS CODEGEN:APPEND-STRING
      i 4 FMT:HEX-WIDTH$ ALIAS-ROWS CODEGEN:APPEND-STRING
      s"  ; S" ALIAS-ROWS CODEGEN:APPEND-STRING
      i ALIAS-ROWS CODEGEN:APPEND-DECIMAL
      LINE-FEED ALIAS-ROWS CODEGEN:APPEND-BYTE
   loop
   ALIAS-ROWS CODEGEN:CONTENTS ;

: SCRIPT-CASE ( -- )
   s" script-verify names" T-LABEL
   ALIAS-FIXTURE READ-NAMES
   s" S0" NAME-INDEX 0 T=
   s" S299" NAME-INDEX NAMES 1- T= ;

: RUN ( -- )
   [: CLASS-CASE ;] T-CASE
   [: DECOMPOSE-CASE ;] T-CASE
   [: SCRIPT-CASE ;] T-CASE
   T-REPORT ;

RUN

;package
