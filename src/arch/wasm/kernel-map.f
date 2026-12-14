\ kernel-map.f - WKMAP, the map from an engine word's name to the word that
\ provides it in a Wasm module.

require src/lib/string.f

package WKMAP
public

\ The kernel-words word answering an engine name, or an empty spelling.
: WORD-OF ( str -- str )
   {: s:str :}
   s s" here" STR:=CI if s" WASM-DICTIONARY-KERNEL:HERE-ADDRESS" exit then
   s s" get-current" STR:=CI if s" WASM-DICTIONARY-KERNEL:CURRENT-WID" exit then
   s s" dbase@" STR:=CI if s" WASM-DICTIONARY-KERNEL:DBASE" exit then
   s s" ndict@" STR:=CI if s" WASM-DICTIONARY-KERNEL:NDICT" exit then
   s s" ndict-append" STR:=CI if s" WASM-DICTIONARY-KERNEL:NDICT-APPEND" exit then
   s s" def-open" STR:=CI if s" WASM-DICTIONARY-KERNEL:DEF-OPEN" exit then
   s s" def-close" STR:=CI if s" WASM-DICTIONARY-KERNEL:DEF-CLOSE" exit then
   s s" ndict!" STR:=CI if s" WASM-DICTIONARY-KERNEL:NDICT!" exit then
   s s" xref-search-wl" STR:=CI if s" WASM-DICTIONARY-KERNEL:LOOKUP" exit then
   s s" bare-search-wl" STR:=CI if s" WASM-DICTIONARY-KERNEL:SEARCH" exit then
   s s" parse-name" STR:=CI if s" WASM-SOURCE:PARSE-NAME" exit then
   s s" drop" STR:=CI if s" WKWORDS:DROP-CELL" exit then
   s s" 2drop" STR:=CI if s" WKWORDS:DROP-TWO" exit then
   s s" dup" STR:=CI if s" WKWORDS:DUP-CELL" exit then
   s s" swap" STR:=CI if s" WKWORDS:SWAP-CELLS" exit then
   s s" rot" STR:=CI if s" WKWORDS:ROT-CELLS" exit then
   s s" over" STR:=CI if s" WKWORDS:OVER-CELL" exit then
   s s" =" STR:=CI if s" WKWORDS:EQ-CELL" exit then
   s s" 0=" STR:=CI if s" WKWORDS:ZERO-CELL" exit then
   s s" and" STR:=CI if s" WKWORDS:AND-CELL" exit then
   s s" xor" STR:=CI if s" WKWORDS:XOR-CELL" exit then
   s s" *" STR:=CI if s" WKWORDS:MUL-CELL" exit then
   s s" @" STR:=CI if s" WKWORDS:FETCH-CELL" exit then
   s s" c@" STR:=CI if s" WKWORDS:FETCH-BYTE" exit then
   s s" ." STR:=CI if s" WKWORDS:DOT" exit then
   s s" .s" STR:=CI if s" WKWORDS:DOT-S" exit then
   s s" u." STR:=CI if s" WKWORDS:U-DOT" exit then
   s s" f." STR:=CI if s" WKWORDS:F-DOT" exit then
   s s" fdrop" STR:=CI if s" WKWORDS:F-DROP" exit then
   s s" fdup" STR:=CI if s" WKWORDS:F-DUP" exit then
   s s" type" STR:=CI if s" WKWORDS:TYPE-BYTES" exit then
   s s" cr" STR:=CI if s" WKWORDS:NEWLINE" exit then
   s s" space" STR:=CI if s" WKWORDS:BLANK" exit then
   s s" negate" STR:=CI if s" WKWORDS:NEG" exit then
   s s" abs" STR:=CI if s" WKWORDS:ABSOLUTE" exit then
   s s" min" STR:=CI if s" WKWORDS:MINIMUM" exit then
   s s" max" STR:=CI if s" WKWORDS:MAXIMUM" exit then
   s s" /mod" STR:=CI if s" WKWORDS:DIVREM" exit then
   s s" 0<" STR:=CI if s" WKWORDS:ZERO-NEG?" exit then
   s s" 0<>" STR:=CI if s" WKWORDS:NONZERO?" exit then
   s s" true" STR:=CI if s" WKWORDS:YES" exit then
   s s" false" STR:=CI if s" WKWORDS:NO" exit then
   s s" NULL-PTR" STR:=CI if s" WKWORDS:NIL" exit then
   s s" data-base" STR:=CI if s" WKWORDS:DATA-START" exit then
   s s" page-bytes" STR:=CI if s" WKWORDS:PAGE" exit then
   s s" map-align" STR:=CI if s" WKWORDS:PAGE" exit then
   s s" +!" STR:=CI if s" WKWORDS:ADD-STORE" exit then
   s s" sha256-blocks" STR:=CI if s" WKWORDS:SHA-BLOCKS" exit then
   s s" fma" STR:=CI if s" WKWORDS:FMA" exit then
   s" " ;

;package
