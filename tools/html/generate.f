\ generate.f - writes the HTML reader's two tables, src/lib/html/entities.bin
\ and recovery.bin, from data/html/. Every number is little-endian.
\
\ entities.bin is the trie of entities.json's names without their `&`: the
\ node count and the edge count, 4 bytes each, the nodes, the edges, then the
\ references' UTF-8 texts, each text once. A node is two words of 4 bytes: its
\ first edge's index and edge count, its text's offset and length, the second
\ number in the high byte. An edge is one such word: the child's number and the
\ byte that leads to it. The root is node 0, and the others are numbered as the
\ names, in byte order, first reach them, so a node's edges stand in byte order.
\
\ recovery.bin is recovery.json's tags by ID: the count of IDs in 4 bytes, an
\ entry of 12 bytes for each, the closing matrix, then the names. ID 0 is any
\ unknown tag, and the known ones are numbered by their names' FNV-1a hashes.
\ An entry is the hash in 4 bytes, the name's offset in 2, and its length, its
\ priority's rank, its voidness, its kind and its traits in 1 each. The kinds
\ are 0 ordinary, as an unknown tag is, 1 formatting, 2 block, 3 cell and 4
\ raw. The traits are 1 for a tag of `reconstruct`, 2 for one of
\ `table_context` and 4 for one of `table_part`. The matrix holds 1 at row r
\ and column c where a start tag of ID c closes an open element of ID r.

require src/core/exit-status.f
require src/lib/prelude.f
require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/sort.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/codegen.f
require src/lib/adt/option.f
require src/lib/json/value.f

package GENERATE

private

STRUCTURE node DERIVE addr
   FIELD byte n                      \ the byte that leads to it, the root's -1
   FIELD first n                     \ its first child, 0 for none
   FIELD last n                      \ its last child, 0 for none
   FIELD next n                      \ its parent's next child, 0 for none
   FIELD text option<JSON:value>     \ the reference's, where a name ends
;STRUCTURE

STRUCTURE tag DERIVE addr
   FIELD name JSON:value
   FIELD info JSON:value
   FIELD key n                       \ its name's hash
;STRUCTURE

64 constant SHA256-HEX-LENGTH
create INPUT-DIGEST SHA256-HEX-LENGTH allot
create DIGEST-CTX SHA256-FILE-CTX-BYTES allot

TYPED-VARIABLE NODES ^VEC:vector<node>
\ Each distinct text's offset and length in TEXTS, as a node holds them.
TYPED-VARIABLE TEXT-WORDS ^VEC:vector<n>
TYPED-VARIABLE TAGS ^VEC:vector<tag>
\ The index in TAGS of each known ID less 1.
TYPED-VARIABLE ORDER ^VEC:vector<n>

CODEGEN:BUFFER RECORDS
CODEGEN:BUFFER EDGES
CODEGEN:BUFFER TEXTS
CODEGEN:BUFFER NAMES
CODEGEN:BUFFER OUTPUT

: STOP ( str -- )
   EXIT-STATUS:DATAERR die ;

: ENTITIES-INPUT$ ( -- str )
   s" data/html/entities.json" ;

: ENTITIES-DIGEST$ ( -- str )
   s" d741d877ac77c4194c4ad526b5b4a19aef8dfe411ab840a466891cdbb9f362e6" ;

: RECOVERY-INPUT$ ( -- str )
   s" data/html/recovery.json" ;

: CHECK-DIGEST ( str str -- ) {: path:str want:str :}
   DIGEST-CTX path INPUT-DIGEST SHA256-FILE-HEX-IN 0=
   INPUT-DIGEST SHA256-HEX-LENGTH >str want STR:= and 0= if
      s" data/html/entities.json's SHA-256 is not the pinned one: restore the file"
      STOP
   then ;

\ The parsed file, whose text the process keeps.
: INPUT ( str -- JSON:value ) {: path:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: text:^ :}
   path text FS:READ-FILE+ 0= if
      s" a file of data/html/ is missing" STOP
   then
   text VEC:BYTES JSON:PARSE ;

\ ---- numbers ------------------------------------------------------------------

: SIZE ( ^n -- n )
   CODEGEN:CONTENTS STR:LEN ;

: CHECK-FIT ( n n -- ) {: v:n bits:n :}
   v bits rshift 0<> if
      s" an HTML table's number is too wide for its field" STOP
   then ;

: PUT ( n n ^n -- ) {: v:n bytes:n out:^ :}
   v bytes 8 * CHECK-FIT
   bytes 0 ?do
      v i 8 * rshift $FF and out CODEGEN:APPEND-BYTE
   loop ;

\ low in the low 24 bits, high in the high byte.
: PACKED ( n n -- n ) {: low:n high:n :}
   low 24 CHECK-FIT  high 8 CHECK-FIT
   high 24 lshift low or ;

\ ---- the trie of names ---------------------------------------------------------

: NODE ( n -- ^node ) {: at:n :}
   NODES @ at VEC:AT ;

: NODE+ ( n -- n ) {: byte:n :}
   NODES @ VEC:COUNT
   byte 0 0 0 OPTION:NONE NODE-MAKE NODES @ VEC:PUSH ! ;

: CHILD+ ( n n -- n ) {: up:n byte:n :}
   byte NODE+ {: at:n :}
   up NODE NODE-LAST @ {: last:n :}
   at last 0= if up NODE NODE-FIRST else last NODE NODE-NEXT then !
   at up NODE NODE-LAST !
   at ;

\ The names come in byte order, so only up's last child can hold the byte.
: CHILD ( n n -- n ) {: up:n byte:n :}
   up NODE NODE-LAST @ {: last:n :}
   last NODE NODE-BYTE @ {: held:n :}
   held byte > if s" data/html/entities.json's names are not in byte order" STOP then
   held byte = if last else up byte CHILD+ then ;

: ADD-NAME ( str JSON:value -- ) {: name:str info :}
   0 name STR:LEN 1 ?do name STR:DATA i + c@ CHILD loop {: at:n :}
   info s" characters" JSON:GET OPTION:SOME at NODE NODE-TEXT ! ;

: ADD-REFERENCE ( JSON:value JSON:value -- ) {: name info :}
   name [: info ADD-NAME ;] JSON:WITH-STRING ;

: TEXT-AT ( n -- str ) {: word:n :}
   TEXTS CODEGEN:CONTENTS word $FFFFFF and word 24 rshift STR:SLICE ;

: TEXT-WORD ( str -- n ) {: s:str :}
   TEXT-WORDS @ VEC:COUNT 0 ?do
      TEXT-WORDS @ i VEC:AT @ {: word:n :}
      word TEXT-AT s STR:= if word unloop exit then
   loop
   TEXTS SIZE s STR:LEN PACKED {: new:n :}
   s TEXTS CODEGEN:APPEND-STRING
   new TEXT-WORDS @ VEC:PUSH !
   new ;

: NODE-TEXT-WORD ( n -- n )
   NODE NODE-TEXT @ MATCH option
      none OF s" " TEXT-WORD ENDOF
      some OF [: TEXT-WORD ;] JSON:WITH-STRING ENDOF
   ;MATCH ;

: EDGE-COUNT ( -- n )
   EDGES SIZE 4 / ;

: PUT-EDGES ( n -- )
   NODE NODE-FIRST @ begin dup 0<> while
      {: at:n :}
      at at NODE NODE-BYTE @ PACKED 4 EDGES PUT
      at NODE NODE-NEXT @
   repeat drop ;

: PUT-NODE ( n -- ) {: at:n :}
   EDGE-COUNT {: first:n :}
   at PUT-EDGES
   first EDGE-COUNT first - PACKED 4 RECORDS PUT
   at NODE-TEXT-WORD 4 RECORDS PUT ;

: CLEAR-ENTITIES ( -- )
   HEAP:ALLOCATOR 0 [type] node VEC:NEW NODES !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW TEXT-WORDS !
   RECORDS CODEGEN:RESET  EDGES CODEGEN:RESET
   TEXTS CODEGEN:RESET  OUTPUT CODEGEN:RESET ;

\ ---- the tags ------------------------------------------------------------------

: FNV-1A ( str -- n ) {: s:str :}
   2166136261 s STR:LEN 0 ?do
      s STR:DATA i + c@ xor 16777619 * $FFFFFFFF and
   loop ;

: ADD-TAG ( JSON:value JSON:value -- ) {: name info :}
   TAGS @ VEC:COUNT ORDER @ VEC:PUSH !
   name info name [: FNV-1A ;] JSON:WITH-STRING TAG-MAKE TAGS @ VEC:PUSH ! ;

: KEY-AT ( n -- n ) {: at:n :}
   TAGS @ at VEC:AT TAG-KEY @ ;

: BEFORE? ( n n -- bool ) {: a:n b:n :}
   a KEY-AT b KEY-AT < ;

: IDS ( -- n )
   ORDER @ VEC:COUNT 1+ ;

: TAG ( n -- ^tag ) {: id:n :}
   TAGS @ ORDER @ id 1- VEC:AT @ VEC:AT ;

\ The reader finds a tag by its hash alone, so no two may share one.
: CHECK-HASHES ( -- )
   IDS 2 ?do
      i TAG TAG-KEY @ i 1- TAG TAG-KEY @ = if
         s" two tags of data/html/recovery.json have one hash" STOP
      then
   loop ;

: NUMBER-TAGS ( -- )
   ORDER @ 0 VEC:AT ORDER @ VEC:COUNT
   [: BEFORE? ;] SORT:SORT!
   CHECK-HASHES ;

: ID ( str -- n ) {: name:str :}
   IDS 1 ?do
      i TAG TAG-NAME @ name JSON:STRING= if i unloop exit then
   loop
   s" data/html/recovery.json names a tag it does not list" STOP ;

: PRIORITY ( JSON:value -- n )
   s" priority" JSON:FIND MATCH option
      none OF 100 ENDOF
      some OF JSON:>N ENDOF
   ;MATCH ;

: RANK ( n -- n )
   case
      100 of 0 endof  150 of 1 endof  160 of 2 endof  170 of 3 endof
      180 of 4 endof  190 of 5 endof  200 of 6 endof  220 of 7 endof
      s" data/html/recovery.json holds a priority without a rank" STOP
   endcase ;

: KIND ( str -- n ) {: kind:str :}
   kind s" ordinary" STR:= if 0 exit then
   kind s" formatting" STR:= if 1 exit then
   kind s" block" STR:= if 2 exit then
   kind s" cell" STR:= if 3 exit then
   kind s" raw" STR:= if 4 exit then
   s" data/html/recovery.json holds an unknown kind" STOP ;

: PUT-NAME ( str -- ) {: name:str :}
   NAMES SIZE 2 OUTPUT PUT
   name STR:LEN 1 OUTPUT PUT
   name NAMES CODEGEN:APPEND-STRING ;

: PUT-TAG ( n -- )
   TAG @ TAG-UNMAKE {: name info hash:n :}
   hash 4 OUTPUT PUT
   name [: PUT-NAME ;] JSON:WITH-STRING
   info PRIORITY RANK 1 OUTPUT PUT
   info s" void" JSON:GET JSON:>N 1 OUTPUT PUT
   info s" kind" JSON:GET [: KIND ;] JSON:WITH-STRING 1 OUTPUT PUT
   0 2 OUTPUT PUT ;

\ Adds the trait to the entry of the tag named so.
: PUT-TRAIT ( JSON:value n -- ) {: name trait:n :}
   name [: ID ;] JSON:WITH-STRING 12 * 4 + 10 +
   OUTPUT CODEGEN:CONTENTS STR:DATA + {: at:^ :}
   at c@ trait or >U8 at c! ;

: PUT-TRAITS ( JSON:value str n -- ) {: doc name:str trait:n :}
   doc name JSON:GET [: trait PUT-TRAIT ;] JSON:EACH ;

: ZEROS ( n -- )
   0 ?do 0 OUTPUT CODEGEN:APPEND-BYTE loop ;

: MEMBER-ID ( JSON:value str -- n )
   JSON:AT MATCH option
      none OF s" a pair in data/html/recovery.json lacks a tag" STOP ENDOF
      some OF [: ID ;] JSON:WITH-STRING ENDOF
   ;MATCH ;

\ The matrix starts at offset at of the output.
: PUT-PAIR ( JSON:value n -- ) {: pair at:n :}
   pair s" /0" MEMBER-ID IDS * pair s" /1" MEMBER-ID + {: cell:n :}
   1 OUTPUT CODEGEN:CONTENTS STR:DATA at + cell + c! ;

: PUT-MATRIX ( JSON:value -- ) {: pairs :}
   OUTPUT SIZE {: at:n :}
   IDS IDS * ZEROS
   pairs [: at PUT-PAIR ;] JSON:EACH ;

: CLEAR-RECOVERY ( -- )
   HEAP:ALLOCATOR 0 [type] tag VEC:NEW TAGS !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW ORDER !
   NAMES CODEGEN:RESET  OUTPUT CODEGEN:RESET ;

public

\ A table's bytes last until the next RENDER-ENTITIES or RENDER-RECOVERY.
: RENDER-ENTITIES ( -- str )
   ENTITIES-INPUT$ ENTITIES-DIGEST$ CHECK-DIGEST
   CLEAR-ENTITIES
   -1 NODE+ drop
   ENTITIES-INPUT$ INPUT [: ADD-REFERENCE ;] JSON:EACH-MEMBER
   NODES @ VEC:COUNT 0 ?do i PUT-NODE loop
   NODES @ VEC:COUNT 4 OUTPUT PUT
   EDGE-COUNT 4 OUTPUT PUT
   RECORDS CODEGEN:CONTENTS OUTPUT CODEGEN:APPEND-STRING
   EDGES CODEGEN:CONTENTS OUTPUT CODEGEN:APPEND-STRING
   TEXTS CODEGEN:CONTENTS OUTPUT CODEGEN:APPEND-STRING
   OUTPUT CODEGEN:CONTENTS ;

: RENDER-RECOVERY ( -- str )
   CLEAR-RECOVERY
   RECOVERY-INPUT$ INPUT {: doc :}
   doc s" tags" JSON:GET [: ADD-TAG ;] JSON:EACH-MEMBER
   NUMBER-TAGS
   IDS 4 OUTPUT PUT
   12 ZEROS
   IDS 1 ?do i PUT-TAG loop
   doc s" reconstruct" 1 PUT-TRAITS
   doc s" table_context" 2 PUT-TRAITS
   doc s" table_part" 4 PUT-TRAITS
   doc s" start_close" JSON:GET PUT-MATRIX
   NAMES CODEGEN:CONTENTS OUTPUT CODEGEN:APPEND-STRING
   OUTPUT CODEGEN:CONTENTS ;

: WRITE-PINNED ( -- )
   s" src/lib/html/entities.bin" RENDER-ENTITIES FS:ATOMIC-WRITE-FILE
   s" src/lib/html/recovery.bin" RENDER-RECOVERY FS:ATOMIC-WRITE-FILE ;

;package
