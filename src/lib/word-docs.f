\ word-docs.f - package WORD-DOCS: the words a Habu source text defines, each
\ with its package, section, stack effect and the comment above it, read through
\ the shared lexer (src/lib/source-lex.f, package LINT-LEX).
\ STORAGE CLASS. PROCESS-WIDE: one record set for the image.
\ A record number runs from 0 to COUNT - 1; nothing checks it.

\ Each record is one bump allocation from chunks of CHUNK-BYTES, larger for a
\ larger record, that RESET releases together; answered spans stay valid until
\ RESET. FILE keeps no address of its text and releases the lexer's tables.

require src/lib/error.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/source-lex.f

\ LINT-LEX stays qualified: its COUNT, SOURCE and WORD collide with globals.
package WORD-DOCS
public

-9570 constant E-FIRST
-9579 constant E-LAST
-9570 s" the lexer rejected the text, or a definer has no name" ERROR:CODE E-SOURCE

private

$10000 constant CHUNK-BYTES
5 constant HEAD-CELLS       \ a record's header: four text lengths, then flags
4 constant FLAGS-CELL
1 constant PUBLIC-BIT
2 constant EXPORT-BIT
40 constant LPAREN
58 constant COLON-BYTE
92 constant BACKSLASH

\ Each record in source order, and each chunk, whose first cell holds its
\ length; each vector is none while it is not made.
TYPED-VARIABLE RECS nullable<VEC:vector<^u8>>
TYPED-VARIABLE CHUNKS nullable<VEC:vector<^u8>>
TYPED-VARIABLE CHUNK nullable<u8>         \ the chunk records are taken from
variable USED                                 \ bytes of CHUNK taken
variable ROOM                                 \ CHUNK's length

\ The text FILE reads, the open package's name in it and the part open in
\ that package; each is empty while there is none.
TYPED-VARIABLE SRC str
TYPED-VARIABLE PKG str
TYPED-VARIABLE PART str
variable PUB                                  \ the open section is public
variable IN-GLOBAL                            \ the open section is `global`

: CELL! ( n ^u8 -- )
   CELL-VIEW ! ;

: CELL@ ( ^u8 -- n )
   CELL-VIEW @ ;

\ The vector c holds, made when it holds none.
: VECTOR ( ^nullable<VEC:vector<^u8>> -- ^VEC:vector<^u8> )
   {: c:^ :}
   c @ MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] ^u8 VEC:NEW dup NULLABLE:SOME c ! ENDOF
      some OF ENDOF
   ;MATCH ;

: DROP-VECTOR ( ^nullable<VEC:vector<^u8>> -- )
   {: c:^ :}
   c @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE c ! ;

: RELEASE-CHUNK ( ^u8 -- ) {: base:^ :}
   base base CELL@ MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

: RELEASE-CHUNKS ( -- )
   CHUNKS @ MATCH nullable
      none OF ENDOF
      some OF {: v:^ :}
         v VEC:COUNT 0 ?do v i VEC:AT @ RELEASE-CHUNK loop
      ENDOF
   ;MATCH ;

: ALIGNED ( n -- n )
   CELL 1- + CELL negate and ;

\ Map a chunk with room for n bytes past its length cell and take from it.
: NEW-CHUNK ( n -- ^u8 ) {: need:n :}
   need CELL + CHUNK-BYTES max {: len:n :}
   len MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop {: base:^ :}
   base CHUNKS VECTOR VEC:PUSH !
   len base CELL!
   base NULLABLE:SOME CHUNK !
   CELL USED !
   len ROOM !
   base ;

\ The chunk with room for n more bytes, made when there is none or it is full.
: CURRENT ( n -- ^u8 ) {: need:n :}
   CHUNK @ MATCH nullable
      none OF need NEW-CHUNK ENDOF
      some OF ROOM @ USED @ ALIGNED - need < if drop need NEW-CHUNK then ENDOF
   ;MATCH ;

\ n bytes at a cell boundary, which stay in place until RESET.
: TAKE ( n -- ^u8 ) {: need:n :}
   need CURRENT {: base:^ :}
   USED @ ALIGNED {: at:n :}
   at need + USED !
   base at + ;

: SRC@ ( -- ^u8 )
   SRC @ STR:DATA ;

: BYTE ( n -- n )
   SRC@ + c@ ;

: LINE-START ( n -- n )
   begin dup 0 > if dup 1- BYTE STR:LF <> else false then while 1- repeat ;

\ The newline that ends the line holding byte i, or the text's end.
: LINE-END ( n -- n )
   begin dup SRC @ STR:LEN < if dup BYTE STR:LF <> else false then while 1+ repeat ;

\ The first byte in [i, e) that ends no token, or e.
: INK ( n n -- n ) {: e:n :}
   begin dup e < if dup BYTE LINT-LEX:ENGINE-DELIM? else false then while 1+ repeat ;

\ The byte past token k; a string literal's span ends before its payload.
: PAST ( n -- n ) {: k:n :}
   k LINT-LEX:LITERAL? if
      k LINT-LEX:CONTENT dup STR:LEN swap STR:DATA + 1+
   else
      k LINT-LEX:TOKEN dup STR:LEN swap STR:DATA +
   then
   SRC@ - ;

\ Between two tokens the text holds only delimiters and `\` comments, so a
\ whole line in that gap whose first byte past its delimiters is `\` is a
\ comment line.

\ The line above the line that starts at s lies past byte floor and is a
\ comment line.
: NOTE-ABOVE? ( n n -- bool ) {: s:n floor:n :}
   s 0= if false exit then
   s 1- LINE-START {: p:n :}
   p floor < if false exit then
   p s 1- INK {: i:n :}
   i s 1- < if i BYTE BACKSLASH = exit then
   false ;

\ The first comment line of the run that ends above the line that starts at s,
\ or s when there is none.
: NOTES-START ( n n -- n ) {: floor:n :}
   begin dup floor NOTE-ABOVE? while 1- LINE-START repeat ;

: SKIP-SPACE ( n n -- n ) {: e:n :}
   dup e < if dup BYTE STR:SPACE = if 1+ then then ;

\ The text of the comment line that starts at s, and the next line's start.
: NOTE ( n -- str n ) {: s:n :}
   s LINE-END {: e:n :}
   s e INK 1+ e SKIP-SPACE {: t:n :}
   SRC@ t + e t - >str STR:RTRIM
   e 1+ ;

: NOTES-LEN ( n n -- n ) {: top:n stop:n :}
   top stop >= if 0 exit then
   -1 top
   begin dup stop < while
      NOTE {: line:str next:n :}
      line STR:LEN + 1+ next
   repeat drop ;

\ Copy them to dst, a newline before each line but the run's first, as
\ NOTES-LEN counts them.
: NOTES-COPY ( ^u8 n n -- ) {: dst:^ top:n stop:n :}
   dst top
   begin dup stop < while
      dup top <> {: later:bool :}
      NOTE {: line:str next:n :}
      later if STR:LF over c! 1+ then
      line STR:DATA over line STR:LEN BYTE-COPY line STR:LEN +
      next
   repeat 2drop ;

: REC ( n -- ^u8 )
   {: k:n :}
   RECS VECTOR k VEC:AT @ ;

: FIELD@ ( n n -- n ) {: k:n f:n :}
   k REC f cells + CELL@ ;

\ Text field f of record k: package 0, name 1, effect 2, comment 3.
: TEXT$ ( n n -- str ) {: k:n f:n :}
   k REC HEAD-CELLS cells +
   f 0 ?do k i FIELD@ + loop
   k f FIELD@ >str ;

: FLAG? ( n n -- bool ) {: k:n bit:n :}
   k FLAGS-CELL FIELD@ bit and 0<> ;

\ The open package's path, as the engine names its entry: PKG, or PKG:PART.
: PATH-U ( -- n )
   IN-GLOBAL @ if 0 exit then
   PART @ STR:LEN 0= if PKG @ STR:LEN exit then
   PKG @ STR:LEN 1+ PART @ STR:LEN + ;

: PATH-COPY ( ^u8 -- ) {: t:^ :}
   PATH-U 0= if exit then
   PKG @ PART @ {: pkg:str part:str :}
   pkg STR:DATA t pkg STR:LEN BYTE-COPY
   part STR:LEN 0= if exit then
   COLON-BYTE t pkg STR:LEN + c!
   part STR:DATA t pkg STR:LEN 1+ + part STR:LEN BYTE-COPY ;

: SECTION ( -- n )
   PUB @ if PUBLIC-BIT else 0 then ;

\ true opens the public section, false the private one.
: SECTION! ( bool -- )
   PUB !  false IN-GLOBAL ! ;

: ADD ( n str str n -- )
   {: k:n s:str e:str flags:n :}
   k LINT-LEX:BYTE@ LINE-START {: stop:n :}
   k 0= if 0 else k 1- PAST then {: floor:n :}
   stop floor NOTES-START {: top:n :}
   top stop NOTES-LEN {: cu:n :}
   PATH-U {: pu:n :}
   pu s STR:LEN + e STR:LEN + cu + {: tu:n :}
   HEAD-CELLS cells tu + TAKE {: r:^ :}
   pu r CELL!
   s STR:LEN r CELL + CELL!
   e STR:LEN r 2 cells + CELL!
   cu r 3 cells + CELL!
   flags r FLAGS-CELL cells + CELL!
   r HEAD-CELLS cells + {: t:^ :}
   t PATH-COPY
   s STR:DATA t pu + s STR:LEN BYTE-COPY
   e STR:DATA t pu + s STR:LEN + e STR:LEN BYTE-COPY
   t pu + s STR:LEN + e STR:LEN + top stop NOTES-COPY
   r RECS VECTOR VEC:PUSH ! ;

: LEXED ( -- )
   LINT-LEX:ERROR? if E-SOURCE throw then ;

\ Token k parses the token after it as a name; that token's index.
: NAMED ( n -- n ) {: k:n :}
   k LINT-LEX:OPERAND LEXED
   k 1+ LINT-LEX:COUNT >= if E-SOURCE throw then
   k 1+ ;

: NO-TEXT ( -- str )
   SRC@ 0 >str ;

\ The effect after name token j: a `( ... )` comment that is the next token,
\ on its line or a later one, with no `\` comment between. The lexer drops `\`
\ comments, and only delimiters and them lie between tokens, so a byte in that
\ gap that ends no token starts one.
: EFFECT ( n -- str ) {: j:n :}
   j 1+ {: c:n :}
   c LINT-LEX:COUNT >= if NO-TEXT exit then
   c LINT-LEX:KIND@ LINT-LEX:COMMENT <> if NO-TEXT exit then
   c LINT-LEX:TOKEN STR:DATA c@ LPAREN <> if NO-TEXT exit then
   c LINT-LEX:BYTE@ {: e:n :}
   j PAST e INK e <> if NO-TEXT exit then
   c LINT-LEX:CONTENT STR:TRIM ;

: COLON ( n -- ) {: k:n :}
   k NAMED {: j:n :}
   k j LINT-LEX:TOKEN j EFFECT SECTION ADD ;

: EXPORT-AT ( n -- ) {: k:n :}
   k NAMED {: j:n :}
   k j LINT-LEX:TOKEN NO-TEXT SECTION EXPORT-BIT or ADD ;

\ `package` inside a package opens a part of it; the part's `;package` returns
\ to the package's private section.
: OPEN-PKG ( n -- )
   NAMED LINT-LEX:TOKEN
   PKG @ STR:LEN 0= if PKG ! else PART ! then
   false SECTION! ;

: CLOSE-PKG ( -- )
   PART @ STR:LEN 0= if s" " PKG ! else s" " PART ! then
   false SECTION! ;

: STEP ( n -- ) {: k:n :}
   k LINT-LEX:KIND@ LINT-LEX:WORD <> if exit then
   k LINT-LEX:OPERAND? if exit then
   k LINT-LEX:TOKEN {: t:str :}
   t s" :" STR:= if k COLON exit then
   t s" package" STR:=CI if k OPEN-PKG exit then
   PKG @ STR:LEN 0= if exit then
   t s" ;package" STR:=CI if CLOSE-PKG exit then
   t s" public" STR:=CI if true SECTION! exit then
   t s" private" STR:=CI if false SECTION! exit then
   t s" global" STR:=CI if false PUB !  true IN-GLOBAL ! exit then
   t s" EXPORT" STR:=CI if k EXPORT-AT then ;

: READ-ALL ( -- )
   SRC @ LINT-LEX:SOURCE LEXED
   0 begin dup LINT-LEX:COUNT < while dup STEP 1+ repeat drop ;

: FORGET-TEXT ( -- )
   s" " SRC !  s" " PKG !  s" " PART !
   LINT-LEX:RELEASE ;

public

\ Appends a record per `: NAME`, and per `EXPORT NAME` in a package, in source
\ order; a lexer rejection or an unnamed definer throws E-SOURCE, records kept.
: FILE ( str -- ) {: s:str :}
   s SRC !  s" " PKG !  s" " PART !  false SECTION!
   [: READ-ALL ;] [: FORGET-TEXT ;] finally ;

\ Drops every record and releases their storage.
: RESET ( -- )
   RELEASE-CHUNKS
   CHUNKS DROP-VECTOR
   RECS DROP-VECTOR
   NULLABLE:NONE CHUNK !
   0 ROOM !
   0 USED ! ;

\ Empty at top level; `A:B` inside part B of A.
: PACKAGE$ ( n -- str )
   0 TEXT$ ;

\ For EXPORT, its operand as written (`MAKI-SKETCH:XY`), whose tail the package
\ publishes.
: NAME$ ( n -- str )
   1 TEXT$ ;

\ The trimmed body of the `( ... )` comment EFFECT finds after the name, as the
\ checker reads a declared effect; empty without one, and for EXPORT.
: EFFECT$ ( n -- str )
   2 TEXT$ ;

\ The whole `\` comment lines that end on the line above the definition, each
\ without its `\` and one space after it and trimmed at its end, joined by
\ newlines; a blank line or code ends them. Empty without one.
: COMMENT$ ( n -- str )
   3 TEXT$ ;

: PUBLIC? ( n -- bool )
   PUBLIC-BIT FLAG? ;

: EXPORT? ( n -- bool )
   EXPORT-BIT FLAG? ;

\ Defined last: inside this package a bare COUNT is this word from here on.
: COUNT ( -- n )
   RECS @ MATCH nullable
      none OF 0 ENDOF
      some OF VEC:COUNT ENDOF
   ;MATCH ;

;package
