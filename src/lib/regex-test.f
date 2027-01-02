\ regex-test.f - patterns through REGEX:COMPILE, REGEX:MATCH? and
\ REGEX:WHOLE?: the ones consumers state, written as their JSON strings
\ decode, the dialect's parts beyond ASCII, case ignored under `(?i:`, drawn
\ patterns against a model, the time bound, a nesting too deep to recurse
\ through, each rejected construct's text, matches of a whole text and a
\ halt that ends a task inside a search.
\ Run: bin/hb --load src/lib/regex-test.f

require src/lib/error.f
require src/lib/test/assert.f
require src/lib/arena.f
require src/lib/reason.f
require src/lib/regex.f
require src/lib/allocator.f
require src/lib/span.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/task.f
require src/lib/adt/result.f
require src/lib/test/wait.f

package REGEX-TEST

: RUN-IN ( str str ^ARENA:arena -- bool )
   {: p:str t:str a:^ :}
   p a REGEX:COMPILE {: re :}
   t re REGEX:MATCH? ;

\ Whether the pattern matches the text.
: MATCHES? ( str str -- bool ) [: RUN-IN ;] ARENA:WITH ;

: YES ( str str -- ) MATCHES? TTRUE ;
: NO ( str str -- ) MATCHES? TFALSE ;

: RUN-WHOLE ( str str ^ARENA:arena -- bool )
   {: p:str t:str a:^ :}
   p a REGEX:COMPILE {: re :}
   t re REGEX:WHOLE? ;

\ Whether the pattern matches the whole text.
: WHOLE? ( str str -- bool ) [: RUN-WHOLE ;] ARENA:WITH ;

: ALL ( str str -- ) WHOLE? TTRUE ;
: PART ( str str -- ) WHOLE? TFALSE ;

: COMPILE-ONLY ( str -- )
   [: REGEX:COMPILE drop ;] ARENA:WITH ;

\ The pattern is rejected with exactly the text given.
: REJECTS ( str str -- ) {: p:str w:str :}
   [: p COMPILE-ONLY ;] REGEX:E-PATTERN TTHROWSQ
   REGEX:E-PATTERN REASON:TEXT$ w T$=
   REASON:RELEASE ;

: MAKI ( -- )
   s" Maki's tool patterns" T-LABEL
   s" ^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$"
   dup s" 123e4567-e89b-12d3-a456-426614174000" YES
   s" 123e4567-e89b-12d3-a456-42661417400" NO
   s" ^[0-9a-f]{32}$"
   dup s" 0123456789abcdef0123456789abcdef" YES
   s" 0123456789abcdef0123456789abcdeF" NO
   s" ^[^\u0000]*$" dup s" project" YES S\" pro\x00ject" NO
   s" ^[a-z0-9][a-z0-9-]*$" dup s" my-project1" YES s" -lead" NO
   s" ^[^/]+$" dup s" file.txt" YES s" dir/file.txt" NO
   s" ^[0-9a-f]{64}$"
   dup s" 0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
   YES
   s" 0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcde"
   NO
   s" \S" dup s"  x " YES S\"  \t\n " NO ;

\ Maki's name rule: not empty or only white space, the class spelling it
\ in `\t-\r` and `\u` escapes.
: MAKI-NAME$ ( -- str )
   s" ^[^\u0000]*[^\u0000\t-\r \u0085\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000][^\u0000]*$" ;

: MAKI-NAME ( -- )
   s" Maki's file name, a class of white space escapes" T-LABEL
   MAKI-NAME$ s"  a " YES
   MAKI-NAME$ S\"  \xE3\x80\x80 " NO ;

: ZEN ( -- )
   s" Zen's date and digest patterns" T-LABEL
   s" ^[0-9]{4}(-(0[1-9]|1[0-2])(-(0[1-9]|[12][0-9]|3[01]))?)?$"
   dup s" 2026-11-17" YES s" 2026-13" NO
   s" ^[0-9a-f]{64}$"
   dup s" 89abcdef0123456789abcdef0123456789abcdef0123456789abcdef01234567"
   YES
   s" 89abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456" NO ;

: DIALECT ( -- )
   s" `.` past CR and U+2028, a pair escape, a class of two-byte ranges"
   T-LABEL
   s" a.c" dup S\" a\rc" NO S\" a\xE2\x80\xA8c" NO
   s" ^\uD83D\uDE00$" dup S\" \xF0\x9F\x98\x80" YES s" a" NO
   s" ^[α-ω]+$" dup s" λογος" YES s" Λ" NO
   s" ^[a-zb]$" s" x" YES ;

\ The model maps offsets a node may start at to those it may end at, a bit
\ each; a match ends anywhere from any start, a whole one at the end from 0.
0 constant CHAR-KIND
1 constant ANY-KIND
2 constant CLASS-KIND
3 constant CAT-KIND
4 constant ALT-KIND
5 constant STAR-KIND
6 constant PLUS-KIND
7 constant OPT-KIND
8 constant COUNT-KIND
9 constant START-KIND
10 constant END-KIND
11 constant KIND-COUNT

4 constant MOST-DEPTH
32 constant MOST-NODES                   \ a tree MOST-DEPTH deep, binary
10 constant MOST-TEXT
1000 constant PROPERTY-CASES
create KINDS MOST-NODES cells allot
create LEFTS MOST-NODES cells allot
create RIGHTS MOST-NODES cells allot
\ A char, a class's bits for `a` `b` `c`, or a least count.
create XS MOST-NODES cells allot
create YS MOST-NODES cells allot   \ a most count, -1 for none
create FLAGS MOST-NODES cells allot  \ lazy, negated or capturing
variable NODES
create TEXT MOST-TEXT allot
variable TEXT-LEN
TYPED-VARIABLE PATTERN ^VEC:vector<u8>
TYPED-VARIABLE PROPERTY-RUN PROP:config

: KIND@ ( n -- n ) cells KINDS + @ ;
: LEFT@ ( n -- n ) cells LEFTS + @ ;
: RIGHT@ ( n -- n ) cells RIGHTS + @ ;
: X@ ( n -- n ) cells XS + @ ;
: Y@ ( n -- n ) cells YS + @ ;
: FLAG@ ( n -- n ) cells FLAGS + @ ;
: X! ( n n -- ) cells XS + ! ;
: Y! ( n n -- ) cells YS + ! ;
: FLAG! ( n n -- ) cells FLAGS + ! ;

: NODE ( n n n -- n )
   {: kind:n l:n r:n :}
   NODES @ {: k:n :}
   kind k cells KINDS + !  l k cells LEFTS + !  r k cells RIGHTS + !
   0 k X!  0 k Y!  0 k FLAG!
   1 NODES +!  k ;

: LEAF ( n -- n )
   {: kind:n :}
   kind -1 -1 NODE {: k:n :}
   kind CHAR-KIND = if 3 PROP:RND% [char] a + k X! then
   kind CLASS-KIND = if 7 PROP:RND% 1+ k X!  2 PROP:RND% k FLAG! then
   k ;

: COUNTED ( n -- )
   {: k:n :}
   3 PROP:RND% {: least:n :}
   least k X!
   4 PROP:RND% {: more:n :}
   more 3 = if -1 else least more + then k Y! ;

: GEN ( n -- n )
   {: depth:n :}
   depth 0= if CHAR-KIND LEAF exit then
   KIND-COUNT PROP:RND% {: kind:n :}
   kind CLASS-KIND <= if kind LEAF exit then
   kind START-KIND >= if kind -1 -1 NODE exit then
   depth 1- RECURSE {: l:n :}
   kind CAT-KIND = kind ALT-KIND = or if
      depth 1- RECURSE {: r:n :}
      kind l r NODE {: k:n :}
      kind ALT-KIND = if 2 PROP:RND% k FLAG! then  k exit
   then
   kind l -1 NODE {: k:n :}
   kind COUNT-KIND = if k COUNTED then
   2 PROP:RND% k FLAG!  k ;

: PUT ( n -- ) >U8 PATTERN @ VEC:PUSH c! ;
: PUT$ ( str -- ) PATTERN @ VEC:APPEND ;
: DIGIT ( n -- ) [char] 0 + PUT ;
: ATOM? ( n -- bool ) KIND@ CLASS-KIND <= ;

: CLASS-PUT ( n -- )
   {: k:n :}
   [char] [ PUT  k FLAG@ 0<> if [char] ^ PUT then
   k X@ {: bits:n :}
   bits 3 = if s" a-b" PUT$ then
   bits 6 = if s" b-c" PUT$ then
   bits 7 = if s" a-c" PUT$ then
   bits 3 = bits 6 = or bits 7 = or 0= if
      3 0 do bits 1 i lshift and 0<> if [char] a i + PUT then loop
   then
   [char] ] PUT ;

: COUNT-PUT ( n -- )
   {: k:n :}
   [char] { PUT  k X@ DIGIT
   k Y@ k X@ <> if
      [char] , PUT  k Y@ 0 >= if k Y@ DIGIT then
   then
   [char] } PUT ;

: QUANTIFIER ( n -- )
   {: k:n :}
   k KIND@ {: kind:n :}
   kind STAR-KIND = if [char] * PUT then
   kind PLUS-KIND = if [char] + PUT then
   kind OPT-KIND = if [char] ? PUT then
   kind COUNT-KIND = if k COUNT-PUT then
   k FLAG@ 0<> if [char] ? PUT then ;

: RENDER ( n -- )
   {: k:n :}
   k KIND@ {: kind:n :}
   kind CHAR-KIND = if k X@ PUT exit then
   kind ANY-KIND = if [char] . PUT exit then
   kind CLASS-KIND = if k CLASS-PUT exit then
   kind START-KIND = if [char] ^ PUT exit then
   kind END-KIND = if [char] $ PUT exit then
   kind CAT-KIND = if k LEFT@ RECURSE k RIGHT@ RECURSE exit then
   kind ALT-KIND = if
      k FLAG@ 0<> if s" (" else s" (?:" then PUT$
      k LEFT@ RECURSE [char] | PUT k RIGHT@ RECURSE [char] ) PUT exit
   then
   k LEFT@ ATOM? 0= if s" (?:" PUT$ then
   k LEFT@ RECURSE
   k LEFT@ ATOM? 0= if [char] ) PUT then
   k QUANTIFIER ;

: RENDER-ROOT ( n -- )
   {: k:n :}
   k KIND@ ALT-KIND <> if k RENDER exit then
   k LEFT@ RENDER [char] | PUT k RIGHT@ RENDER ;

: TAKES? ( n n -- bool )
   {: k:n c:n :}
   k KIND@ CHAR-KIND = if k X@ c = exit then
   k KIND@ ANY-KIND = if c 10 <> exit then
   c [char] a - {: bit:n :}
   bit 0 >= bit 3 < and if k X@ 1 bit lshift and 0<> else false then
   k FLAG@ 0<> if 0= then ;

: ATOM-ENDS ( n n -- n )
   {: k:n s:n :}
   0 TEXT-LEN @ 0 ?do
      s 1 i lshift and 0<> if
         k TEXT i + c@ TAKES? if 1 i 1+ lshift or then
      then
   loop ;

\ The offsets a node ends at from a set of offsets it starts at.
: ENDS ( n n -- n )
   {: k:n s:n :}
   k KIND@ {: kind:n :}
   kind CLASS-KIND <= if k s ATOM-ENDS exit then
   kind START-KIND = if s 1 and exit then
   kind END-KIND = if s 1 TEXT-LEN @ lshift and exit then
   kind CAT-KIND = if k RIGHT@  k LEFT@ s RECURSE  RECURSE exit then
   kind ALT-KIND = if
      k LEFT@ s RECURSE  k RIGHT@ s RECURSE  or exit
   then
   k LEFT@ {: e:n :}
   kind OPT-KIND = if e s RECURSE s or exit then
   s
   kind PLUS-KIND = if e swap RECURSE then
   kind COUNT-KIND = if
      k X@ 0 ?do e swap RECURSE loop
      k Y@ 0 >= if
         k Y@ k X@ - 0 ?do dup e swap RECURSE or loop exit
      then
   then
   begin e over RECURSE over or 2dup <> while nip repeat drop ;

: TEXT-CHAR ( -- u8 )
   4 PROP:RND% dup 3 = if drop 10 else [char] a + then >U8 ;

: DRAW-TEXT ( -- )
   0 TEXT-LEN !
   begin TEXT-LEN @ MOST-TEXT <  24 PROP:MORE?  and while
      TEXT-CHAR TEXT TEXT-LEN @ + c!  1 TEXT-LEN +!
   repeat ;

: MODEL? ( -- bool )
   0 NODES !  MOST-DEPTH GEN {: root:n :}
   DRAW-TEXT
   PATTERN @ 0 VEC:RESIZE  root RENDER-ROOT
   PATTERN @ VEC:BYTES {: p:str :}
   TEXT TEXT-LEN @ >str {: t:str :}
   s" pattern " PROP:NOTE  p PROP:NOTE
   s"  text " PROP:NOTE  t PROP:NOTE
   root 1 TEXT-LEN @ 1+ lshift 1- ENDS 0<> bool>n
   p t MATCHES? bool>n =
   root 1 ENDS 1 TEXT-LEN @ lshift and 0<> bool>n
   p t WHOLE? bool>n = and ;

: MODEL ( -- )
   s" drawn patterns and texts against a model" T-LABEL
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW PATTERN !
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   PROPERTY-RUN [: MODEL? ;] PROP:CHECK TTRUE
   PATTERN @ VEC:DELETE ;

100000 constant AS-LEN
AS-LEN BUFFER: AS

\ A backtracking matcher takes time exponential in the text here.
: LINEAR ( -- )
   s" `(a*)*b` over 100000 `a`s answers false" T-LABEL
   AS-LEN 0 ?do [char] a AS i + c! loop
   s" (a*)*b" AS AS-LEN >str NO ;

100000 constant DEPTH
DEPTH 2 * 1+ constant NESTED-LEN
NESTED-LEN BUFFER: NESTED

\ DEPTH `(`, then `a`, then DEPTH `)`.
: NEST ( -- )
   DEPTH 0 ?do [char] ( NESTED i + c! loop
   [char] a NESTED DEPTH + c!
   DEPTH 0 ?do [char] ) NESTED DEPTH 1+ i + + c! loop ;

: DEEP ( -- )
   s" `a` in 100000 nested groups compiles and matches `a`" T-LABEL
   NEST NESTED NESTED-LEN >str s" a" YES ;

: EMPTY-COUNT ( -- )
   s" an empty group counted at least 10^12 times compiles and matches `ab`" T-LABEL
   s" a(){1000000000000,}b" s" ab" YES ;

: REJECTED ( -- )
   s" each rejected construct's text" T-LABEL
   s" (a)\1"
   s" 4: expected an escape other than a backreference, found `\1`; repeat the group's pattern in place of the reference"
   REJECTS
   S\" a\\\xE2\x80\xAEb"
   s" 2: expected an escape the dialect takes, found `\U+202E`; write the character itself or as `\uXXXX`"
   REJECTS
   s" a(?=b)"
   s" 2: expected a group other than a lookahead, found `(?=`; rewrite the pattern without it"
   REJECTS
   s" \bword"
   s" 1: expected an escape other than a word boundary, found `\b`; rewrite the pattern without it"
   REJECTS
   s" \p{L}"
   s" 1: expected an escape other than a Unicode property, found `\p`; write the property's characters as a class of ranges"
   REJECTS
   s" (ab"
   s" 4: expected `)` to close a group, found the end of the pattern; close each `(` with `)`"
   REJECTS
   s" a)|(b"
   s" 2: expected a character, class or group, found `)`; put `\` before it to match the character"
   REJECTS
   s" *a"
   s" 1: expected a character, class or group before the quantifier, found `*`; put `\` before it to match the character"
   REJECTS
   s" a{3,2}"
   s" 5: expected a most count no less than the least, found `2`; write the smaller count first"
   REJECTS
   s" [z-a]"
   s" 4: expected a range end no less than its start, found `a`; write the range's lower end first"
   REJECTS
   s" (?i)a"
   s" 4: expected `:` after `(?i`, found `)`; write `(?i:` for a group that ignores case; no other modifier is taken"
   REJECTS
   s" a(?m:b)"
   s" 4: expected `:` or `i:` after `(?`, found `m`; write `(?:` for a group that captures nothing, or `(?i:` for one that ignores case"
   REJECTS ;

: IGNORING-CASE ( -- )
   s" `(?i:` folds a literal, a class and a range simply; case counts outside it"
   T-LABEL
   s" ^a(?i:k)c$" dup s" aKc" YES dup s" aKc" YES
   dup s" AKc" NO s" akC" NO
   s" ^(?i:[ß])$" dup s" ẞ" YES s" SS" NO
   s" ^(?i:[^k])$" s" K" NO
   s" ^(?i:[a-z])$" dup s" K" YES dup s" ſ" YES s" 1" NO
   s" ^(?i:K)$" s" K" YES
   s" ^(?i:\w)$" s" ſ" YES
   s" ^(?i:\W)$" dup s" K" NO s" ſ" NO ;

: NESTED-CASE ( -- )
   s" a group nested in `(?i:` ignores case; one after it does not" T-LABEL
   s" ^(?i:a(?:b|(c)))d$" dup s" ACd" YES s" ACD" NO
   s" ^(?:(?i:a)b)+$" dup s" Abab" YES s" AbaB" NO ;

: WHOLE ( -- )
   s" WHOLE? answers true only for a match from the text's start to its end"
   T-LABEL
   s" abc" s" abc" ALL
   s" ab" s" abc" PART
   s" bc" s" abc" PART
   s" a|ab" s" ab" ALL
   s" a*" dup s" aaa" ALL s" " ALL ;

6 SPAN-CELLS: FOUND

: NO-EXTRA-CLASSES ( str bool ^ALLOC:allocator -- nullable<VEC:vector<n>> ) drop 2drop NULLABLE:NONE ;

: CHECK-SPANS ( str ^ARENA:arena -- )
   REGEX-MODE:CAPTURE-TEXT ['] NO-EXTRA-CLASSES REGEX:COMPILE-CLASSES {: re :}
   s" éab" re 0 FOUND 0 REGEX:FIND-FROM TTRUE
   FOUND 0 SPAN:CELL@ 2 T= FOUND 1 SPAN:CELL@ 4 T=
   FOUND 2 SPAN:CELL@ 2 T= FOUND 3 SPAN:CELL@ 4 T=
   FOUND 4 SPAN:CELL@ -1 T= FOUND 5 SPAN:CELL@ -1 T=
   s" éab" re 4 FOUND 0 REGEX:FIND-FROM TFALSE ;

: EXAMPLE-CLASS ( str bool ^ALLOC:allocator -- nullable<VEC:vector<n>> )
   {: name:str _fold:bool al:^ :}
   name s" fixture" STR:= 0= if NULLABLE:NONE exit then
   al 2 [type] n VEC:NEW {: pair:^ :}
   [char] a pair 0 VEC:AT ! [char] b pair 1 VEC:AT !
   pair NULLABLE:SOME ;

: SEARCH-BOUNDARIES ( ^ARENA:arena -- )
   {: ar:^ :}
   s" (a)" ar REGEX:COMPILE {: plain :}
   s" éa" plain 0 FOUND 0 REGEX:FIND-FROM TTRUE
   FOUND 2 SPAN:CELL@ -1 T=
   false [: drop s" éa" plain 1 FOUND 0 REGEX:FIND-FROM ;] catch
   REGEX:E-START T= drop
   false [: drop s" éa" plain 0 FOUND 1 REGEX:FIND-FROM ;] catch
   REGEX:E-TIME T= drop
   s" ^[[:fixture:]]$" ar REGEX-MODE:LINES ['] EXAMPLE-CLASS REGEX:COMPILE-CLASSES {: lines :}
   S\" x\na" lines REGEX:MATCH? TTRUE
   S\" x\na" lines 0 FOUND 0 REGEX:FIND-FROM TTRUE
   FOUND 0 SPAN:CELL@ 2 T= FOUND 1 SPAN:CELL@ 3 T= ;

: MATCH-SPANS ( -- )
   s" search finds the longest first match, gives UTF-8 offsets and leaves an unmatched capture unset" T-LABEL
   s" (a|ab)(z)?" ['] CHECK-SPANS ARENA:WITH
   ['] SEARCH-BOUNDARIES ARENA:WITH ;

\ 256 KiB of `ab  `, over which `(?:[a-z]+ +){200}x` with no deadline runs
\ for seconds.
262144 constant LONG-LEN
LONG-LEN BUFFER: LONG
TYPED-VARIABLE LONG-RE REGEX:regex
variable SEARCH-STARTED
variable SEARCH-ENDED

: FILL-LONG ( -- )
   LONG-LEN 0 ?do
      s" ab  " STR:DATA i 3 and + c@ LONG i + c!
   loop ;

: SEARCH-LONG ( -- )
   1 SEARCH-STARTED atomic!
   LONG LONG-LEN >str LONG-RE @ 0 FOUND 0 REGEX:FIND-FROM drop
   1 SEARCH-ENDED atomic! ;

: HALT-SEARCH ( ^ARENA:arena -- )
   {: ar:^ :}
   s" (?:[a-z]+ +){200}x" ar REGEX:COMPILE LONG-RE !
   FILL-LONG  0 SEARCH-STARTED !  0 SEARCH-ENDED !
   1048576 TASK:NEW {: task:^n :}
   ['] SEARCH-LONG task TASK:ACTIVATE
   SEARCH-STARTED 1 task TEST-WAIT:FOR-CELL
   task TASK:HALT
   task TASK:JOIN MATCH result
      ok OF drop false ENDOF
      err OF E-TASK-NO-RESULT = ENDOF
   ;MATCH TTRUE
   SEARCH-ENDED @ 0 T=
   task TASK:FREE ;

: HALTED ( -- )
   s" a halt ends a task inside a search with no deadline" T-LABEL
   ['] HALT-SEARCH ARENA:WITH ;

: RUN ( -- )
   T-RESET
   MAKI MAKI-NAME ZEN DIALECT IGNORING-CASE NESTED-CASE MODEL LINEAR DEEP EMPTY-COUNT REJECTED
   WHOLE MATCH-SPANS HALTED
   T-REPORT ;

RUN

;package
