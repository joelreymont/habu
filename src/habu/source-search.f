\ source-search.f - package SOURCE-SEARCH: where a word is defined and where
\ it is used, read from the source text on disk with the shared lexer
\ (src/lib/source-lex.f), so the answer follows every edit.
\ A search walks every *.f of the repository that holds the working
\ directory, the nearest directory, itself included, holding `.jj` or
\ `.git`, skipping files and directories whose name starts with `.` and
\ links, and prints their paths from the working directory. It reads the
\ files in bytewise path order and each in one pass over its tokens. At top
\ level the pass keeps the open package, part and section and whether a
\ `using` of the asked package is open; each file starts outside them all. A mention is a
\ word token, not a string literal, a live local, a locals group's name or
\ the operand of `char` or `[char]`, or a name in a definition's stack effect
\ or a locals group's types, whose name, or tail after its one inner `:`,
\ equals the asked tail ignoring case. It defines the word when a body
\ opener (`:`, `TRUSTED:`, `kernel:`), a top-level definer keyword or
\ `package` names it, or a primitive entry (`EPRIM:`, `EPPRIM:`) declares
\ it; `EXPORT PKG:NAME` in package P defines P:NAME and uses PKG:NAME. A
\ bare name asks for every mention of its tail. `PKG:NAME` asks for a
\ mention spelled so, a bare one in a region of PKG or of a package that
\ EXPORTs PKG:NAME, one in a part of PKG whose own region defines no NAME,
\ and one under `using PKG` in a package that defines no NAME of its own. A
\ word a package defines in its `global` section, or an `EPRIM:` entry
\ declares, is of no package: `PKG:NAME` asks for none of its definitions,
\ nor for a bare mention in a region of PKG when PKG's only definitions of
\ NAME are global.
\ Definitions come from the repository, else from the engine's tree, which
\ alone answers outside a repository, where WHERE answers only that none
\ holds the directory; with none in either, the top-level mentions stand
\ for one, as a word a library definer makes has no other. A file the lexer stops in is
\ answered up to the stop, with a note naming the line; a file or
\ directory that cannot be read is noted and skipped.
\ STORAGE CLASS. PROCESS-WIDE: one search at a time; a search releases
\ what it made however it ends.

require src/core/exit-status.f
require src/core/rejection.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/nullable.f
require src/lib/os-file.f
require src/lib/fs.f
require src/lib/sort.f
require src/lib/source-syntax.f
require src/lib/source-lex.f

package SOURCE-SEARCH
private

58 constant COLON

\ HIT-KIND: a use, a definition a body opener names, which ends at its
\ first `;`, or one a definer keyword, `package` or an entry names.
0 constant USE
1 constant BODY-DEF
2 constant LINE-DEF

0 constant IN-NONE     \ HIT-SECTION: outside any package
1 constant IN-PRIVATE
2 constant IN-PUBLIC
3 constant IN-GLOBAL

\ One mention. Its region, the package or `PKG:PART` it sits in, is
\ REGION-LEN bytes of its tree's regions from REGION-AT.
STRUCTURE hit DERIVE addr
   FIELD file n        \ the path's number in its tree
   FIELD line n
   FIELD last n        \ a definition's last line
   FIELD kind n
   FIELD top bool
   FIELD section n
   FIELD region-at n
   FIELD region-len n
   FIELD spelled bool  \ written `PKG:NAME`
   FIELD named bool    \ spelled with the asked qualifier
   \ its region, or the package of its part, is the asked one
   FIELD home bool
   FIELD through bool  \ home only by the package of its part
   FIELD export bool   \ the operand of `EXPORT`
   FIELD used bool     \ under a `using` of the asked package
;STRUCTURE

\ One searched tree; a vector is none until it is first used.
STRUCTURE tree DERIVE addr
   FIELD root str
   FIELD rel bool      \ paths print from the root
   FIELD names nullable<VEC:vector<u8>>
   \ path p's bytes of names lie between cells 2p and 2p+1
   FIELD starts nullable<VEC:vector<n>>
   \ path numbers in bytewise path order
   FIELD sorted nullable<VEC:vector<n>>
   FIELD hits nullable<VEC:vector<hit>>
   FIELD regions nullable<VEC:vector<u8>>
   FIELD defs nullable<VEC:vector<n>>
   FIELD exports nullable<VEC:vector<n>>
   \ a path number, then the stop's line, per stopped file
   FIELD stops nullable<VEC:vector<n>>
   \ the bytes of names a path not read lies between, from and to
   FIELD unread nullable<VEC:vector<n>>
;STRUCTURE

TYPED-VARIABLE WORKING tree SCRATCH-ONLY
TYPED-VARIABLE ENGINE-TREE tree SCRATCH-ONLY

TYPED-VARIABLE ASKED str SCRATCH-ONLY   \ the name as asked
TYPED-VARIABLE QUAL str SCRATCH-ONLY    \ its package, empty when bare
TYPED-VARIABLE TAIL str SCRATCH-ONLY
\ The repository that holds the working directory, empty when none does.
TYPED-VARIABLE REPO str SCRATCH-ONLY

\ The file being read, and its line starts while it is printed.
TYPED-VARIABLE TEXT nullable<VEC:vector<u8>> SCRATCH-ONLY
TYPED-VARIABLE LINES nullable<VEC:vector<n>> SCRATCH-ONLY
variable SHOWN-FILE                     \ the path TEXT holds, -1 none

\ The file being read: its number, open package and part (empty when none),
\ its section, and a byte per open `using`, 1 for one of the asked package.
variable FILE-N
TYPED-VARIABLE PKG str SCRATCH-ONLY
TYPED-VARIABLE PART str SCRATCH-ONLY
variable SECTION
TYPED-VARIABLE USINGS nullable<VEC:vector<u8>> SCRATCH-ONLY
\ The usings open when the top-level package opened: its `;package` ends
\ the rest.
variable USING-FLOOR
\ The token before the one read is a name or type of a locals group.
TYPED-VARIABLE GROUPED bool SCRATCH-ONLY
\ The token before the one read sits at top level.
TYPED-VARIABLE PREV-TOP bool SCRATCH-ONLY

: BYTES-OF ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> ) {: c:^ :}
   c @ MATCH nullable
      none OF
         HEAP:ALLOCATOR VEC:NEW-BYTES dup NULLABLE:SOME c !
      ENDOF
      some OF ENDOF
   ;MATCH ;

: CELLS-OF ( ^nullable<VEC:vector<n>> -- ^VEC:vector<n> ) {: c:^ :}
   c @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] n VEC:NEW dup NULLABLE:SOME c !
      ENDOF
      some OF ENDOF
   ;MATCH ;

: HITS-OF ( ^nullable<VEC:vector<hit>> -- ^VEC:vector<hit> ) {: c:^ :}
   c @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] hit VEC:NEW dup NULLABLE:SOME c !
      ENDOF
      some OF ENDOF
   ;MATCH ;

: DROP-VEC ( ^nullable<VEC:vector<t>> -- ) {: c:^ :}
   c @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE c ! ;

: NAMES ( ^tree -- ^VEC:vector<u8> ) TREE-NAMES BYTES-OF ;
: STARTS ( ^tree -- ^VEC:vector<n> ) TREE-STARTS CELLS-OF ;
: SORTED ( ^tree -- ^VEC:vector<n> ) TREE-SORTED CELLS-OF ;
: HITS ( ^tree -- ^VEC:vector<hit> ) TREE-HITS HITS-OF ;
: REGIONS ( ^tree -- ^VEC:vector<u8> ) TREE-REGIONS BYTES-OF ;
: DEFS ( ^tree -- ^VEC:vector<n> ) TREE-DEFS CELLS-OF ;
: EXPORTS ( ^tree -- ^VEC:vector<n> ) TREE-EXPORTS CELLS-OF ;
: STOPS ( ^tree -- ^VEC:vector<n> ) TREE-STOPS CELLS-OF ;
: UNREAD ( ^tree -- ^VEC:vector<n> ) TREE-UNREAD CELLS-OF ;
: TEXT-BUF ( -- ^VEC:vector<u8> ) TEXT BYTES-OF ;
: LINE-BUF ( -- ^VEC:vector<n> ) LINES CELLS-OF ;
: USING-BUF ( -- ^VEC:vector<u8> ) USINGS BYTES-OF ;

: FORGET-TREE ( ^tree -- ) {: t:^ :}
   t TREE-NAMES DROP-VEC  t TREE-STARTS DROP-VEC  t TREE-SORTED DROP-VEC
   t TREE-HITS DROP-VEC  t TREE-REGIONS DROP-VEC  t TREE-DEFS DROP-VEC
   t TREE-EXPORTS DROP-VEC  t TREE-STOPS DROP-VEC  t TREE-UNREAD DROP-VEC
   s" " t TREE-ROOT ! ;

: FORGET ( -- )
   WORKING FORGET-TREE  ENGINE-TREE FORGET-TREE
   TEXT DROP-VEC  LINES DROP-VEC  USINGS DROP-VEC
   s" " ASKED !  s" " QUAL !  s" " TAIL !  s" " REPO !
   s" " PKG !  s" " PART !
   LINT-LEX:RELEASE ;

\ ---- names

\ The place of the one colon inside s, neither its first byte nor its last;
\ -1 when it has none or more than one.
: INNER-COLON ( str -- n ) {: s:str :}
   s COLON STR:COUNT-CHAR 1 <> if -1 exit then
   s COLON STR:CUT drop drop STR:LEN {: k:n :}
   k 0= k s STR:LEN 1- = or if -1 exit then
   k ;

: QUALIFIER ( str -- str ) {: s:str :}
   s INNER-COLON {: k:n :}
   k 0< if s 0 0 STR:SLICE exit then
   s 0 k STR:SLICE ;

: NAME-TAIL ( str -- str ) {: s:str :}
   s INNER-COLON {: k:n :}
   k 0< if s exit then
   s k 1+ s STR:LEN k - 1- STR:SLICE ;

: ASK ( str -- ) {: s:str :}
   s ASKED !  s QUALIFIER QUAL !  s NAME-TAIL TAIL ! ;

: BARE? ( -- bool ) QUAL @ STR:LEN 0= ;

\ ---- paths

PATH-CAP 1 + BUFFER: MARK-BUF

: MARK-PATH ( str str -- str )
   MARK-BUF FS:JOIN-PATH MARK-BUF swap >str ;

\ An empty .git or .jj directory is not a repository. Git worktrees
\ and submodules also use a regular .git file.
: MARKED? ( str -- bool ) {: d:str :}
   d s" .jj/repo" MARK-PATH FS:EXISTS? if true exit then
   d s" .git/HEAD" MARK-PATH FS:FILE? if true exit then
   d s" .git" MARK-PATH FS:FILE? ;

\ The nearest directory, d itself included, that is a repository's;
\ empty when none is.
: REPO-OF ( str -- str ) {: d:str :}
   d MARKED? if d exit then
   d SOURCE-ROOT:DIRNAME {: p:str :}
   p STR:LEN d STR:LEN = if s" " exit then
   p RECURSE ;

: IN-REPO? ( -- bool ) REPO @ STR:LEN 0 > ;

: PATHS ( ^tree -- n ) STARTS VEC:COUNT 2 / ;

: PATH ( ^tree n -- str ) {: t:^ p:n :}
   t STARTS p 2 * VEC:AT @ {: a:n :}
   t STARTS p 2 * 1+ VEC:AT @ {: b:n :}
   t NAMES VEC:BYTES a b a - STR:SLICE ;

\ The nearest directory, d itself included, above path s, and how many
\ directories up from d it lies.
: ABOVE ( str str -- str n ) {: s:str d:str :}
   s d SOURCE-ROOT:BELOW? if d 0 exit then
   s d SOURCE-ROOT:DIRNAME RECURSE 1+ ;

\ Path s as printed: from the working directory, or whole for the
\ engine's tree.
: .SHOWN ( ^tree str -- ) {: t:^ s:str :}
   t TREE-REL @ 0= if s type exit then
   s SOURCE-ROOT:CWD$ ABOVE {: d:str ups:n :}
   ups 0 ?do s" ../" type loop
   s d SOURCE-ROOT:RELATIVE type ;

\ The names' bytes from a to b, a path not read.
: UNREAD+ ( ^tree n n -- ) {: t:^ a:n b:n :}
   a t UNREAD VEC:PUSH !  b t UNREAD VEC:PUSH ! ;

\ Directory s opens for reading and its entries for stat.
: OPENS? ( str -- bool ) {: s:str :}
   s FS:EXECUTABLE? 0= if false exit then
   [: s FS:OPEN-DIR-READ OS-FILE:CLOSE ;] catch 0= ;

\ A directory below the root that cannot be read is noted and skipped.
: READABLE? ( ^tree str -- bool ) {: t:^ s:str :}
   s FS:DIR? 0= if true exit then
   s OPENS? if true exit then
   t NAMES VEC:COUNT {: a:n :}
   s t NAMES VEC:APPEND
   t a t NAMES VEC:COUNT UNREAD+  false ;

\ Below the root a file or directory whose name starts with `.` is skipped:
\ .jj, .git, .out, .dots and .jj-ws.noindex hold no source of the tree.
\ A link is not followed, so no loop of links repeats the answer.
: WALKED? ( ^tree str -- bool ) {: t:^ s:str :}
   s STR:LEN t TREE-ROOT @ STR:LEN = if true exit then
   s FS:BASENAME s" ." STR:STARTS-WITH? if false exit then
   s FS:SYMLINK? if false exit then
   t s READABLE? ;

: ADD-PATH ( ^tree str -- ) {: t:^ s:str :}
   s s" .f" STR:ENDS-WITH? 0= if exit then
   t NAMES VEC:COUNT t STARTS VEC:PUSH !
   s t NAMES VEC:APPEND
   t NAMES VEC:COUNT t STARTS VEC:PUSH ! ;

: BEFORE? ( ^tree n n -- bool ) {: t:^ a:n b:n :}
   t a PATH t b PATH STR:< ;

: WALK ( ^tree -- ) {: t:^ :}
   t TREE-ROOT @ [: t swap WALKED? ;] [: t swap ADD-PATH ;]
   FS:WALK-FILES-IF
   t PATHS 0 ?do i t SORTED VEC:PUSH ! loop
   t PATHS 0= if exit then
   t SORTED 0 VEC:AT t PATHS [: t -rot BEFORE? ;] SORT:SORT! ;

\ ---- the top-level state

: FILE-START ( n -- )
   FILE-N !  s" " PKG !  s" " PART !  IN-NONE SECTION !
   USING-BUF 0 VEC:RESIZE  0 USING-FLOOR !
   false PREV-TOP !  false GROUPED ! ;

\ `package` inside a package opens a part of it; the part's `;package`
\ returns to the package's private section. Either `;package` ends the
\ usings opened since the package opened.
: OPEN-PKG ( str -- ) {: s:str :}
   PKG @ STR:LEN 0= if
      s PKG !  USING-BUF VEC:COUNT USING-FLOOR !
   else s PART ! then
   IN-PRIVATE SECTION ! ;

: CLOSE-PKG ( -- )
   USING-BUF VEC:COUNT USING-FLOOR @ > if
      USING-BUF USING-FLOOR @ VEC:RESIZE-N
   then
   PART @ STR:LEN 0= if s" " PKG ! IN-NONE SECTION ! exit then
   s" " PART !  IN-PRIVATE SECTION ! ;

: USING+ ( str -- )
   QUAL @ STR:=CI if 1 else 0 then >U8 USING-BUF VEC:PUSH c! ;

: USING- ( -- )
   USING-BUF VEC:COUNT {: n:n :}
   n 0 > if USING-BUF n 1- VEC:RESIZE-N then ;

: USED? ( -- bool )
   USING-BUF VEC:BYTES {: s:str :}
   s 1 STR:COUNT-CHAR 0 > ;

\ The open region, or the package of the open part, is the asked one;
\ through the package, a part's own definitions come first.
: HOME! ( ^hit -- ) {: h:^ :}
   PART @ STR:LEN 0<> if
      PART @ QUAL @ STR:=CI if true h HIT-HOME ! exit then
   then
   PKG @ STR:LEN 0= if exit then
   PKG @ QUAL @ STR:=CI 0= if exit then
   true h HIT-HOME !  PART @ STR:LEN 0<> h HIT-THROUGH ! ;

\ Token k as a plain word, or empty: a comment, entry or raw operand
\ steers nothing.
: PLAIN ( n -- str ) {: k:n :}
   k 0< if s" " exit then
   k LINT-LEX:KIND@ LINT-LEX:WORD <> if s" " exit then
   k LINT-LEX:OPERAND? if s" " exit then
   k LINT-LEX:TOKEN ;

: SECTION-STEP ( str -- ) {: t:str :}
   PKG @ STR:LEN 0= if exit then
   t s" ;package" STR:=CI if CLOSE-PKG exit then
   t s" public" STR:=CI if IN-PUBLIC SECTION ! exit then
   t s" private" STR:=CI if IN-PRIVATE SECTION ! exit then
   t s" global" STR:=CI if IN-GLOBAL SECTION ! then ;

\ Top-level token k moves the state.
: REGION-STEP ( n -- ) {: k:n :}
   k PLAIN {: t:str :}
   t STR:LEN 0= if exit then
   k 1- PLAIN {: p:str :}
   p s" package" STR:=CI if t OPEN-PKG exit then
   p s" using" STR:=CI if t USING+ exit then
   t s" ;using" STR:=CI if USING- exit then
   t SECTION-STEP ;

\ ---- mentions

\ A raw operand names a word only after `'` or `[']`; one of `char`,
\ `[char]` or a locals group names none.
: TICKED? ( n -- bool )
   1- PLAIN {: p:str :}
   p s" '" STR:= p s" [']" STR:= or ;

: MENTION? ( n -- bool ) {: k:n :}
   k LINT-LEX:KIND@ LINT-LEX:WORD <> if false exit then
   k LINT-LEX:LITERAL? if false exit then
   k LINT-LEX:TOKEN {: t:str :}
   t NAME-TAIL TAIL @ STR:=CI 0= if false exit then
   k LINT-LEX:OPERAND? if k TICKED? exit then
   k t LINT-LEX:LIVE-LOCAL? 0= ;

\ What mention k is, given whether the token before it is at top level.
: KIND-AT ( n bool -- n ) {: k:n top:bool :}
   k 1- PLAIN {: p:str :}
   p SOURCE-SYNTAX:BODY-OPENER? if BODY-DEF exit then
   top 0= if USE exit then
   p SOURCE-SYNTAX:DEFINER-KEYWORD? if LINE-DEF exit then
   p s" package" STR:=CI if LINE-DEF exit then
   USE ;

: SEMI? ( n -- bool ) PLAIN s" ;" STR:= ;

\ The line of the first `;` after token k, k's own when none follows.
: SEMI-LINE ( n -- n ) {: k:n :}
   k 1+ begin dup LINT-LEX:COUNT < if dup SEMI? 0= else false then while
      1+
   repeat
   dup LINT-LEX:COUNT < if LINT-LEX:LINE@ exit then
   drop k LINT-LEX:LINE@ ;

: REGION$ ( ^tree ^hit -- str ) {: t:^ h:^ :}
   t REGIONS VEC:BYTES h HIT-REGION-AT @ h HIT-REGION-LEN @ STR:SLICE ;

: REGION! ( ^tree ^hit str -- ) {: t:^ h:^ s:str :}
   t REGIONS VEC:COUNT h HIT-REGION-AT !
   s t REGIONS VEC:APPEND
   s STR:LEN h HIT-REGION-LEN ! ;

\ The open region's name: the package, or `PKG:PART` in a part.
: OPEN-REGION! ( ^tree ^hit -- ) {: t:^ h:^ :}
   t h PKG @ REGION!
   PART @ STR:LEN 0= if exit then
   s" :" t REGIONS VEC:APPEND  PART @ t REGIONS VEC:APPEND
   h HIT-REGION-LEN @ 1+ PART @ STR:LEN + h HIT-REGION-LEN ! ;

\ A new hit of the file being read, at line l, of the given kind; the
\ caller sets its region and how it names the package.
: HIT+ ( ^tree n n -- ^hit ) {: t:^ l:n kind:n :}
   t HITS VEC:COUNT {: x:n :}
   kind USE <> if x t DEFS VEC:PUSH ! then
   t HITS VEC:PUSH {: h:^ :}
   FILE-N @ h HIT-FILE !  l h HIT-LINE !  l h HIT-LAST !
   kind h HIT-KIND !  true h HIT-TOP !  SECTION @ h HIT-SECTION !
   false h HIT-SPELLED !  false h HIT-NAMED !
   false h HIT-HOME !  false h HIT-THROUGH !  h HOME!
   false h HIT-EXPORT !  USED? h HIT-USED !
   h ;

: SPELLING! ( ^hit str -- ) {: h:^ s:str :}
   s INNER-COLON 0< if exit then
   true h HIT-SPELLED !
   s QUALIFIER QUAL @ STR:=CI h HIT-NAMED ! ;

: EXPORT! ( ^tree ^hit n -- ) {: t:^ h:^ k:n :}
   k 1- PLAIN s" EXPORT" STR:=CI 0= if exit then
   true h HIT-EXPORT !
   t HITS VEC:COUNT 1- t EXPORTS VEC:PUSH ! ;

: TOKEN-HIT ( ^tree n bool -- ) {: t:^ k:n top:bool :}
   k PREV-TOP @ KIND-AT {: kind:n :}
   t k LINT-LEX:LINE@ kind HIT+ {: h:^ :}
   kind BODY-DEF = if k SEMI-LINE h HIT-LAST ! then
   top h HIT-TOP !
   k LINT-LEX:TOKEN {: s:str :}
   h s SPELLING!
   kind USE <> h HIT-SPELLED @ and if
      t h s QUALIFIER REGION!  IN-PUBLIC h HIT-SECTION !
   else t h OPEN-REGION! then
   t h k EXPORT! ;

\ Name p of a type, at line l, is a use.
: TYPE-HIT ( ^tree str n -- ) {: t:^ p:str l:n :}
   p NAME-TAIL TAIL @ STR:=CI 0= if exit then
   t l USE HIT+ {: h:^ :}
   false h HIT-TOP !
   t h OPEN-REGION!
   h p SPELLING! ;

\ ---- types

\ A byte that ends a name in a type: a space, `^`, `<`, `>`, `,`, `[` or `]`.
: TYPE-GAP? ( n -- bool ) {: b:n :}
   b LINT-LEX:ENGINE-DELIM? if true exit then
   b 94 = b 60 = or b 62 = or b 44 = or b 91 = or b 93 = or ;

variable PIECE-AT                       \ the name's first byte, -1 none
variable PIECE-LINE

\ The name of s read up to byte i, if one is open, is ended.
: PIECE-END ( ^tree str n -- ) {: t:^ s:str i:n :}
   PIECE-AT @ 0< if exit then
   t s PIECE-AT @ i PIECE-AT @ - STR:SLICE PIECE-LINE @ TYPE-HIT
   -1 PIECE-AT ! ;

\ Each name in the types of s, whose first line is l.
: TYPE-HITS ( ^tree str n -- ) {: t:^ s:str l:n :}
   l PIECE-LINE !  -1 PIECE-AT !
   s STR:LEN 0 ?do
      s STR:DATA i + c@ {: b:n :}
      b TYPE-GAP? if
         t s i PIECE-END
         b STR:LF = if 1 PIECE-LINE +! then
      else PIECE-AT @ 0< if i PIECE-AT ! then then
   loop
   t s s STR:LEN PIECE-END ;

\ Comment k is the stack effect of the definition its token before names.
: EFFECT? ( n bool -- bool ) {: k:n top:bool :}
   k LINT-LEX:KIND@ LINT-LEX:COMMENT <> if false exit then
   k 2 - PLAIN {: p:str :}
   p SOURCE-SYNTAX:BODY-OPENER? if true exit then
   top p SOURCE-SYNTAX:DEFINER-KEYWORD? and ;

\ Token k is a name or type of a locals group: an operand after `{:` or
\ after another.
: GROUP? ( n -- bool ) {: k:n :}
   k LINT-LEX:KIND@ LINT-LEX:WORD <> if false exit then
   k LINT-LEX:OPERAND? 0= if false exit then
   GROUPED @ if true exit then
   k 1- PLAIN s" {:" STR:= ;

\ The names in a stack effect, and in a locals group's types: the text
\ after a local's name and its `:`.
: TYPE-STEP ( ^tree n bool -- ) {: t:^ k:n top:bool :}
   k top EFFECT? if t k LINT-LEX:CONTENT k LINT-LEX:LINE@ TYPE-HITS then
   k GROUP? dup GROUPED !
   0= if exit then
   k LINT-LEX:TOKEN COLON STR:CUT 0= if drop drop exit then
   nip t swap k LINT-LEX:LINE@ TYPE-HITS ;

\ ---- primitive entries

\ Byte k of s is at or below a space.
: DELIM@ ( str n -- bool ) swap STR:DATA + c@ LINT-LEX:ENGINE-DELIM? ;

: GAP-LEN ( str -- n ) {: s:str :}
   0 begin dup s STR:LEN < if s over DELIM@ else false then while
      1+
   repeat ;

: INK-LEN ( str -- n ) {: s:str :}
   0 begin dup s STR:LEN < if s over DELIM@ 0= else false then while
      1+
   repeat ;

: AFTER ( str n -- str ) {: s:str k:n :} s k s STR:LEN k - STR:SLICE ;

\ The first field of s, split at bytes at or below a space, and the rest.
: FIELD-SPLIT ( str -- str str ) {: s:str :}
   s s GAP-LEN AFTER {: r:str :}
   r INK-LEN {: k:n :}
   r 0 k STR:SLICE  r k AFTER ;

\ Entry k, `EPRIM: name …` or `EPPRIM: pkg name …`, declares a primitive;
\ a package entry's word is that package's private one.
: ENTRY-HIT ( ^tree n -- ) {: t:^ k:n :}
   k LINT-LEX:TOKEN FIELD-SPLIT {: op:str rest:str :}
   op s" EPPRIM:" STR:=CI {: boxed:bool :}
   boxed if rest FIELD-SPLIT else s" " rest then
   {: owner:str more:str :}
   more FIELD-SPLIT drop {: name:str :}
   name TAIL @ STR:=CI 0= if exit then
   t k LINT-LEX:LINE@ LINE-DEF HIT+ {: h:^ :}
   false h HIT-HOME !  false h HIT-THROUGH !  false h HIT-USED !
   boxed 0= if t h s" " REGION!  IN-NONE h HIT-SECTION ! exit then
   t h owner REGION!
   IN-PRIVATE h HIT-SECTION !
   owner QUAL @ STR:=CI h HIT-HOME ! ;

\ ---- reading

: STEP ( ^tree n -- ) {: t:^ k:n :}
   k LINT-LEX:BODY-AT? 0= {: top:bool :}
   k LINT-LEX:KIND@ LINT-LEX:REGISTRY = if t k ENTRY-HIT then
   k MENTION? if t k top TOKEN-HIT then
   t k PREV-TOP @ TYPE-STEP
   top if k REGION-STEP then
   top PREV-TOP ! ;

TYPED-VARIABLE LOADED bool SCRATCH-ONLY

\ The file at path s into TEXT: false when it cannot be read, as when it
\ changes size meanwhile, else LOADED is whether it names one.
: LOAD ( str -- bool ) {: s:str :}
   TEXT-BUF 0 VEC:RESIZE  false LOADED !
   [: s TEXT-BUF FS:READ-FILE+ LOADED ! ;] catch 0= ;

\ Path p was not read.
: NOT-READ ( ^tree n -- ) {: t:^ p:n :}
   t  t STARTS p 2 * VEC:AT @  t STARTS p 2 * 1+ VEC:AT @  UNREAD+ ;

: READ-FILE ( ^tree n -- ) {: t:^ p:n :}
   t p PATH LOAD 0= if t p NOT-READ exit then
   LOADED @ 0= if exit then
   p FILE-START
   TEXT-BUF VEC:BYTES LINT-LEX:SOURCE
   0 begin dup LINT-LEX:COUNT < while dup t swap STEP 1+ repeat drop
   LINT-LEX:ERROR? 0= if exit then
   p t STOPS VEC:PUSH !  LINT-LEX:ERROR-LINE@ t STOPS VEC:PUSH ! ;

: SCAN ( ^tree str bool -- ) {: t:^ root:str rel:bool :}
   root t TREE-ROOT !  rel t TREE-REL !
   t WALK
   t PATHS 0 ?do t t SORTED i VEC:AT @ READ-FILE loop ;

\ ---- which hits answer

: HIT ( ^tree n -- ^hit ) {: t:^ x:n :} t HITS x VEC:AT ;

\ Some hit numbered in list xs is of region r and passes q.
: REGION-HAS? ( ^tree str ^VEC:vector<n> [ ^hit -- bool ] -- bool )
   {: t:^ r:str xs:^ q :}
   xs VEC:COUNT 0 ?do
      t xs i VEC:AT @ HIT {: e:^ :}
      t e REGION$ r STR:=CI if e q execute if true unloop exit then then
   loop
   false ;

\ Region r's package re-exports the asked word.
: EXPORTER? ( ^tree str -- bool ) {: t:^ r:str :}
   t r t EXPORTS
   [: dup HIT-SPELLED @ swap HIT-NAMED @ and ;]
   REGION-HAS? ;

\ Region r defines a word of the asked tail itself.
: DEFINER? ( ^tree str -- bool ) {: t:^ r:str :}
   t r t DEFS
   [: dup HIT-SPELLED @ 0= swap HIT-SECTION @ IN-GLOBAL <> and ;]
   REGION-HAS? ;

\ Region r defines the asked tail only in its `global` section, so a bare
\ mention there names the global word.
: GLOBAL-ONLY? ( ^tree str -- bool ) {: t:^ r:str :}
   t r DEFINER? if false exit then
   t r t DEFS
   [: dup HIT-SPELLED @ 0= swap HIT-SECTION @ IN-GLOBAL = and ;]
   REGION-HAS? ;

\ A bare mention in the asked package, or in a part of it whose own region
\ defines no word of the tail.
: AT-HOME? ( ^tree ^hit -- bool ) {: t:^ h:^ :}
   t h REGION$ {: r:str :}
   h HIT-THROUGH @ 0= if t r GLOBAL-ONLY? 0= exit then
   t r DEFINER? if false exit then
   t r QUALIFIER GLOBAL-ONLY? 0= ;

: BELONGS? ( ^tree ^hit -- bool ) {: t:^ h:^ :}
   BARE? if true exit then
   h HIT-SPELLED @ if h HIT-NAMED @ exit then
   h HIT-HOME @ if t h AT-HOME? exit then
   t h REGION$ {: r:str :}
   t r EXPORTER? if true exit then
   h HIT-USED @ 0= if false exit then
   t r DEFINER? 0= ;

\ h, bare in a package's `global` section, makes no word of the package
\ asked.
: GLOBAL-MADE? ( ^hit -- bool ) {: h:^ :}
   BARE? 0= h HIT-SPELLED @ 0= and h HIT-SECTION @ IN-GLOBAL = and ;

\ `EXPORT PKG:NAME` defines NAME in the package it is in.
: EXPORTS? ( ^hit -- bool ) {: h:^ :}
   h HIT-SPELLED @ 0= if false exit then
   BARE? if true exit then
   h HIT-HOME @ h HIT-THROUGH @ 0= and ;

: DEFINES? ( ^tree ^hit -- bool ) {: t:^ h:^ :}
   h HIT-EXPORT @ if h EXPORTS? exit then
   h HIT-KIND @ USE = if false exit then
   h GLOBAL-MADE? if false exit then
   t h BELONGS? ;

: STANDS-IN? ( ^tree ^hit -- bool ) {: t:^ h:^ :}
   h HIT-TOP @ 0= if false exit then
   h GLOBAL-MADE? if false exit then
   t h BELONGS? ;

\ The hits of t that pass q.
: COUNT-IF ( ^tree [ ^tree ^hit -- bool ] -- n ) {: t:^ q :}
   0 t HITS VEC:COUNT 0 ?do t t i HIT q execute if 1+ then loop ;

: DEF-COUNT ( ^tree -- n ) [: DEFINES? ;] COUNT-IF ;

\ ---- lines

: INDEX-LINES ( -- )
   LINE-BUF 0 VEC:RESIZE  0 LINE-BUF VEC:PUSH !
   TEXT-BUF VEC:BYTES {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ STR:LF = if i 1+ LINE-BUF VEC:PUSH ! then
   loop ;

\ The text of path p, read and indexed unless it is the one shown last.
: SHOW-FILE ( ^tree n -- ) {: t:^ p:n :}
   p SHOWN-FILE @ = if exit then
   -1 SHOWN-FILE !
   t p PATH LOAD drop
   INDEX-LINES  p SHOWN-FILE ! ;

: TEXT-LEN ( -- n ) TEXT-BUF VEC:COUNT ;

: LINE-COUNT ( -- n )
   LINE-BUF VEC:COUNT {: n:n :}
   LINE-BUF n 1- VEC:AT @ TEXT-LEN = if n 1- else n then ;

: LINE-END ( n -- n ) {: l:n :}
   l LINE-BUF VEC:COUNT < if LINE-BUF l VEC:AT @ 1- exit then
   TEXT-LEN ;

\ Line l, from 1, without its end.
: LINE$ ( n -- str ) {: l:n :}
   LINE-BUF l 1- VEC:AT @ {: a:n :}
   TEXT-BUF VEC:BYTES a l LINE-END a - STR:SLICE ;

: BLANK? ( str -- bool ) STR:TRIM STR:LEN 0= ;

: COMMENT-LINE? ( str -- bool )
   STR:LTRIM {: s:str :}
   s STR:LEN 0= if false exit then
   s STR:DATA c@ 92 <> if false exit then
   s STR:LEN 1 = if true exit then
   s STR:DATA 1+ c@ LINT-LEX:ENGINE-DELIM? ;

: ABOVE? ( n -- bool ) {: l:n :}
   l 1 > l 1- LINE-COUNT <= and 0= if false exit then
   l 1- LINE$ COMMENT-LINE? ;

: BELOW? ( n -- bool )
   dup LINE-COUNT < if 1+ LINE$ BLANK? 0= exit then
   drop false ;

\ The first of the whole `\` comment lines directly above line l, or l.
: FIRST-LINE ( n -- n ) begin dup ABOVE? while 1- repeat ;

\ The line before the first blank line after line l.
: LAST-LINE ( n -- n ) begin dup BELOW? while 1+ repeat ;

\ ---- printing

variable BLOCKS-N
\ The place of the line printed last.
variable SEEN-FILE
variable SEEN-LINE

: .PLACE ( ^tree n n -- ) {: t:^ p:n l:n :}
   t t p PATH .SHOWN  s" :" type  l FMT:.INT ;

: .LINE ( ^tree n n -- ) {: t:^ p:n l:n :}
   t p l .PLACE  s" :" type  l LINE-COUNT <= if l LINE$ type then cr ;

: SECTION$ ( n -- str ) {: s:n :}
   s IN-PUBLIC = if s" public" exit then
   s IN-GLOBAL = if s" global" exit then
   s" private" ;

: .HEADER ( ^tree ^hit -- ) {: t:^ h:^ :}
   t h HIT-FILE @ h HIT-LINE @ .PLACE space
   h HIT-SECTION @ IN-NONE = if s" global" type
   else t h REGION$ type space h HIT-SECTION @ SECTION$ type then
   cr ;

: .BLOCK ( ^tree ^hit -- ) {: t:^ h:^ :}
   t h HIT-FILE @ SHOW-FILE
   t h .HEADER
   h HIT-LAST @ LAST-LINE 1+  h HIT-LINE @ FIRST-LINE ?do
      t h HIT-FILE @ i .LINE
   loop ;

\ Each definition of t as a block, a blank line between two.
: .BLOCKS ( ^tree -- ) {: t:^ :}
   -1 SHOWN-FILE !  0 BLOCKS-N !
   t HITS VEC:COUNT 0 ?do
      t t i HIT DEFINES? if
         BLOCKS-N @ 0 > if cr then  1 BLOCKS-N +!
         t t i HIT .BLOCK
      then
   loop ;

\ Each line of t holding a hit that passes q, once; how many.
: .LINES ( ^tree [ ^tree ^hit -- bool ] -- n ) {: t:^ q :}
   -1 SHOWN-FILE !  -1 SEEN-FILE !  -1 SEEN-LINE !
   0 t HITS VEC:COUNT 0 ?do
      t i HIT {: h:^ :}
      h HIT-FILE @ SEEN-FILE @ =  h HIT-LINE @ SEEN-LINE @ =  and 0=
      if t h q execute if
         h HIT-FILE @ SEEN-FILE !  h HIT-LINE @ SEEN-LINE !
         t h HIT-FILE @ SHOW-FILE
         t h HIT-FILE @ h HIT-LINE @ .LINE  1+
      then then
   loop ;

: .NOTES ( ^tree -- ) {: t:^ :}
   t STOPS VEC:COUNT 0 ?do
      t t STOPS i VEC:AT @ t STOPS i 1+ VEC:AT @ .PLACE
      s" : not scanned past here" type cr
   2 +loop
   t UNREAD VEC:COUNT 0 ?do
      t UNREAD i VEC:AT @ {: a:n :}
      t NAMES VEC:BYTES a t UNREAD i 1+ VEC:AT @ a - STR:SLICE
      t swap .SHOWN  s" : not read" type cr
   2 +loop ;

\ The engine's tree is searched as well when it is not the repository's.
: ENGINE? ( -- bool )
   IN-REPO? 0= if true exit then
   SOURCE-ROOT:ENGINE$ REPO @ STR:= 0= ;

: .NONE ( str bool -- ) {: what:str engine:bool :}
   ASKED @ type  what type
   IN-REPO? if REPO @ type  engine if s"  or " type then then
   engine if SOURCE-ROOT:ENGINE$ type then
   cr ;

\ The tree whose definitions answer and whether it has one: the
\ repository's, else the engine's.
: DEF-TREE ( -- ^tree bool )
   IN-REPO? if
      WORKING REPO @ true SCAN
      WORKING DEF-COUNT 0 > if WORKING true exit then
   then
   ENGINE? 0= if WORKING false exit then
   ENGINE-TREE SOURCE-ROOT:ENGINE$ false SCAN
   ENGINE-TREE ENGINE-TREE DEF-COUNT 0 > ;

\ Each line of t holding a top-level mention that stands in for a
\ definition, once; whether there is one.
: .STANDS ( ^tree -- bool ) [: STANDS-IN? ;] .LINES 0 > ;

\ Prints the answer; true when the engine's tree's notes belong to it.
: LOCATE-ANSWER ( -- bool )
   DEF-TREE {: t:^ found:bool :}
   found if t .BLOCKS  t TREE-REL @ 0= exit then
   WORKING .STANDS if false exit then
   ENGINE? if ENGINE-TREE .STANDS if true exit then then
   s" : no definition in " ENGINE? .NONE  ENGINE? ;

\ ---- WHERE

\ Hit h of the working tree sits on the line of a definition numbered in xs.
: ON-LIST? ( ^hit ^VEC:vector<n> -- bool ) {: h:^ xs:^ :}
   xs VEC:COUNT 0 ?do
      WORKING xs i VEC:AT @ HIT {: d:^ :}
      d HIT-FILE @ h HIT-FILE @ =  d HIT-LINE @ h HIT-LINE @ =  and
      if WORKING d DEFINES? if true unloop exit then then
   loop
   false ;

: ON-DEF? ( ^hit -- bool ) {: h:^ :}
   h WORKING DEFS ON-LIST? if true exit then
   h WORKING EXPORTS ON-LIST? ;

: .DEF-LINES ( ^tree -- ) {: t:^ :}
   -1 SHOWN-FILE !
   t HITS VEC:COUNT 0 ?do
      t i HIT {: h:^ :}
      t h DEFINES? if
         t h HIT-FILE @ SHOW-FILE  t h HIT-FILE @ h HIT-LINE @ .LINE
      then
   loop ;

: USE? ( ^tree ^hit -- bool ) {: t:^ h:^ :}
   t h BELONGS? 0= if false exit then
   h ON-DEF? 0= ;

: WHERE-ANSWER ( -- bool )
   DEF-TREE {: t:^ found:bool :}
   found if t .DEF-LINES cr then
   WORKING [: USE? ;] .LINES 0= found 0= and if
      s" : no use in " false .NONE
   then
   found t TREE-REL @ 0= and ;

: LOCATE-ALL ( -- )
   SOURCE-ROOT:CWD$ REPO-OF REPO !
   LOCATE-ANSWER  WORKING .NOTES  if ENGINE-TREE .NOTES then ;

: WHERE-ALL ( -- )
   SOURCE-ROOT:CWD$ REPO-OF REPO !
   IN-REPO? 0= if
      ASKED @ type  s" : no repository holds " type
      SOURCE-ROOT:CWD$ type cr exit
   then
   WHERE-ANSWER  WORKING .NOTES  if ENGINE-TREE .NOTES then ;

public

\ Prints each definition of the word s names: a header, then its lines
\ from the comment above through the next blank line, as `PATH:LINE:TEXT`.
: LOCATE-NAME ( str -- )
   ASK  [: LOCATE-ALL ;] [: FORGET ;] finally ;

\ Prints the word s names' definition lines, a blank line, then each other
\ line of the repository that mentions it, once, as `PATH:LINE:TEXT`.
: WHERE-NAME ( str -- )
   ASK  [: WHERE-ALL ;] [: FORGET ;] finally ;

private

\ The REPL's word, the source token t, has no name after it. It is written
\ through its help, and the caller stops it.
: NO-NAME ( str -- ) {: t:str :}
   t s" the name of the word to find"
   t s" no name follows" REJECTION:MISSING-OPERAND
   s" write the word after it, as in `" REJECTION:EMIT-STR
   t REJECTION:EMIT-STR  s"  NAME`" REJECTION:EMIT-STR ;

\ The name after the REPL's word: the token cells hold the word until
\ parse-name moves them.
: OPERAND ( -- str )
   SRCLOC:TOKEN$ >str {: t:str :}
   parse-name dup STR:LEN 0= if
      t NO-NAME  EXIT-STATUS:REJECTED REJECTION:STOP
   then ;

global

\ `LOCATE NAME` prints what LOCATE-NAME prints for NAME.
: LOCATE ( -- ) OPERAND LOCATE-NAME ;
parses: LOCATE 1

\ `WHERE NAME` prints what WHERE-NAME prints for NAME.
: WHERE ( -- ) OPERAND WHERE-NAME ;
parses: WHERE 1

;package
