\ spec-cite-test.f - every citation of a Habu source line in a tracked file
\ under spec/ names a line holding the word it cites, so a change above the
\ line cannot leave a spec pointing past it unseen. A citation is
\ `WORD path:N` or `WORD path:N-M`, on one line of the spec: the path from the
\ repository's root, WORD the token before it, one space apart, less a leading
\ `(` or backquote, and a word of code on line N, the range's first: a token
\ the source lexer (LINT-LEX) reads as a word there, never a comment's or a
\ string literal's text, matched ignoring case, as the reader does, and a
\ `PKG:` prefix on either side; line M is in the file. One
\ citation per word: no bare `:N` and no comma list. A `:` before a digit
\ starts a citation; its path is the bytes before it up to one no path holds.
\ Zen's sources are cited by word and Zen path with no line (`OWN-JOINED in
\ Zen's src/native-chain.f`): a line on a path after `Zen's` is rejected. The
\ test fails on a citation with no word, a bare `:N`, a missing file, a Zen
\ line, a bare number after it (`path:N, M`, `path:N and M`), a word not on
\ line N or a range past the file's end. A stale one names every line that
\ holds the word now, its definitions apart from its other occurrences: the
\ check cannot tell a definition's cite from a use's, as either passes on any
\ line that holds the word.
\ Each cited file is read once. The tracked files are the ones `jj file list`
\ names.

require src/core/exit-status.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/source-lex.f
require src/lib/test/assert.f
require src/lib/test/runner.f

package SPEC-CITE-TEST
private

create JJ PATH-CAP allot   variable JJ-U
TYPED-VARIABLE OUT str               \ the tracked spec files, a line each
TYPED-VARIABLE SPEC str              \ the spec file being read
variable LINE#                       \ the number of its line being read
TYPED-VARIABLE TEXT ^VEC:vector<u8>  \ the spec file's bytes
TYPED-VARIABLE MSG ^VEC:vector<u8>   \ a failure's text
TYPED-VARIABLE KEYS ^VEC:vector<u8>  \ the cited paths' bytes, end to end
TYPED-VARIABLE KEY-AT ^VEC:vector<n> \ a path's offset in KEYS
TYPED-VARIABLE KEY-LEN ^VEC:vector<n>
TYPED-VARIABLE BODIES ^VEC:vector<u8>   \ the cited files' bytes, end to end
TYPED-VARIABLE BODY-AT ^VEC:vector<n>   \ a file's offset in BODIES
TYPED-VARIABLE BODY-LEN ^VEC:vector<n>  \ -1 for a path that names no file
TYPED-VARIABLE WANT str              \ the word a walk looks for
TYPED-VARIABLE PREV str              \ the token before the one a walk reads
variable WANT#                       \ the line its citation names
variable AT#                         \ the line of the walk's last hit, 0 for none
variable DEF                         \ ... one right after a definer
variable ON                          \ line WANT# holds WANT
TYPED-VARIABLE DEFS ^VEC:vector<n>   \ the lines that define WANT
TYPED-VARIABLE USES ^VEC:vector<n>   \ the other lines that hold WANT

: +$ ( str -- ) MSG @ VEC:APPEND ;
: LINE+ ( n -- ) FMT:INT$ +$ ;

: FAIL ( -- )
   MSG @ VEC:BYTES T-ASSERT-DETAIL  MSG @ 0 VEC:RESIZE ;

\ The spec's file and line, as a diagnostic places them.
: PLACE+ ( -- )
   SPEC @ +$ s" :" +$ LINE# @ LINE+ s" : " +$ ;

\ ---- the cited files ---------------------------------------------------------

: KEY$ ( n -- str ) {: r:n :}
   KEYS @ VEC:BYTES STR:DATA  KEY-AT @ r VEC:AT @ +
   KEY-LEN @ r VEC:AT @  >str ;

: BODY-LEN@ ( n -- n ) BODY-LEN @ swap VEC:AT @ ;

: BODY$ ( n -- str ) {: r:n :}
   BODIES @ VEC:BYTES STR:DATA  BODY-AT @ r VEC:AT @ +
   r BODY-LEN@  >str ;

\ The cited file's entry, read on its first citation.
: CACHED ( str -- n ) {: p:str :}
   KEY-AT @ VEC:COUNT 0 ?do
      i KEY$ p STR:= if i unloop exit then
   loop
   KEYS @ VEC:COUNT KEY-AT @ VEC:PUSH !
   p STR:LEN KEY-LEN @ VEC:PUSH !
   p KEYS @ VEC:APPEND
   BODIES @ VEC:COUNT {: at:n :}
   at BODY-AT @ VEC:PUSH !
   p BODIES @ FS:READ-FILE+ if BODIES @ VEC:COUNT at - else -1 then
   BODY-LEN @ VEC:PUSH !
   KEY-AT @ VEC:COUNT 1- ;

\ ---- a word on a line --------------------------------------------------------

\ The token without a `PKG:` prefix: the bytes after its last colon, when
\ one stands inside it.
: NAME ( str -- str ) {: s:str :}
   s STR:LEN 2 -
   begin dup 0 > if s STR:DATA over + c@ [char] : <> else false then
   while 1- repeat {: k:n :}
   k 0 > if s k 1+ s STR:LEN k 1+ - STR:SLICE exit then
   s ;

: SAME? ( str str -- bool ) NAME swap NAME STR:=CI ;

\ The words that define the name after them, as the cited words are defined.
: DEFINER? ( str -- bool ) {: t:str :}
   t s" :" STR:=  t s" constant" STR:=CI or  t s" variable" STR:=CI or
   t s" create" STR:=CI or  t s" defer" STR:=CI or
   t s" +FIELD" STR:=CI or  t s" FSM:DEFINE" STR:=CI or
   t s" TYPED-VARIABLE" STR:=CI or ;

\ The last hit's line, in DEFS or USES, and ON when it is line WANT#.
: FLUSH ( -- )
   AT# @ 0= if exit then
   AT# @ WANT# @ = if true ON ! then
   AT# @  DEF @ if DEFS else USES then @ VEC:PUSH !
   0 AT# !  false DEF ! ;

\ Token k: a hit on its line when it is a word spelling WANT, one right after
\ a definer when the word before it is one.
: SEEN ( n -- ) {: k:n :}
   k LINT-LEX:KIND@ LINT-LEX:WORD <> if exit then
   k LINT-LEX:TOKEN {: t:str :}
   t WANT @ SAME? if
      k LINT-LEX:LINE@ AT# @ <> if FLUSH  k LINT-LEX:LINE@ AT# ! then
      PREV @ DEFINER? if true DEF ! then
   then
   t PREV ! ;

\ Reads the file's words for the word: ON, DEFS and USES.
: WALK ( str str n -- ) {: s:str w:str n:n :}
   n WANT# !  w WANT !  s" " PREV !
   0 AT# !  false DEF !  false ON !  DEFS @ 0 VEC:RESIZE  USES @ 0 VEC:RESIZE
   s LINT-LEX:SOURCE
   LINT-LEX:COUNT 0 ?do i SEEN loop
   FLUSH ;

\ ---- a citation --------------------------------------------------------------

: DIGIT-AT? ( str n -- bool ) {: s:str k:n :}
   k s STR:LEN < if s STR:DATA k + c@ STR:DIGIT? else false then ;

\ Byte k is a `:` before a digit.
: CITE? ( str n -- bool ) {: s:str k:n :}
   s STR:DATA k + c@ [char] : <> if false exit then
   s k 1+ DIGIT-AT? ;

: DIGITS-END ( str n -- n ) {: s:str k:n :}
   k begin s over DIGIT-AT? while 1+ repeat ;

: NUMBER ( str -- n ) {: s:str :}
   0 s STR:LEN 0 ?do 10 * s STR:DATA i + c@ STR:DIGIT-VALUE + loop ;

\ The byte after a range's `-M` that starts at byte e, else e.
: RANGE-END ( str n -- n ) {: s:str e:n :}
   e s STR:LEN < 0= if e exit then
   s STR:DATA e + c@ [char] - <> if e exit then
   s e 1+ DIGIT-AT? 0= if e exit then
   s e 1+ DIGITS-END ;

\ A byte a cited path may hold.
: PATH-BYTE? ( n -- bool )
   dup STR:ALNUM? if drop true exit then
   dup [char] _ =  over [char] . = or  over [char] / = or  swap [char] - = or ;

\ The first byte of the path that ends before byte c.
: PATH-START ( str n -- n ) {: s:str c:n :}
   c begin dup 0 > if s STR:DATA over 1- + c@ PATH-BYTE? else false then
   while 1- repeat ;

: BLANK? ( n -- bool ) dup STR:SPACE = swap STR:TAB = or ;

\ The first byte of the token one space before byte p, -1 when none is.
: WORD-START ( str n -- n ) {: s:str p:n :}
   p 2 < if -1 exit then
   s STR:DATA p 1- + c@ STR:SPACE <> if -1 exit then
   s STR:DATA p 2 - + c@ BLANK? if -1 exit then
   p 1- begin dup 0 > if s STR:DATA over 1- + c@ BLANK? 0= else false then
   while 1- repeat ;

: OPENER? ( n -- bool ) dup [char] ( = swap [char] ` = or ;

\ The first byte from w before byte p that is no `(` or backquote.
: BARE ( str n n -- n ) {: s:str w:n p:n :}
   w begin dup p < if s STR:DATA over + c@ OPENER? else false then
   while 1+ repeat ;

\ The path that starts at byte p follows `Zen's `.
: ZEN? ( str n -- bool ) {: s:str p:n :}
   p 6 < if false exit then
   s p 6 - 6 STR:SLICE s" Zen's " STR:= ;

: BARE-CITE ( str -- )
   PLACE+ +$ s"  has no path: write WORD path:N, the path from the" +$
   s"  repository's root" +$ FAIL ;

: ZEN-CITE ( str -- )
   PLACE+ +$ s"  is a line of Zen's: cite Zen's sources by word and" +$
   s"  path, with no line" +$ FAIL ;

: WORDLESS ( str -- )
   PLACE+ +$ s"  names no word: write WORD path:N, WORD a token on" +$
   s"  line N" +$ FAIL ;

: MISSING ( str -- )
   PLACE+ +$ s"  names no file: write the path from the repository's" +$
   s"  root" +$ FAIL ;

\ The lines of v as `path:L`, a comma apart.
: AT-LINES ( ^VEC:vector<n> str -- ) {: v:^VEC:vector<n> p:str :}
   v VEC:COUNT 0 ?do
      i 0<> if s" , " +$ then
      p +$ s" :" +$ v i VEC:AT @ LINE+
   loop ;

: STALE ( str str str -- ) {: c:str w:str p:str :}
   PLACE+ c +$ s"  is stale; " +$ w +$
   DEFS @ VEC:COUNT 0= USES @ VEC:COUNT 0= and if
      s"  is not in the file" +$ FAIL exit
   then
   DEFS @ VEC:COUNT 0<> if
      s"  is defined at " +$ DEFS @ p AT-LINES
      USES @ VEC:COUNT 0<> if s"  and also occurs at " +$ USES @ p AT-LINES then
   else s"  occurs at " +$ USES @ p AT-LINES then
   FAIL ;

\ The file's lines: its newlines, and one more when it ends without one.
: LINES ( str -- n ) {: s:str :}
   s 10 STR:COUNT-CHAR
   s STR:LEN 0= if exit then
   s STR:DATA s STR:LEN 1- + c@ 10 <> if 1+ then ;

: PAST ( str n -- ) {: c:str lines:n :}
   PLACE+ c +$ s"  ends past the file's last line, " +$ lines LINE+ FAIL ;

\ Checks the cited line's word and the range's end: WORD path:N-M is cite,
\ the path's bytes p, M last, N itself when no range follows.
: CHECKED ( str str str n n -- ) {: c:str w:str p:str n:n last:n :}
   p CACHED {: r:n :}
   r BODY-LEN@ 0< if c MISSING exit then
   r BODY$ w n WALK
   ON @ 0= if c w p STALE exit then
   r BODY$ LINES {: lines:n :}
   last lines > if c lines PAST then ;

: SEP? ( n -- bool )
   dup STR:SPACE =  over [char] , = or  swap [char] ; = or ;

: SEPS-END ( str n -- n ) {: s:str k:n :}
   k begin dup s STR:LEN < if s STR:DATA over + c@ SEP? else false then
   while 1+ repeat ;

\ The byte after a bare number, or range, that follows the citation ending
\ at byte f past commas, spaces and an `and`; f when none does.
: LIST-END ( str n -- n ) {: s:str f:n :}
   s f SEPS-END {: g:n :}
   g 4 + s STR:LEN <= if
      s g 4 STR:SLICE s" and " STR:= if s g 4 + SEPS-END else g then
   else g then {: h:n :}
   h f = if f exit then
   s h DIGIT-AT? 0= if f exit then
   s s h DIGITS-END RANGE-END ;

: LISTED ( str -- )
   PLACE+ +$ s"  is a list: cite each line as WORD path:N, one word each" +$
   FAIL ;

\ The citation whose `:` is byte k of line s; the byte after its numbers.
: CITE ( str n -- n ) {: s:str k:n :}
   T-NEXT
   s k 1+ DIGITS-END {: e:n :}
   s e RANGE-END {: f:n :}
   s k PATH-START {: p:n :}
   p k = if s k f k - STR:SLICE BARE-CITE f exit then
   s p f p - STR:SLICE {: at:str :}
   s f LIST-END {: g:n :}
   g f > if s p g p - STR:SLICE LISTED g exit then
   s p ZEN? if at ZEN-CITE f exit then
   s p WORD-START {: w:n :}
   w 0< if at WORDLESS f exit then
   s w p 1- BARE {: b:n :}
   b p 1- = if at WORDLESS f exit then
   s b p 1- b - STR:SLICE {: word:str :}
   s b f b - STR:SLICE {: cite:str :}
   s k 1+ e k 1+ - STR:SLICE NUMBER {: n:n :}
   f e > if s e 1+ f e 1+ - STR:SLICE NUMBER else n then {: last:n :}
   cite word  s p k p - STR:SLICE  n last  CHECKED f ;

: SPEC-LINE ( str -- ) {: s:str :}
   1 LINE# +!
   0 begin dup s STR:LEN 1- < while
      s over CITE? if s swap CITE else 1+ then
   repeat drop ;

: SPEC-FILE ( str -- ) {: p:str :}
   p STR:LEN 0= if exit then
   p SPEC !  0 LINE# !  p T-LABEL
   TEXT @ 0 VEC:RESIZE
   p TEXT @ FS:READ-FILE+ 0= if
      T-NEXT p +$ s"  is tracked but cannot be read" +$ FAIL exit
   then
   TEXT @ VEC:BYTES 10 [: SPEC-LINE ;] STR:EACH-SPLIT ;

: JJ$ ( -- str ) JJ JJ-U @ >str ;

\ The tracked files under spec/, as jj lists them from the root's last
\ snapshot: taking one would record the files other tests of the suite write
\ meanwhile in the working-copy commit.
: TRACKED-LIST ( -- )
   s" jj" JJ FIND-EXECUTABLE MATCH option
      none OF
         s" spec-cites: jj, which lists the tracked files, is not on PATH"
         EXIT-STATUS:FAILURE die ENDOF
      some OF JJ-U ! ENDOF
   ;MATCH
   PROC-ARGV-RESET
   s" file" PROC-ARGV+  s" list" PROC-ARGV+  s" --ignore-working-copy" PROC-ARGV+
   s" --color" PROC-ARGV+  s" never" PROC-ARGV+
   s\" glob:\"spec/**\"" PROC-ARGV+
   JJ$ GT-RUN
   GT-OUTCOME@ PROCESS:ENDING>RC RC>N 0<> if
      GT-ERR$ type  s" spec-cites: jj file list failed" EXIT-STATUS:FAILURE die
   then
   GT-OUT$ OUT ! ;

: U8S ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: NS ( -- ^VEC:vector<n> ) HEAP:ALLOCATOR 0 [type] n VEC:NEW ;

public

: MAIN ( -- )
   T-RESET
   U8S TEXT !  U8S MSG !  U8S KEYS !  U8S BODIES !  NS DEFS !  NS USES !
   NS KEY-AT !  NS KEY-LEN !  NS BODY-AT !  NS BODY-LEN !
   TRACKED-LIST
   OUT @ 10 [: SPEC-FILE ;] STR:EACH-SPLIT
   TEXT @ VEC:DELETE  MSG @ VEC:DELETE  KEYS @ VEC:DELETE  BODIES @ VEC:DELETE
   KEY-AT @ VEC:DELETE  KEY-LEN @ VEC:DELETE
   BODY-AT @ VEC:DELETE  BODY-LEN @ VEC:DELETE
   DEFS @ VEC:DELETE  USES @ VEC:DELETE  LINT-LEX:RELEASE
   T-REPORT ;

MAIN

;package
