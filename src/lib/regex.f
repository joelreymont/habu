\ regex.f - regular expressions, package REGEX, matched with no backtracking.
\ COMPILE reads a UTF-8 pattern into a program; MATCH? answers whether the
\ program matches anywhere in a UTF-8 text, and WHOLE? whether it matches
\ the whole text, in time the text's length times the program's size.
\
\ DIALECT. ECMA-262 with the u flag, as JSON Schema 2020-12's `pattern` asks,
\ over code points: literal characters; `.`, any code point but U+000A,
\ U+000D, U+2028 and U+2029; `^` and `$`, the text's start and end; `|`;
\ `( )` and `(?: )`, which capture nothing; `*` `+` `?` `{n}` `{n,}` `{n,m}`,
\ each optionally followed by `?`, which gives the same answer; classes `[ ]`
\ and `[^ ]` with ranges, `-` literal first or last; the escapes `\t \n \v \f
\ \r`, `\0` not before a digit, `\uXXXX` (a high and low surrogate pair in
\ sequence is one code point), `\u{X...}` up to 10FFFF, `\d \D \w \W \s \S`
\ (`\s` is ECMA's WhiteSpace and LineTerminator), and `\` before any of
\ `^ $ \ . * + ? ( ) [ ] { } | / -`; in a class `\b` is U+0008. `(?i:X)`,
\ ECMAScript 2025's modifier, matches X ignoring case as the u and i flags
\ do: a literal, class or range takes a code point whose simple case folding
\ is a member's, and `\w` gains ſ and K (U+212A), which fold into it; `.`
\ and `\d \D \s \S` are unchanged. COMPILE rejects the rest:
\ backreferences, lookahead, lookbehind, named groups, any other modifier,
\ `\b \B \p \P \c`, any other escape, an unbalanced group or class, a
\ quantifier with nothing to repeat, `{n,m}` with m < n or a count a cell
\ does not hold, a reversed range, and a byte that is not UTF-8.
\
\ COMPILE reads the pattern in one pass with no recursion, a stack of open
\ groups in a scratch arena, into a tree whose nodes know their instruction
\ counts; it then lays out Thompson's construction as an instruction array, a
\ split's targets known from the sizes. Under `(?i:` a literal is a class,
\ and each class is closed over simple case folding in two passes over
\ Unicode's folding table: the first adds the folding of each member, the
\ second each code point that folds to a member, so MATCH? compares code
\ points alone. The layout runs on an explicit stack of work in the scratch
\ arena, a node to lay out or a split or jump to put, so nothing recurses as
\ deep as the pattern nests.
\ MATCH? and WHOLE? are a Pike VM: the threads at a text offset are a list
\ of program counters, each added once per offset through a generation mark
\ per instruction. For MATCH? a new thread starts at every offset and any
\ accept answers; for WHOLE? one starts at offset 0 alone, only an accept
\ at the text's end answers, and the run ends once no thread lives. The
\ closure over split, jump and the assertions runs on an explicit stack the
\ program's size bounds, so nothing recurses as deep as the text is long.
\
\ CONTRACT. A rejected pattern throws E-PATTERN through REASON:THROW with the
\ text `C: expected X, found Y; fix`, C the 1-based byte column of Y. Y is
\ one character or a run cut at 32 bytes with `...`, made visible; a byte
\ that is no UTF-8 character as `byte $HH`; or `the end of the pattern`. A text byte that
\ starts no valid UTF-8 sequence reads as U+FFFD. A counted repetition
\ repeats its operand's code, so a program's size is the product of its
\ nested counts; memory COMPILE, MATCH? or WHOLE? cannot have throws its
\ code. MATCH?, WHOLE? and FIND-FROM serve a pending TASK:HALT at each text
\ offset, so a halted task's match ends within one offset's step.
\ STORAGE CLASS. CALLER-OWNED: a program lives in the arena COMPILE was
\ given, read-only after COMPILE. MATCH? and WHOLE? keep no state; the
\ scratch of each is one MEM:WITH-BYTES scope, freed on every path.

require src/lib/error.f
require src/lib/fmt.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/allocator.f
require src/lib/arena.f
require src/lib/utf8-scalar.f
require src/lib/utf16.f
require src/lib/reason.f
require src/lib/sort.f
require src/lib/task.f
require src/lib/unicode/table.f
require src/lib/unicode/simple-fold-data.f
require src/lib/unicode/case-data.f

package REGEX
private

-9940 constant E-FIRST
-9949 constant E-LAST

ENUM opcode single class any start end split jump save accept ;ENUM

\ x: single's code point, class's pair count, split's and jump's target; y:
\ split's other target. ranges: class's lo hi pairs, ascending, not touching,
\ none for no pairs.
STRUCTURE inst DERIVE addr
   FIELD op opcode
   FIELD x n
   FIELD y n
   FIELD ranges nullable<n>
   FIELD negated bool
;STRUCTURE

public

-9940 s" the pattern is not one the regular expression dialect takes"
ERROR:CODE E-PATTERN

ENUM mode text lines capture-text capture-lines ;ENUM
-9941 s" regex search exceeded its deadline" ERROR:CODE E-TIME
-9942 s" regex search starts inside a UTF-8 scalar" ERROR:CODE E-START

STRUCTURE regex OPAQUE
   FIELD code ^inst
   FIELD size n
;STRUCTURE

private

1 constant LONGEST
2 constant SHORTEST
LONGEST SHORTEST or constant MIXED

$10FFFF constant MOST-POINT
$FFFD constant REPLACEMENT
$5C constant BACKSLASH
-1 constant UNBOUNDED
\ Sizes stop here, so none wraps: the arena rejects a program this large
\ with E-MEM-MAP.
MEM-MAX-N INST-BYTES / 4 / constant SIZE-CAP
\ The most pairs one class byte adds: `\S` adds 11 for its 2 bytes.
6 constant PAIRS-PER-BYTE

CAST: >INSTS ( ^u8 -- ^inst )


\ ---- the tree --------------------------------------------------------------

ENUM kind atom sequence choice counted ;ENUM

\ An atom's op, x, ranges and negated are inst's; members link from first
\ through next; counted repeats first x to y times; size counts instructions.
STRUCTURE node DERIVE addr
   FIELD form kind
   FIELD op opcode
   FIELD x n
   FIELD y n
   FIELD ranges nullable<n>
   FIELD negated bool
   FIELD first nullable<node>
   FIELD next nullable<node>
   FIELD size n
;STRUCTURE

\ An open group. last is seq's last member, none before the first;
\ repeatable is whether a quantifier may follow it; fold is whether it
\ matches ignoring case; outer is the group around it, none for the pattern.
STRUCTURE frame DERIVE addr
   FIELD capture n
   FIELD choice ^node
   FIELD seq ^node
   FIELD last nullable<node>
   FIELD repeatable bool
   FIELD fold bool
   FIELD outer nullable<frame>
;STRUCTURE

STRUCTURE preset DERIVE addr
   FIELD name str
   FIELD ranges ^n
   FIELD count n
   FIELD inverse bool
   FIELD next nullable<preset>
;STRUCTURE
ARENA PRESETS preset

\ The pattern, the offset read next, the innermost open group, and the
\ pairs of the class being read.
STRUCTURE parser DERIVE addr
   FIELD src ^u8
   FIELD len n
   FIELD pos n
   FIELD scratch ^ARENA:arena
   FIELD tracked bool
   FIELD groups n
   FIELD preference n
   FIELD top ^frame
   FIELD ranges ^n
   FIELD count n
   FIELD exact ^n
   FIELD exact-count n
   FIELD presets nullable<preset>
   FIELD named bool
   FIELD classes [ str bool ^ALLOC:allocator -- nullable<VEC:vector<n>> ]
;STRUCTURE

ARENA NODES node
ARENA FRAMES frame
ARENA PARSERS parser

: TEXT@ ( ^parser n -- n ) swap PARSER-SRC @ + c@ ;
: POS ( ^parser -- n ) PARSER-POS @ ;
: SKIP ( ^parser n -- ) swap PARSER-POS +! ;
: FOLDING? ( ^parser -- bool ) PARSER-TOP @ FRAME-FOLD @ ;

\ The byte k past the offset read next, -1 past the end.
: BYTE-AT ( ^parser n -- n ) {: p:^ k:n :}
   p POS k + {: at:n :}
   at p PARSER-LEN @ >= if -1 exit then
   p at TEXT@ ;

: PEEK ( ^parser -- n ) 0 BYTE-AT ;

\ The byte width of the character at offset at, 1 for a byte that starts
\ none, 0 at the end.
: WIDTH ( ^parser n -- n ) {: p:^ at:n :}
   at p PARSER-LEN @ >= if 0 exit then
   p PARSER-SRC @ p PARSER-LEN @ >str at UTF8:NEXT
   MATCH UTF8:scalar-step
      scalar OF nip at - ENDOF
      raw-byte OF 2drop 1 ENDOF
   ;MATCH ;


\ ---- rejections ------------------------------------------------------------

\ A byte a found text never shows as itself.
: RAW? ( n -- bool ) {: b:n :} b $20 < b $7F >= or ;

\ The bytes of the token a found text keeps.
: KEPT ( str -- str )
   dup STR:DATA swap REASON:QUOTE-MOST UTF8:FIT >str ;

: PUT-FOUND ( ^parser n n -- ) {: p:^ at:n u:n :}
   u 0= if s" the end of the pattern" REASON:APPEND exit then
   p PARSER-SRC @ at + {: tok:^ :}
   u 1 = tok c@ RAW? and if tok c@ REASON:BYTE exit then
   tok u >str KEPT {: kept:str :}
   kept  kept STR:LEN u <  REASON:QUOTE ;

\ Throws E-PATTERN with the text `C: expected e, found Y; f`, Y the u bytes at
\ offset at, the pattern's end when u is 0.
: REJECT ( ^parser n n str str -- )
   {: p:^ at:n u:n e:str f:str :}
   REASON:OPEN
   at 1+ FMT:INT$ REASON:APPEND  s" : " REASON:APPEND
   REASON:EXPECTED e REASON:APPEND
   REASON:FOUND p at u PUT-FOUND
   REASON:FIX f REASON:APPEND
   E-PATTERN REASON:STOP ;

\ Rejects the character at the offset read next.
: REJECT-HERE ( ^parser str str -- )
   {: p:^ e:str f:str :}
   p p POS  p p POS WIDTH  e f REJECT ;

: REJECT-END ( ^parser str str -- )
   {: p:^ e:str f:str :}
   p p PARSER-LEN @ 0 e f REJECT ;

: NOT-UTF8 ( ^parser -- )
   s" a UTF-8 character" s" write the pattern as UTF-8" REJECT-HERE ;

: STRAY ( ^parser -- )
   s" a character, class or group"
   s" put `\` before it to match the character" REJECT-HERE ;

: NOTHING-TO-REPEAT ( ^parser -- )
   s" a character, class or group before the quantifier"
   s" put `\` before it to match the character" REJECT-HERE ;

: UNCLOSED-GROUP ( ^parser -- )
   s" `)` to close a group" s" close each `(` with `)`" REJECT-END ;

: UNCLOSED-CLASS ( ^parser -- )
   s" `]` to close a class"
   s" close the class with `]`, or write `\[` to match `[`" REJECT-END ;

: UNCLOSED-BRACE ( ^parser -- )
   s" `}` to close the quantifier"
   s" write `{n}`, `{n,}` or `{n,m}`" REJECT-HERE ;

: NO-COUNT ( ^parser -- )
   s" a count"
   s" write `{n}`, `{n,}` or `{n,m}`, or `\{` to match `{`"
   REJECT-HERE ;

: TOO-BIG ( ^parser n n -- )
   s" a count a cell holds" s" write a smaller count" REJECT ;

: FEWER ( ^parser n n -- )
   s" a most count no less than the least"
   s" write the smaller count first" REJECT ;

: LOOKAHEAD ( ^parser n -- )
   3 s" a group other than a lookahead"
   s" rewrite the pattern without it" REJECT ;

: LOOKBEHIND ( ^parser n -- )
   4 s" a group other than a lookbehind"
   s" rewrite the pattern without it" REJECT ;

: NAMED ( ^parser n -- )
   3 s" a group without a name"
   s" write `(` or `(?:` in its place" REJECT ;

: NOT-COLON ( ^parser -- )
   s" `:` or `i:` after `(?`"
   s" write `(?:` for a group that captures nothing, or `(?i:` for one that ignores case"
   REJECT-HERE ;

: NOT-I-COLON ( ^parser -- )
   s" `:` after `(?i`"
   s" write `(?i:` for a group that ignores case; no other modifier is taken"
   REJECT-HERE ;

: BACKREFERENCE ( ^parser n n -- )
   s" an escape other than a backreference"
   s" repeat the group's pattern in place of the reference" REJECT ;

: BOUNDARY ( ^parser n -- )
   2 s" an escape other than a word boundary"
   s" rewrite the pattern without it" REJECT ;

: PROPERTY ( ^parser n -- )
   2 s" an escape other than a Unicode property"
   s" write the property's characters as a class of ranges" REJECT ;

: CONTROL ( ^parser n -- )
   2 s" an escape other than a control letter"
   s" write the character as `\uXXXX`" REJECT ;

: OTHER-ESCAPE ( ^parser n n -- )
   s" an escape the dialect takes"
   s" write the character itself or as `\uXXXX`" REJECT ;

: ZERO-DIGIT ( ^parser n -- )
   3 s" `\0` with no digit after it"
   s" write `\u0000` for the NUL character" REJECT ;

: TRAILING-BACKSLASH ( ^parser -- )
   s" a character after `\`" s" write `\\` to match `\`" REJECT-END ;

: NOT-HEX ( ^parser -- )
   s" a hex digit"
   s" write `\uXXXX` or `\u{X...}` with hex digits" REJECT-HERE ;

: PAST-UNICODE ( ^parser n n -- )
   s" a code point at most 10FFFF"
   s" write a code point Unicode assigns" REJECT ;

: UNCLOSED-POINT ( ^parser -- )
   s" `}` to close `\u{`" s" write `\u{X...}`" REJECT-HERE ;

: REVERSED ( ^parser n n -- )
   s" a range end no less than its start"
   s" write the range's lower end first" REJECT ;

: SET-END ( ^parser n n -- )
   s" a character as the range's end"
   s" write `\-` to match `-`" REJECT ;

: SET-START ( ^parser -- )
   s" a class escape alone, not a range's start"
   s" write `\-` to match `-`" REJECT-HERE ;


\ ---- reading characters ----------------------------------------------------

\ The code point at the offset read next and its byte width.
: DECODE ( ^parser -- n n ) {: p:^ :}
   p PARSER-SRC @ p PARSER-LEN @ >str p POS UTF8:NEXT
   MATCH UTF8:scalar-step
      scalar OF p POS - ENDOF
      raw-byte OF 2drop p NOT-UTF8 ENDOF
   ;MATCH ;

: TAKE-POINT ( ^parser -- n ) {: p:^ :}
   p DECODE p swap SKIP ;

: DIGIT? ( n -- bool ) dup [char] 0 >= swap [char] 9 <= and ;

\ A hex digit's value, -1 for any other byte.
: HEX ( n -- n ) {: b:n :}
   b DIGIT? if b [char] 0 - exit then
   b $20 or {: c:n :}
   c [char] a >= c [char] f <= and if c [char] a - 10 + exit then
   -1 ;

: DIGIT-RUN ( ^parser n -- n ) {: p:^ at:n :}
   at begin
      dup p PARSER-LEN @ < if p over TEXT@ DIGIT? else false then
   while 1+ repeat
   at - ;

: HEX-RUN ( ^parser n -- n ) {: p:^ at:n :}
   at begin
      dup p PARSER-LEN @ < if p over TEXT@ HEX 0 >= else false then
   while 1+ repeat
   at - ;

\ v * 10 + d, and false when a cell does not hold it.
: SHIFT-IN ( n n -- n bool ) {: v:n d:n :}
   v MEM-MAX-N d - 10 / > if 0 false exit then
   v 10 * d + true ;

: DIGITS>N ( ^parser n n -- n ) {: p:^ at:n u:n :}
   0 at u + at ?do
      p i TEXT@ [char] 0 - SHIFT-IN
      0= if drop p at u TOO-BIG then
   loop ;

: READ-COUNT ( ^parser -- n ) {: p:^ :}
   p POS {: at:n :}
   p at DIGIT-RUN {: u:n :}
   u 0= if p NO-COUNT then
   p at u DIGITS>N
   p u SKIP ;


\ ---- escapes ---------------------------------------------------------------

ENUM charset digit word space ;ENUM

ENUM escaped
   VARIANT one FIELD point n ;VARIANT
   VARIANT many FIELD which charset FIELD inverse bool ;VARIANT
   VARIANT named FIELD name str ;VARIANT
;ENUM

: SET-LETTER? ( n -- bool ) $20 or {: c:n :}
   c [char] d = c [char] w = or c [char] s = or ;

\ `\d \w \s` and, upper case, their complements.
: SET-ESCAPE ( n -- escaped ) {: c:n :}
   c $20 or {: lower:n :}
   lower [char] d = if CHARSET-DIGIT else
      lower [char] w = if CHARSET-WORD else CHARSET-SPACE then
   then
   c lower <> ESCAPED-MANY ;

\ `\t \n \v \f \r`'s code points, -1 for any other letter.
: CONTROL-LETTER ( n -- n ) {: c:n :}
   c [char] t = if 9 exit then
   c [char] n = if $A exit then
   c [char] v = if $B exit then
   c [char] f = if $C exit then
   c [char] r = if $D exit then
   -1 ;

: SYNTAX? ( n -- bool ) {: c:n :}
   s" ^$\.*+?()[]{}|/-" {: set:str :}
   set STR:LEN 0 ?do
      set STR:DATA i + c@ c = if unloop true exit then
   loop
   false ;

\ At `0` after the backslash at offset at.
: ZERO ( ^parser n -- n ) {: p:^ at:n :}
   p 1 BYTE-AT DIGIT? if p at ZERO-DIGIT then
   p 1 SKIP 0 ;

: HEX4 ( ^parser -- n ) {: p:^ :}
   0 4 0 ?do
      p PEEK HEX dup 0< if drop p NOT-HEX then
      swap 4 lshift or  p 1 SKIP
   loop ;

\ The low surrogate a `\uXXXX` at the offset read next holds, else -1.
: LOW-FOLLOWS ( ^parser -- n ) {: p:^ :}
   p 0 BYTE-AT BACKSLASH <> if -1 exit then
   p 1 BYTE-AT [char] u <> if -1 exit then
   0 6 2 ?do
      p i BYTE-AT HEX dup 0< if 2drop unloop -1 exit then
      swap 4 lshift or
   loop
   dup UTF16:LOW? 0= if drop -1 then ;

\ After `\u{`: hex digits up to MOST-POINT, then `}`.
: BRACED ( ^parser -- n ) {: p:^ :}
   p POS {: at:n :}
   p at HEX-RUN {: u:n :}
   u 0= if p NOT-HEX then
   0 at u + at ?do
      p i TEXT@ HEX swap 4 lshift or
      dup MOST-POINT > if drop p at u PAST-UNICODE then
   loop
   p u SKIP
   p PEEK [char] } <> if p UNCLOSED-POINT then
   p 1 SKIP ;

\ At `u` after the backslash.
: UNICODE ( ^parser -- n ) {: p:^ :}
   p 1 SKIP
   p PEEK [char] { = if p 1 SKIP p BRACED exit then
   p HEX4 {: hi:n :}
   hi UTF16:HIGH? 0= if hi exit then
   p LOW-FOLLOWS {: lo:n :}
   lo 0< if hi exit then
   p 6 SKIP
   hi lo UTF16:PAIR>SCALAR ;

\ An escape the dialect rejects, c the byte after the backslash at at.
: BAD-ESCAPE ( ^parser n n -- ) {: p:^ at:n c:n :}
   c DIGIT? if p at p at 1+ DIGIT-RUN 1+ BACKREFERENCE then
   c $20 or [char] b = if p at BOUNDARY then
   c $20 or [char] p = if p at PROPERTY then
   c [char] c = if p at CONTROL then
   c RAW? p at 1+ WIDTH 1 = and if p at 1+ 1 OTHER-ESCAPE then
   p at p at 1+ WIDTH 1+ OTHER-ESCAPE ;

\ At a backslash; in-class reads `\b` as U+0008.
: ESCAPE ( ^parser bool -- escaped ) {: p:^ in-class:bool :}
   p POS {: at:n :}
   p 1 SKIP
   p PEEK {: c:n :}
   c 0< if p TRAILING-BACKSLASH then
   c SET-LETTER? if p 1 SKIP c SET-ESCAPE exit then
   c CONTROL-LETTER {: v:n :}
   v 0 >= if p 1 SKIP v ESCAPED-ONE exit then
   c [char] b = in-class and if p 1 SKIP 8 ESCAPED-ONE exit then
   c [char] 0 = if p at ZERO ESCAPED-ONE exit then
   c [char] u = if p UNICODE ESCAPED-ONE exit then
   c SYNTAX? if p 1 SKIP c ESCAPED-ONE exit then
   p at c BAD-ESCAPE ;


\ ---- classes ---------------------------------------------------------------

: CELL@ ( ^n n -- n ) cells + @ ;
: CELL! ( n ^n n -- ) cells + ! ;
: PAIR-AT ( ^n n -- ^n ) 2 * cells + ;
: PAIR@ ( ^n n -- n n ) PAIR-AT dup @ swap cell+ @ ;
: PAIR! ( n n ^n n -- ) PAIR-AT {: q:^ :} q cell+ ! q ! ;

\ Room for the pairs of a class of k bytes, none taken yet.
: OPEN-RANGES ( ^parser n -- ) {: p:^ k:n :}
   p PARSER-SCRATCH @ k PAIRS-PER-BYTE * 2 + 2 * cells ARENA:ALLOC
   drop CELL-VIEW p PARSER-RANGES !
   0 p PARSER-COUNT ! NULLABLE:NONE p PARSER-PRESETS !
   0 p PARSER-EXACT-COUNT !
   p PARSER-NAMED @ p FOLDING? and if
      \ Each literal adds at most two mapped points per source byte.
      p PARSER-SCRATCH @ k 4 * cells ARENA:ALLOC drop CELL-VIEW p PARSER-EXACT !
   then ;

: ADD-RANGE ( ^parser n n -- ) {: p:^ lo:n hi:n :}
   lo hi p PARSER-RANGES @ p PARSER-COUNT @ PAIR!
   1 p PARSER-COUNT +! ;

: DIGIT-RANGES ( ^parser -- ) [char] 0 [char] 9 ADD-RANGE ;

\ Entry i's scalar for side 0, its simple case folding for side 1.
: ENTRY@ ( ^n n n -- n ) {: t:^ i:n side:n :}
   t i 2 * side + CELL@ ;

\ Whether entry i's key side is in the k pairs at r.
: ENTRY-IN? ( ^n n ^n n n -- bool ) {: r:^ k:n t:^ i:n key:n :}
   t i key ENTRY@ r k UNICODE-TABLE:IN-RANGES? ;

\ Adds each scalar outside the 4 word pairs at w that folds into them.
: FOLDED-WORDS ( ^parser ^n -- ) {: p:^ w:^ :}
   UNICODE-SIMPLE-FOLD-DATA:SIMPLE-FOLD-MAPPINGS {: t:^ m:n :}
   m 0 ?do
      w 4 t i 1 ENTRY-IN?  w 4 t i 0 ENTRY-IN? 0= and if
         p t i 0 ENTRY@ dup ADD-RANGE
      then
   loop ;

\ Ignoring case, each scalar that folds to a word character joins the set
\ before \W complements it: left in the complement, the case closure would add
\ s, S, k and K to \W.
: WORD-RANGES ( ^parser -- ) {: p:^ :}
   p PARSER-COUNT @ {: start:n :}
   p [char] 0 [char] 9 ADD-RANGE
   p [char] A [char] Z ADD-RANGE
   p [char] _ dup ADD-RANGE
   p [char] a [char] z ADD-RANGE
   p FOLDING? if p p PARSER-RANGES @ start PAIR-AT FOLDED-WORDS then ;

: SPACE-RANGES ( ^parser -- ) {: p:^ :}
   p $9 $D ADD-RANGE  p $20 $20 ADD-RANGE  p $A0 $A0 ADD-RANGE
   p $1680 $1680 ADD-RANGE  p $2000 $200A ADD-RANGE
   p $2028 $2029 ADD-RANGE  p $202F $202F ADD-RANGE
   p $205F $205F ADD-RANGE  p $3000 $3000 ADD-RANGE
   p $FEFF $FEFF ADD-RANGE ;

: SET-RANGES ( ^parser charset -- ) {: p:^ which :}
   which MATCH charset
      digit OF p DIGIT-RANGES ENDOF
      word OF p WORD-RANGES ENDOF
      space OF p SPACE-RANGES ENDOF
   ;MATCH ;

\ Adds the gap below lo, from the code point from on; answers hi + 1.
: GAP ( ^parser n n n -- n ) {: p:^ from:n lo:n hi:n :}
   lo from > if p from lo 1- ADD-RANGE then
   hi 1+ ;

\ Replaces the pairs from start, ascending and apart, with the code points
\ they leave out, in place: gap j is written after pair j is read.
: COMPLEMENT ( ^parser n -- ) {: p:^ start:n :}
   p PARSER-COUNT @ {: end:n :}
   start p PARSER-COUNT !
   0 end start ?do
      p swap p PARSER-RANGES @ i PAIR@ GAP
   loop
   {: from:n :}
   from MOST-POINT <= if p from MOST-POINT ADD-RANGE then ;

: KNOWN-CLASS ( ^parser str bool -- )
   {: p:^ name:str inv:bool :}
   p PARSER-PRESETS @ {: prev :}
   prev begin MATCH nullable
      none OF NULLABLE:NONE false ENDOF
      some OF {: item:^ :}
         item PRESET-NAME @ name STR:=
         item PRESET-INVERSE @ inv xor 0= and if exit then
         item PRESET-NEXT @ true ENDOF
   ;MATCH while repeat drop
   name p FOLDING? p PARSER-SCRATCH @ ARENA:ALLOCATOR p PARSER-CLASSES @ execute
   MATCH nullable
      none OF
         p p POS 0 s" a known named character class"
         s" choose a class supported by the caller" REJECT
      ENDOF
      some OF ENDOF
   ;MATCH {: ranges:^ :}
   ranges VEC:COUNT {: cells:n :}
   cells 1 and 0<> if
      p p POS 0 s" inclusive range pairs" s" supply a low and high for each range" REJECT
   then
   ranges 0 VEC:AT cells 2 / {: r:^ len:n :}
   p PARSER-SCRATCH @ PRESETS-NEW {: item:^ :}
   name item PRESET-NAME ! r item PRESET-RANGES ! len item PRESET-COUNT ! inv item PRESET-INVERSE !
   prev item PRESET-NEXT ! item NULLABLE:SOME p PARSER-PRESETS ! ;

: ADD-SET ( ^parser charset bool -- ) {: p:^ which inv:bool :}
   p PARSER-NAMED @ if
      p which MATCH charset
         digit OF s" digit" ENDOF word OF s" word" ENDOF space OF s" space" ENDOF
      ;MATCH inv KNOWN-CLASS exit
   then
   p PARSER-COUNT @ {: start:n :}
   p which SET-RANGES
   inv if p start COMPLEMENT then ;

\ Pair j packed into cell j, lo above hi: code points take 21 bits.
: PACK-AT ( ^n n -- ) {: r:^ j:n :}
   r j PAIR@ swap 32 lshift or  r j CELL! ;

: UNPACK-AT ( ^n n -- ) {: r:^ j:n :}
   r j CELL@ {: v:n :}
   v 32 rshift  v $FFFFFFFF and  r j PAIR! ;

\ Unpacks from the last pair, so each packed cell is read before a pair
\ covers it.
: SORT-PAIRS ( ^n n -- ) {: r:^ k:n :}
   k 0 ?do r i PACK-AT loop
   r k [: < ;] SORT:SORT!
   k 0 ?do r k 1- i - UNPACK-AT loop ;

\ Whether a pair starting at lo overlaps or touches the last of kept.
: JOINS? ( ^n n n -- bool ) {: r:^ kept:n lo:n :}
   kept 0 > if r kept 1- PAIR@ nip 1+ lo >= else false then ;

: MERGE-PAIR ( ^n n n -- n ) {: r:^ kept:n i:n :}
   r i PAIR@ {: lo:n hi:n :}
   r kept lo JOINS? if
      r kept 1- PAIR@ hi max r kept 1- PAIR!  kept exit
   then
   lo hi r kept PAIR!  kept 1+ ;

\ Whether the pairs ascend already, none overlapping or touching the next.
: APART? ( ^n n -- bool ) {: r:^ k:n :}
   k 0 ?do
      r i r i PAIR@ drop JOINS? if unloop false exit then
   loop
   true ;

\ Sorts the pairs and joins those that overlap or touch; answers how many
\ are left.
: NORMALIZE ( ^n n -- n ) {: r:^ k:n :}
   r k APART? if k exit then
   r k SORT-PAIRS
   0 k 0 ?do r swap i MERGE-PAIR loop ;


\ ---- case folding ----------------------------------------------------------

: KEYED-COUNT ( ^n n n -- n ) {: r:^ k:n key:n :}
   UNICODE-SIMPLE-FOLD-DATA:SIMPLE-FOLD-MAPPINGS {: t:^ m:n :}
   0 m 0 ?do r k t i key ENTRY-IN? if 1+ then loop ;

: PUT-POINT ( n ^n n -- n ) {: v:n dst:^ j:n :}
   v v dst j PAIR!  j 1+ ;

: COPY-PAIRS ( ^n ^n n -- ) {: from:^ dst:^ k:n :}
   k 2 * 0 ?do from i CELL@ dst i CELL! loop ;

\ The k pairs at r, ascending and apart, with the other side of each entry
\ whose key side they hold, normalized in new room.
: ADD-PARTNERS ( ^parser ^n n n -- ^n n ) {: p:^ r:^ k:n key:n :}
   r k key KEYED-COUNT k + {: room:n :}
   p PARSER-SCRATCH @ room 2 * cells ARENA:ALLOC
   drop CELL-VIEW {: dst:^ :}
   r dst k COPY-PAIRS
   UNICODE-SIMPLE-FOLD-DATA:SIMPLE-FOLD-MAPPINGS {: t:^ m:n :}
   k m 0 ?do
      r k t i key ENTRY-IN? if t i 1 key - ENTRY@ dst rot PUT-POINT then
   loop
   dst swap NORMALIZE dst swap ;

: CASE-CLOSURE ( ^parser ^n n -- ^n n ) {: p:^ r:^ k:n :}
   p r k 0 ADD-PARTNERS {: wide:^ w:n :}
   p wide w 1 ADD-PARTNERS ;


\ ---- the tree's nodes ------------------------------------------------------

\ PostgreSQL maps from the source code point(s); it does not take the
\ transitive simple-case-fold closure. The generated simple maps use
\ exactly one source and one target scalar per table entry.
: POSIX-CASE ( n ^n n -- n ) {: cp:n table:^ count:n :}
   cp table count UNICODE-TABLE:PAIR 0= if drop cp then ;

: KEEP-CASE ( ^parser n -- ) {: p:^ point:n :}
   point point p PARSER-EXACT @ p PARSER-EXACT-COUNT @ PAIR!
   1 p PARSER-EXACT-COUNT +! ;

: ADD-POINT ( ^parser n -- ) {: p:^ cp:n :}
   p PARSER-NAMED @ p FOLDING? and if
      p cp UNICODE-CASE-DATA:SIMPLE-LOWER-MAPPINGS POSIX-CASE KEEP-CASE
      p cp UNICODE-CASE-DATA:SIMPLE-UPPER-MAPPINGS POSIX-CASE KEEP-CASE
   else p cp cp ADD-RANGE then ;

: CASE-IMAGES ( ^n n ^n n ^n n -- n )
   {: r:^ k:n table:^ count:n into:^ used:n :}
   used count 0 ?do
      r k table i 0 ENTRY-IN? if
         table i 1 ENTRY@ into rot PUT-POINT
      then
   loop ;

: CASE-IMAGE-COUNT ( ^n n ^n n -- n )
   {: r:^ k:n table:^ count:n :}
   0 count 0 ?do r k table i 0 ENTRY-IN? if 1+ then loop ;

: DIRECTIONAL-CASES ( ^parser ^n n -- ^n n ) {: p:^ r:^ k:n :}
   k 0= if r k exit then
   UNICODE-CASE-DATA:SIMPLE-UPPER-MAPPINGS {: up:^ nu:n :}
   UNICODE-CASE-DATA:SIMPLE-LOWER-MAPPINGS {: lo:^ nl:n :}
   k r k up nu CASE-IMAGE-COUNT + r k lo nl CASE-IMAGE-COUNT + {: room:n :}
   p PARSER-SCRATCH @ room 2 * cells ARENA:ALLOC drop CELL-VIEW {: dst:^ :}
   r dst k COPY-PAIRS
   r k up nu dst k CASE-IMAGES {: n:n :}
   r k lo nl dst n CASE-IMAGES {: total:n :}
   dst total NORMALIZE dst swap ;

: PRESET-CAPACITY ( nullable<preset> n -- n ) {: first room:n :}
   room first begin MATCH nullable
      none OF NULLABLE:NONE false ENDOF
      some OF {: x:^ :}
         x PRESET-COUNT @ 1+ + x PRESET-NEXT @ true ENDOF
   ;MATCH while repeat drop ;

: PRESET-ADD ( ^parser ^preset -- ) {: p:^ entry:^ :}
   p PARSER-COUNT @ {: base:n :}
   entry PRESET-RANGES @ {: r:^ :}
   entry PRESET-COUNT @ 0 ?do p r i PAIR@ ADD-RANGE loop
   entry PRESET-INVERSE @ if p base COMPLEMENT then ;

\ These ranges already have their dialect's case behavior. Keep them
\ separate until ordinary literal/range folding is complete.
: MERGE-PRESETS ( ^parser ^n n -- ^n n ) {: p:^ r:^ k:n :}
   p PARSER-PRESETS @ {: first :} p PARSER-EXACT-COUNT @ {: extra:n :}
   first MATCH nullable none OF extra 0= if r k exit then ENDOF some OF drop ENDOF ;MATCH
   p PARSER-SCRATCH @ first k extra + PRESET-CAPACITY 2 * cells ARENA:ALLOC drop CELL-VIEW {: dst:^ :}
   r dst k COPY-PAIRS
   extra 0<> if p PARSER-EXACT @ dst k PAIR-AT extra COPY-PAIRS then
   dst p PARSER-RANGES ! k extra + p PARSER-COUNT !
   first begin MATCH nullable
      none OF NULLABLE:NONE false ENDOF
      some OF dup p swap PRESET-ADD PRESET-NEXT @ true ENDOF
   ;MATCH while repeat drop
   dst p PARSER-COUNT @ NORMALIZE dst swap ;

: NEW-NODE ( ^parser kind -- ^node ) {: p:^ form :}
   p PARSER-SCRATCH @ NODES-NEW {: nd:^ :}
   form nd NODE-FORM !  nd ;

: ATOM ( ^parser opcode n -- ^node ) {: p:^ op x:n :}
   p KIND-ATOM NEW-NODE {: nd:^ :}
   op nd NODE-OP !  x nd NODE-X !  1 nd NODE-SIZE !  nd ;

: CLASS-NODE ( ^parser bool -- ^node ) {: p:^ neg:bool :}
   p PARSER-RANGES @ {: r:^ :}
   r p PARSER-COUNT @ NORMALIZE {: k:n :}
   p p FOLDING? if
      p PARSER-NAMED @ if p r k DIRECTIONAL-CASES else p r k CASE-CLOSURE then
   else r k then MERGE-PRESETS {: cr:^ ck:n :}
   p OPCODE-CLASS ck ATOM {: nd:^ :}
   cr NULLABLE:SOME nd NODE-RANGES !
   neg nd NODE-NEGATED !  nd ;

: POINT-NODE ( ^parser n -- ^node ) {: p:^ cp:n :}
   p FOLDING? 0= if p OPCODE-SINGLE cp ATOM exit then
   p 1 OPEN-RANGES  p cp ADD-POINT  p false CLASS-NODE ;

: SET-NODE ( charset bool ^parser -- ^node ) {: which inv:bool p:^ :}
   p 2 OPEN-RANGES  p which inv ADD-SET  p false CLASS-NODE ;

: ESCAPED-NODE ( ^parser escaped -- ^node ) {: p:^ e :}
   e MATCH escaped
      one OF p swap POINT-NODE ENDOF
      many OF p SET-NODE ENDOF
      named OF drop p s" a class within brackets" s" enclose the class with brackets" REJECT-END ENDOF
   ;MATCH ;

: COPY-NODE ( ^parser ^node -- ^node ) {: p:^ from:^ :}
   p from NODE-FORM @ NEW-NODE {: nd:^ :}
   from NODE-OP @ nd NODE-OP !  from NODE-X @ nd NODE-X !
   from NODE-Y @ nd NODE-Y !  from NODE-RANGES @ nd NODE-RANGES !
   from NODE-NEGATED @ nd NODE-NEGATED !
   from NODE-FIRST @ nd NODE-FIRST !
   from NODE-SIZE @ nd NODE-SIZE !  nd ;

: SAT+ ( n n -- n ) + SIZE-CAP min ;

: SAT* ( n n -- n ) {: a:n b:n :}
   b 0= if 0 exit then
   a SIZE-CAP b / > if SIZE-CAP exit then
   a b * SIZE-CAP min ;

\ The sum and count with member nd added, and the member after it; false
\ past the last.
: ADD-MEMBER ( n n nullable<node> -- n n nullable<node> bool )
   {: sum:n k:n nd :}
   nd MATCH nullable
      none OF sum k NULLABLE:NONE false ENDOF
      some OF {: m:^ :}
         sum m NODE-SIZE @ SAT+  k 1+  m NODE-NEXT @ true
      ENDOF
   ;MATCH ;

\ The members' sizes added, and how many there are.
: MEMBERS ( ^node -- n n )
   0 0 rot NODE-FIRST @ begin ADD-MEMBER 0= until drop ;

: SEAL-SEQ ( ^node -- ) {: nd:^ :}
   nd MEMBERS drop nd NODE-SIZE ! ;

\ Every member but the last takes a split before it and a jump after it.
\ CLOSE-SEQ prepends alternatives. Restore the written priority before
\ layout; a tagged thread's first history wins at equal length.
: ADVANCE-CHOICE ( ^node nullable<node> -- nullable<node> ) {: nd:^ prior :}
   nd NODE-NEXT @ prior nd NODE-NEXT ! ;
: SEAL-CHOICE ( ^node -- ) {: nd:^ :}
   NULLABLE:NONE nd NODE-FIRST @ begin MATCH nullable
      none OF NULLABLE:NONE false ENDOF
      some OF {: prev item:^ :} item NULLABLE:SOME item prev ADVANCE-CHOICE true ENDOF
   ;MATCH while repeat drop nd NODE-FIRST !
   nd MEMBERS 1- 2 SAT* SAT+ nd NODE-SIZE ! ;

\ s instructions repeated least to most times.
: COUNTED-SIZE ( n n n -- n ) {: s:n least:n most:n :}
   s least SAT*
   most UNBOUNDED = if s 2 SAT+ else s 1+ most least - SAT* then
   SAT+ ;


\ ---- reading the pattern ---------------------------------------------------

: OPEN-FRAME ( ^parser nullable<frame> bool -- )
   {: p:^ outer fold:bool :}
   p PARSER-SCRATCH @ FRAMES-NEW {: f:^ :}
   0 f FRAME-CAPTURE ! fold f FRAME-FOLD !
   p KIND-CHOICE NEW-NODE f FRAME-CHOICE !
   p KIND-SEQUENCE NEW-NODE f FRAME-SEQ !
   outer f FRAME-OUTER !
   f p PARSER-TOP ! ;

: APPEND ( ^parser ^node bool -- ) {: p:^ nd:^ rep:bool :}
   p PARSER-TOP @ {: f:^ :}
   nd NULLABLE:SOME {: it :}
   f FRAME-LAST @ MATCH nullable
      none OF it f FRAME-SEQ @ NODE-FIRST ! ENDOF
      some OF it swap NODE-NEXT ! ENDOF
   ;MATCH
   it f FRAME-LAST !
   rep f FRAME-REPEATABLE ! ;

\ Seals the sequence being read into the frame's choice, which holds its
\ members last first: their order does not change an answer.
: CLOSE-SEQ ( ^frame -- ) {: f:^ :}
   f FRAME-SEQ @ {: s:^ :}
   s SEAL-SEQ
   f FRAME-CHOICE @ {: c:^ :}
   c NODE-FIRST @ s NODE-NEXT !
   s NULLABLE:SOME c NODE-FIRST ! ;

: BAR ( ^parser -- ) {: p:^ :}
   p 1 SKIP
   p PARSER-PREFERENCE @ LONGEST or p PARSER-PREFERENCE !
   p PARSER-TOP @ {: f:^ :}
   f CLOSE-SEQ
   p KIND-SEQUENCE NEW-NODE f FRAME-SEQ !
   NULLABLE:NONE f FRAME-LAST !
   false f FRAME-REPEATABLE ! ;

\ At `(?i`, at the `(`.
: IGNORE-CASE ( ^parser -- ) {: p:^ :}
   p 3 BYTE-AT [char] : <> if p 3 SKIP p NOT-I-COLON then
   p 4 SKIP ;

\ At `(?`, at the `(`: `(?:` and `(?i:` read on, answering whether the
\ group ignores case; every other form is rejected.
: GROUP-FORM ( ^parser -- bool ) {: p:^ :}
   p POS {: at:n :}
   p 2 BYTE-AT {: c:n :}
   c [char] : = if p 3 SKIP false exit then
   c [char] i = if p IGNORE-CASE true exit then
   c [char] = = c [char] ! = or if p at LOOKAHEAD then
   c [char] < <> if p 2 SKIP p NOT-COLON then
   p 3 BYTE-AT {: d:n :}
   d [char] = = d [char] ! = or if p at LOOKBEHIND then
   p at NAMED ;

: OPEN-GROUP ( ^parser -- ) {: p:^ :}
   p 1 BYTE-AT [char] ? <> p PARSER-TRACKED @ and {: capture:bool :}
   p 1 BYTE-AT [char] ? = if p GROUP-FORM else p 1 SKIP false then
   p FOLDING? or {: fold:bool :}
   p  p PARSER-TOP @ NULLABLE:SOME  fold OPEN-FRAME
   capture if 1 p PARSER-GROUPS +! p PARSER-GROUPS @ p PARSER-TOP @ FRAME-CAPTURE ! then ;

\ At `)`: closes group f, which up holds.
: CLOSE-FRAME ( ^parser ^frame ^frame -- ) {: p:^ f:^ up:^ :}
   p 1 SKIP
   f CLOSE-SEQ
   f FRAME-CHOICE @ {: c:^ :}
   c SEAL-CHOICE
   up p PARSER-TOP !
   f FRAME-CAPTURE @ dup 0= if drop p c true APPEND exit then 2 * {: slot:n :}
   p OPCODE-SAVE slot ATOM {: open:^ :} p OPCODE-SAVE slot 1+ ATOM {: close:^ :}
   c NULLABLE:SOME open NODE-NEXT ! close NULLABLE:SOME c NODE-NEXT !
   p KIND-SEQUENCE NEW-NODE {: group:^ :}
   open NULLABLE:SOME group NODE-FIRST ! group SEAL-SEQ p group true APPEND ;

\ A `)` with no group open is stray.
: CLOSE-GROUP ( ^parser -- ) {: p:^ :}
   p PARSER-TOP @ {: f:^ :}
   f FRAME-OUTER @ MATCH nullable
      none OF p STRAY ENDOF
      some OF p f rot CLOSE-FRAME ENDOF
   ;MATCH ;

: QUANTIFIER? ( n -- bool ) {: c:n :}
   c [char] * = c [char] + = or c [char] ? = or c [char] { = or ;

\ At `{`: `{n}`, `{n,}` or `{n,m}`.
: BRACES ( ^parser -- n n ) {: p:^ :}
   p 1 SKIP
   p READ-COUNT {: least:n :}
   p PEEK [char] } = if p 1 SKIP least least exit then
   p PEEK [char] , <> if p UNCLOSED-BRACE then
   p 1 SKIP
   p PEEK [char] } = if p 1 SKIP least UNBOUNDED exit then
   p POS {: at:n :}
   p READ-COUNT {: most:n :}
   most least < if p at p POS at - FEWER then
   p PEEK [char] } <> if p UNCLOSED-BRACE then
   p 1 SKIP least most ;

\ A fixed count has no match preference. Record greedy choices
\ (bit one) and reluctant choices (bit two) for captured searches.
: BOUNDS ( ^parser -- n n ) {: p:^ :}
   p PEEK {: c:n :}
   c [char] { = if p BRACES else
      p 1 SKIP
      c [char] * = if 0 UNBOUNDED else
         c [char] + = if 1 UNBOUNDED else 0 1 then
      then
   then
   p PEEK [char] ? = if p 1 SKIP SHORTEST else LONGEST then {: pref:n :}
   2dup <> if p PARSER-PREFERENCE @ pref or p PARSER-PREFERENCE ! then ;

\ Turns member l into a counted node over a copy of itself, so the member
\ list keeps its links.
: WRAP ( ^parser ^node n n -- ) {: p:^ l:^ least:n most:n :}
   p l COPY-NODE {: e:^ :}
   KIND-COUNTED l NODE-FORM !
   e NULLABLE:SOME l NODE-FIRST !
   least l NODE-X !  most l NODE-Y !
   e NODE-SIZE @ least most COUNTED-SIZE l NODE-SIZE ! ;

\ The member a quantifier repeats: the last, while it is repeatable.
: REPEATED ( ^frame -- nullable<node> ) {: f:^ :}
   f FRAME-REPEATABLE @ if f FRAME-LAST @ else NULLABLE:NONE then ;

: QUANTIFY ( ^parser -- ) {: p:^ :}
   p PARSER-TOP @ {: f:^ :}
   f REPEATED MATCH nullable
      none OF p NOTHING-TO-REPEAT ENDOF
      some OF p swap p BOUNDS WRAP ENDOF
   ;MATCH
   false f FRAME-REPEATABLE ! ;

\ With a class provider enabled, [:name:] is one bracket member.
: POSIX-START? ( ^parser n -- bool ) {: p:^ at:n :}
   p PARSER-NAMED @ at 1+ p PARSER-LEN @ < and if
      p at 1+ TEXT@ [char] : =
   else false then ;

: POSIX-END ( ^parser n -- n ) {: p:^ at:n :}
   at 2 + begin
      dup 1+ p PARSER-LEN @ >= if p UNCLOSED-CLASS then
      p over TEXT@ [char] : = if p over 1+ TEXT@ [char] ] = if exit then then
      1+
   again ;

\ At `[`: the `]` that closes it, not one in an escaped or named atom.
: CLASS-END ( ^parser -- n ) {: p:^ :}
   p POS 1+
   begin
      dup p PARSER-LEN @ >= if p UNCLOSED-CLASS then
      p over TEXT@ dup [char] ] <>
   while
      dup BACKSLASH = if drop 2 + else
      [char] [ = if p over POSIX-START? if p swap POSIX-END 2 + else 1+ then else 1+ then then
   repeat drop ;

: CLASS-ATOM ( ^parser -- escaped ) {: p:^ :}
   p PEEK BACKSLASH = if p true ESCAPE exit then
   p PEEK [char] [ = if
      p POS {: start:n :}
      p start POSIX-START? if
         p start POSIX-END {: last:n :}
         p last start - 2 + SKIP
         p PARSER-SRC @ start 2 + + last start 2 + - >str ESCAPED-NAMED exit
      then
   then
   p TAKE-POINT ESCAPED-ONE ;

\ Whether a `-` that makes a range is next.
: RANGE-DASH? ( ^parser -- bool ) {: p:^ :}
   p PEEK [char] - = p 1 BYTE-AT [char] ] <> and ;

: RANGE-END ( n ^parser n n -- ) {: hi:n p:^ at:n lo:n :}
   hi lo < if p at p POS at - REVERSED then
   p lo hi ADD-RANGE ;

: ONE-OR-RANGE ( ^parser n -- ) {: p:^ lo:n :}
   p RANGE-DASH? 0= if p lo ADD-POINT exit then
   p 1 SKIP
   p POS {: at:n :}
   p CLASS-ATOM MATCH escaped
      one OF p at lo RANGE-END ENDOF
      many OF 2drop p at p POS at - SET-END ENDOF
      named OF drop p at p POS at - SET-END ENDOF
   ;MATCH ;

: SET-ITEM ( charset bool ^parser -- ) {: which inv:bool p:^ :}
   p RANGE-DASH? if p SET-START then
   p which inv ADD-SET ;

: CLASS-ITEM ( ^parser -- ) {: p:^ :}
   p CLASS-ATOM MATCH escaped
      one OF p swap ONE-OR-RANGE ENDOF
      many OF p SET-ITEM ENDOF
      named OF p RANGE-DASH? if p SET-START then p swap false KNOWN-CLASS ENDOF
   ;MATCH ;

: CLASS ( ^parser -- ^node ) {: p:^ :}
   p p CLASS-END p POS - OPEN-RANGES
   p 1 SKIP
   p PEEK [char] ^ = dup if p 1 SKIP then {: neg:bool :}
   begin p PEEK [char] ] <> while p CLASS-ITEM repeat
   p 1 SKIP
   p neg CLASS-NODE ;

: ITEM ( ^parser -- ^node ) {: p:^ :}
   p PEEK {: c:n :}
   c [char] . = if p 1 SKIP p OPCODE-ANY 0 ATOM exit then
   c [char] [ = if p CLASS exit then
   c BACKSLASH = if p p false ESCAPE ESCAPED-NODE exit then
   c [char] ] = c [char] } = or if p STRAY then
   p p TAKE-POINT POINT-NODE ;

: ASSERTION ( ^parser opcode -- ) {: p:^ op :}
   p 1 SKIP
   p p op 0 ATOM false APPEND ;

: STEP ( ^parser -- ) {: p:^ :}
   p PEEK {: c:n :}
   c [char] | = if p BAR exit then
   c [char] ( = if p OPEN-GROUP exit then
   c [char] ) = if p CLOSE-GROUP exit then
   c QUANTIFIER? if p QUANTIFY exit then
   c [char] ^ = if p OPCODE-START ASSERTION exit then
   c [char] $ = if p OPCODE-END ASSERTION exit then
   p p ITEM true APPEND ;

: READ-PATTERN ( ^parser -- ^node ) {: p:^ :}
   p NULLABLE:NONE false OPEN-FRAME
   begin p POS p PARSER-LEN @ < while p STEP repeat
   p PARSER-TOP @ {: f:^ :}
   f FRAME-OUTER @ MATCH nullable
      none OF ENDOF
      some OF drop p UNCLOSED-GROUP ENDOF
   ;MATCH
   f CLOSE-SEQ
   f FRAME-CHOICE @ {: c:^ :}
   c SEAL-CHOICE  c ;


\ ---- laying out the program ------------------------------------------------

ENUM act lay split jump ;ENUM

\ One piece of work: lay's tree is the node to lay out; dx and dy are a
\ split's or jump's targets less the pc it is put at.
STRUCTURE work DERIVE addr
   FIELD form act
   FIELD tree ^node
   FIELD dx n
   FIELD dy n
   FIELD below nullable<work>
;STRUCTURE

ARENA WORKS work

\ The arena the program goes in, its instructions and the next one's index;
\ the work stack, the node's work being made, newest first, and the records
\ free for reuse, each a chain through below.
STRUCTURE gen DERIVE addr
   FIELD arena ^ARENA:arena
   FIELD code ^inst
   FIELD pc n
   FIELD scratch ^ARENA:arena
   FIELD top nullable<work>
   FIELD pending nullable<work>
   FIELD spare nullable<work>
;STRUCTURE

ARENA GENS gen

: HERE-INST ( ^gen -- ^inst ) dup GEN-CODE @ swap GEN-PC @ INST-AT ;

: PUT-OP ( ^gen opcode n n -- ) {: g:^ op x:n y:n :}
   g HERE-INST {: i:^ :}
   op i INST-OP !  x i INST-X !  y i INST-Y !
   1 g GEN-PC +! ;

\ Puts w first on the chain the cell holds.
: PUSH-WORK ( ^work ^nullable<work> -- ) {: w:^ to:^ :}
   to @ w WORK-BELOW !
   w NULLABLE:SOME to ! ;

\ Moves w, the first record of one chain, onto another.
: MOVE-WORK ( ^work ^nullable<work> ^nullable<work> -- )
   {: w:^ from:^ to:^ :}
   w WORK-BELOW @ from !
   w to PUSH-WORK ;

\ A record put first on the pending chain, a spare one when there is one.
: PEND ( ^gen -- ^work ) {: g:^ :}
   g GEN-SPARE @ MATCH nullable
      none OF g GEN-SCRATCH @ WORKS-NEW  dup g GEN-PENDING PUSH-WORK ENDOF
      some OF dup g GEN-SPARE g GEN-PENDING MOVE-WORK ENDOF
   ;MATCH ;

: PEND-NODE ( ^gen ^node -- ) {: g:^ nd:^ :}
   nd NODE-SIZE @ 0= if exit then
   g PEND {: w:^ :}
   ACT-LAY w WORK-FORM !  nd w WORK-TREE ! ;

: PEND-SPLIT ( ^gen n n -- ) {: g:^ dx:n dy:n :}
   g PEND {: w:^ :}
   ACT-SPLIT w WORK-FORM !  dx w WORK-DX !  dy w WORK-DY ! ;

: PEND-JUMP ( ^gen n -- ) {: g:^ dx:n :}
   g PEND {: w:^ :}
   ACT-JUMP w WORK-FORM !  dx w WORK-DX ! ;

\ Moves the first pending record onto the stack; false when none is left.
: SPILL-ONE ( ^gen -- bool ) {: g:^ :}
   g GEN-PENDING @ MATCH nullable
      none OF false ENDOF
      some OF g GEN-PENDING g GEN-TOP MOVE-WORK true ENDOF
   ;MATCH ;

\ Moving the pending chain onto the stack reverses it, so the work that runs
\ first is on top.
: SPILL ( ^gen -- )
   begin dup SPILL-ONE 0= until drop ;

\ The k pairs at r, copied out of the scratch arena; none for no pairs.
: COPY-PAIRS-OUT ( ^gen ^n n -- nullable<n> ) {: g:^ r:^ k:n :}
   k 0= if NULLABLE:NONE exit then
   g GEN-ARENA @ k 2 * cells ARENA:ALLOC drop CELL-VIEW {: dst:^ :}
   r dst k COPY-PAIRS
   dst NULLABLE:SOME ;

\ A class's pairs, copied out of the scratch arena; none for no pairs.
: COPY-RANGES ( ^gen ^node -- nullable<n> ) {: g:^ nd:^ :}
   nd NODE-RANGES @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF g swap nd NODE-X @ COPY-PAIRS-OUT ENDOF
   ;MATCH ;

: EMIT-ATOM ( ^gen ^node -- ) {: g:^ nd:^ :}
   g HERE-INST {: i:^ :}
   g nd NODE-OP @ nd NODE-X @ 0 PUT-OP
   nd NODE-NEGATED @ i INST-NEGATED !
   g nd COPY-RANGES i INST-RANGES ! ;

\ Pends member nd's work; the member after it, false past the last.
: PEND-MEMBER ( ^gen nullable<node> -- ^gen nullable<node> bool )
   {: g:^ nd :}
   nd MATCH nullable
      none OF g NULLABLE:NONE false ENDOF
      some OF {: m:^ :} g m PEND-NODE  g m NODE-NEXT @ true ENDOF
   ;MATCH ;

: EMIT-MEMBERS ( ^gen ^node -- )
   NODE-FIRST @ begin PEND-MEMBER 0= until 2drop ;

\ A member but the last: a split to it or past it, and a jump to the
\ choice's end, rest instructions past the jump.
: EMIT-ALTERNATIVE ( ^gen ^node n -- ) {: g:^ m:^ rest:n :}
   g 1  m NODE-SIZE @ 2 + PEND-SPLIT
   g m PEND-NODE
   g rest 1+ PEND-JUMP ;

\ Member m of a choice with left instructions from it to the end: an
\ alternative when a member follows it, else pended as it is; the
\ instructions left after it.
: EMIT-MEMBER ( ^gen n ^node -- n ) {: g:^ left:n m:^ :}
   m NODE-NEXT @ MATCH nullable
      none OF g m PEND-NODE left ENDOF
      some OF
         drop left m NODE-SIZE @ 2 + - {: rest:n :}
         g m rest EMIT-ALTERNATIVE  rest
      ENDOF
   ;MATCH ;

\ Lays member nd; the instructions left after it and the member after it,
\ false past the last.
: CHOICE-STEP ( ^gen n nullable<node> -- ^gen n nullable<node> bool )
   {: g:^ left:n nd :}
   nd MATCH nullable
      none OF g left NULLABLE:NONE false ENDOF
      some OF {: m:^ :}
         g  g left m EMIT-MEMBER  m NODE-NEXT @ true
      ENDOF
   ;MATCH ;

: EMIT-CHOICE ( ^gen ^node -- ) {: g:^ nd:^ :}
   g nd NODE-SIZE @ nd NODE-FIRST @
   begin CHOICE-STEP 0= until drop 2drop ;

: EMIT-STAR ( ^gen ^node -- ) {: g:^ e:^ :}
   e NODE-SIZE @ {: s:n :}
   g 1 s 2 + PEND-SPLIT
   g e PEND-NODE
   g s 1+ negate PEND-JUMP ;

\ k optional copies, each a split to it or past the last.
: EMIT-OPTIONALS ( ^gen ^node n -- ) {: g:^ e:^ k:n :}
   e NODE-SIZE @ 1+ {: step:n :}
   k 0 ?do
      g 1  k i - step * PEND-SPLIT
      g e PEND-NODE
   loop ;

\ A count over an operand with instructions is bounded by the program's size,
\ allocated before layout; over an empty one it may near a cell's maximum.
: EMIT-COUNT ( ^gen ^node ^node -- ) {: g:^ nd:^ e:^ :}
   e NODE-SIZE @ 0<> if nd NODE-X @ 0 ?do g e PEND-NODE loop then
   nd NODE-Y @ UNBOUNDED = if g e EMIT-STAR exit then
   g e nd NODE-Y @ nd NODE-X @ - EMIT-OPTIONALS ;

: EMIT-COUNTED ( ^gen ^node -- ) {: g:^ nd:^ :}
   nd NODE-FIRST @ MATCH nullable
      none OF s" regex: a counted node has no operand" EXIT-STATUS:INTERNAL die ENDOF
      some OF g nd rot EMIT-COUNT ENDOF
   ;MATCH ;

\ Puts an atom; any other node pends its work.
: EMIT-NODE ( ^gen ^node -- ) {: g:^ nd:^ :}
   g nd  nd NODE-FORM @ MATCH kind
      atom OF EMIT-ATOM ENDOF
      sequence OF EMIT-MEMBERS ENDOF
      choice OF EMIT-CHOICE ENDOF
      counted OF EMIT-COUNTED ENDOF
   ;MATCH ;

\ Reads the record before EMIT-NODE pends: it is spare once taken.
: RUN-WORK ( ^gen ^work -- ) {: g:^ w:^ :}
   g GEN-PC @ {: pc:n :}
   w WORK-TREE @ w WORK-DX @ w WORK-DY @ {: nd:^ dx:n dy:n :}
   w WORK-FORM @ MATCH act
      lay OF g nd EMIT-NODE  g SPILL ENDOF
      split OF g OPCODE-SPLIT pc dx + pc dy + PUT-OP ENDOF
      jump OF g OPCODE-JUMP pc dx + 0 PUT-OP ENDOF
   ;MATCH ;

\ Runs the top record's work once it is moved onto the spare chain; false
\ when the stack is empty.
: RUN-TOP ( ^gen -- bool ) {: g:^ :}
   g GEN-TOP @ MATCH nullable
      none OF false ENDOF
      some OF {: w:^ :}
         w g GEN-TOP g GEN-SPARE MOVE-WORK
         g w RUN-WORK  true
      ENDOF
   ;MATCH ;

: LAYOUT ( ^gen ^node -- ) {: g:^ tree:^ :}
   g tree PEND-NODE  g SPILL
   begin g RUN-TOP 0= until ;

: BUILD ( str ^ARENA:arena mode bool [ str bool ^ALLOC:allocator -- nullable<VEC:vector<n>> ] ^ARENA:arena -- regex )
   {: src:str a:^ flags:mode named:bool classes s:^ :}
   flags MATCH mode
      text OF false false ENDOF lines OF false true ENDOF
      capture-text OF true false ENDOF capture-lines OF true true ENDOF
   ;MATCH {: tracked:bool multi:bool :}
   s PARSERS-NEW {: p:^ :} tracked p PARSER-TRACKED ! 0 p PARSER-GROUPS ! 0 p PARSER-PREFERENCE !
   named p PARSER-NAMED ! classes p PARSER-CLASSES !
   named if s 4194304 ARENA:LIMIT! then
   src STR:DATA p PARSER-SRC !  src STR:LEN p PARSER-LEN !  s p PARSER-SCRATCH !
   p READ-PATTERN {: tree:^ :}
   tree NODE-SIZE @ 1+ {: size:n :}
   a size INST-BYTES * ARENA:ALLOC drop >INSTS {: code:^ :}
   s GENS-NEW {: g:^ :}
   a g GEN-ARENA !  code g GEN-CODE !  s g GEN-SCRATCH !
   g tree LAYOUT
   g OPCODE-ACCEPT tracked if p PARSER-PREFERENCE @ else 0 then multi if 1 else 0 then PUT-OP
   code size REGEX-MAKE ;


\ ---- matching --------------------------------------------------------------

\ One run, at the start of its scratch. now and was list the threads at
\ offset and the one before; marks holds a generation per instruction.
STRUCTURE vm DERIVE addr
   FIELD code ^inst
   FIELD text ^u8
   FIELD len n
   FIELD width n
   FIELD active ^n
   FIELD previous ^n
   FIELD from ^n
   FIELD seed ^n
   FIELD answer ^n
   FIELD multi bool
   FIELD reluctant bool
   FIELD deadline n
   FIELD last-start n
   FIELD first-end n
   FIELD offset n
   FIELD now ^n
   FIELD now-count n
   FIELD was ^n
   FIELD was-count n
   FIELD marks ^n
   FIELD stack ^n
   FIELD depth n
;STRUCTURE

CAST: >VM ( ^u8 -- ^vm )

\ Offsets are carried by the existing prioritized Thompson threads. Keep
\ only the first (earliest start) history reaching a PC at one offset.
: PATH-AT ( ^vm n -- ^n ) {: v:^ pc:n :} v VM-ACTIVE @ pc v VM-WIDTH @ * cells + ;
: COPY-SLOTS ( ^n ^n n -- ) {: a:^ b:^ count:n :} count 0 ?do a i CELL@ b i CELL! loop ;
: REMEMBER ( ^vm n -- ) {: v:^ at:n :}
   v VM-FROM @ {: regs:^ :} regs @ {: start:n :}
   start v VM-LAST-START @ > if exit then
   \ For shortest matches only an earlier start can improve this answer.
   start v VM-RELUCTANT @ if 1- then v VM-LAST-START !
   regs v VM-ANSWER @ v VM-WIDTH @ COPY-SLOTS at v VM-ANSWER @ 1 CELL! ;
: START-LINE? ( ^vm n -- bool ) {: v:^ at:n :}
   at 0= if true exit then v VM-MULTI @ if v VM-TEXT @ at 1- + c@ 10 = else false then ;
: END-LINE? ( ^vm n -- bool ) {: v:^ at:n :}
   at v VM-LEN @ = if true exit then v VM-MULTI @ if v VM-TEXT @ at + c@ 10 = else false then ;

\ Pushes pc for the closure unless generation gen has reached it.
: REACH ( ^vm n n -- ) {: v:^ pc:n gen:n :}
   v VM-MARKS @ pc CELL@ gen = if exit then
   gen v VM-MARKS @ pc CELL!
   v VM-WIDTH @ 0<> if v VM-FROM @ v pc PATH-AT v VM-WIDTH @ COPY-SLOTS then
   pc v VM-STACK @ v VM-DEPTH @ CELL!
   1 v VM-DEPTH +! ;

: POP ( ^vm -- n ) {: v:^ :}
   -1 v VM-DEPTH +!
   v VM-STACK @ v VM-DEPTH @ CELL@ ;

: KEEP-THREAD ( ^vm n -- ) {: v:^ pc:n :}
   pc v VM-NOW @ v VM-NOW-COUNT @ CELL!
   1 v VM-NOW-COUNT +! ;

\ One instruction of the closure at offset at; true at an accept that answers.
: FOLLOW ( ^vm n n -- bool ) {: v:^ pc:n at:n :}
   v VM-CODE @ pc INST-AT {: ins:^ :}
   at 1+ {: gen:n :}
   v VM-WIDTH @ 0<> if v pc PATH-AT v VM-FROM ! then
   ins INST-OP @ MATCH opcode
      single OF v pc KEEP-THREAD false ENDOF
      class OF v pc KEEP-THREAD false ENDOF
      any OF v pc KEEP-THREAD false ENDOF
      start OF v at START-LINE? if v pc 1+ gen REACH then false ENDOF
      end OF v at END-LINE? if v pc 1+ gen REACH then false ENDOF
      split OF
         v VM-RELUCTANT @ if v ins INST-X @ gen REACH v ins INST-Y @ gen REACH
         else v ins INST-Y @ gen REACH v ins INST-X @ gen REACH then false
      ENDOF
      jump OF v ins INST-X @ gen REACH false ENDOF
      save OF
         ins INST-X @ v VM-WIDTH @ < if at v VM-FROM @ ins INST-X @ CELL! then
         v pc 1+ gen REACH false ENDOF
      accept OF v VM-WIDTH @ 0<> if v at REMEMBER false else at v VM-FIRST-END @ >= then ENDOF
   ;MATCH ;

\ Adds pc's closure at offset at to the list for at; true when it reaches
\ an accept that answers.
: CLOSURE ( ^vm n n -- bool ) {: v:^ pc:n at:n :}
   v pc at 1+ REACH
   begin v VM-DEPTH @ 0 > while
      v v POP at FOLLOW if true exit then
   repeat
   false ;

: TERMINATOR? ( n -- bool ) {: c:n :}
   c $A = c $D = or c $2028 = or c $2029 = or ;

: IN-PAIRS? ( ^n n n -- bool ) {: r:^ k:n c:n :}
   c r k UNICODE-TABLE:IN-RANGES? ;

: IN-RANGES? ( ^inst n -- bool ) {: ins:^ c:n :}
   ins INST-RANGES @ MATCH nullable
      none OF false ENDOF
      some OF ins INST-X @ c IN-PAIRS? ENDOF
   ;MATCH ;

: TAKES? ( ^inst n -- bool ) {: ins:^ c:n :}
   ins INST-OP @ MATCH opcode
      single OF ins INST-X @ c = ENDOF
      class OF
         ins c IN-RANGES? ins INST-NEGATED @ if 0= then
      ENDOF
      any OF c TERMINATOR? 0= ENDOF
      start OF false ENDOF
      end OF false ENDOF
      split OF false ENDOF
      jump OF false ENDOF
      save OF false ENDOF
      accept OF false ENDOF
   ;MATCH ;

: SWAP-LISTS ( ^vm -- ) {: v:^ :}
   v VM-WIDTH @ 0<> if v VM-ACTIVE @ v VM-PREVIOUS @ v VM-ACTIVE ! v VM-PREVIOUS ! then
   v VM-NOW @ v VM-WAS @ v VM-NOW ! v VM-WAS !
   v VM-NOW-COUNT @ v VM-WAS-COUNT !
   0 v VM-NOW-COUNT ! ;

: MOVE-THREAD ( ^vm n n n -- bool ) {: v:^ pc:n c:n next:n :}
   v VM-CODE @ pc INST-AT c TAKES? 0= if false exit then
   v VM-WIDTH @ 0<> if
      v VM-PREVIOUS @ pc v VM-WIDTH @ * cells + {: path:^ :}
      path @ v VM-LAST-START @ > if false exit then path v VM-FROM !
   then v pc 1+ next CLOSURE ;

\ Moves the threads that take c to the list for offset next; true when one
\ reaches an accept that answers.
: STEP-THREADS ( ^vm n n -- bool ) {: v:^ c:n next:n :}
   v SWAP-LISTS
   v VM-WAS-COUNT @ 0 ?do
      v v VM-WAS @ i CELL@ c next MOVE-THREAD
      if unloop true exit then
   loop
   false ;

\ The code point at offset at and the offset after it.
: POINT ( ^vm n -- n n ) {: v:^ at:n :}
   v VM-TEXT @ v VM-LEN @ >str at UTF8:NEXT
   MATCH UTF8:scalar-step
      scalar OF ENDOF
      raw-byte OF nip REPLACEMENT swap ENDOF
   ;MATCH ;

\ A new thread at offset at, if one starts there; true when it reaches an
\ accept that answers.
: START? ( ^vm n -- bool ) {: v:^ at:n :}
   at v VM-LAST-START @ > if false exit then
   v VM-WIDTH @ 0<> if at v VM-SEED @ ! v VM-SEED @ v VM-FROM ! then
   v 0 at CLOSURE ;

\ Whether no thread lives at the offset and none starts there or later.
: DEAD? ( ^vm -- bool ) {: v:^ :}
   v VM-NOW-COUNT @ 0=
   v VM-OFFSET @ v VM-LAST-START @ > and ;

\ One offset: a new thread may start, then the threads step over its code
\ point. Answers whether the run is done, then the answer. Each offset serves
\ a pending TASK:HALT, with a deadline or without, then tests FIND-FROM's
\ deadline: the offsets are the only loop the text's length bounds; the
\ closure and the step within one offset are bounded by the program's size.
: VISIT ( ^vm -- bool bool ) {: v:^ :}
   v VM-OFFSET @ {: at:n :}
   0 TASK:HALT-UNWIND
   v VM-WIDTH @ 0<> if v VM-DEADLINE @ dup 0<> if mono-ns <= if E-TIME throw then else drop then then
   v at START? if true true exit then
   at v VM-LEN @ >= if true false exit then
   v at POINT {: c:n next:n :}
   next v VM-OFFSET !
   v c next STEP-THREADS if true true exit then
   v DEAD? false ;

: RUN ( ^vm -- bool ) {: v:^ :}
   begin v VISIT swap 0= while drop repeat ;

\ The scratch: the vm record, then four arrays of a cell per instruction.
: INITIALIZE ( str regex n n ^u8 -- ^vm )
   {: t:str re last:n first:n base:^ :}
   re REGEX-UNMAKE {: code:^ size:n :}
   base >VM {: v:^ :}
   base VM-BYTES + CELL-VIEW {: arrays:^ :}
   code v VM-CODE ! code size 1- INST-AT {: choice:^ :}
   choice INST-X @ SHORTEST = v VM-RELUCTANT !
   choice INST-Y @ 0<> v VM-MULTI !
   t STR:DATA v VM-TEXT !  t STR:LEN v VM-LEN !
   last v VM-LAST-START !  first v VM-FIRST-END !
   arrays v VM-NOW !
   arrays size cells + v VM-WAS !
   arrays size 2 * cells + v VM-MARKS !
   arrays size 3 * cells + v VM-STACK !
   0 v VM-WIDTH ! v ;
: SCAN ( str regex n n ^u8 NUMBER:alloc-byte-len -- bool ) drop INITIALIZE RUN ;

: SEARCH ( str regex n SPAN:span<n> n ^u8 NUMBER:alloc-byte-len -- bool )
   drop {: text:str re start:n result deadline:n base:^ :}
   text re text STR:LEN 0 base INITIALIZE {: v:^ :}
   re REGEX-UNMAKE nip {: size:n :} result SPAN:CELL-LEN {: width:n :}
   start v VM-OFFSET !
   deadline v VM-DEADLINE ! width v VM-WIDTH !
   v VM-STACK @ size cells + {: seed:^ :} seed v VM-SEED !
   seed width cells + v VM-ACTIVE !
   v VM-ACTIVE @ size width * cells + v VM-PREVIOUS !
   result 0 SPAN:CELL-AT v VM-ANSWER !
   width 0 ?do -1 seed i CELL! -1 result i SPAN:CELL! loop
   v RUN drop result 0 SPAN:CELL@ 0 >= ;

\ Runs the program with threads starting at offsets up to last and an
\ accept answering at offset first or later.
: RUN-OVER ( str regex n n -- bool ) {: s:str re last:n first:n :}
   re REGEX-UNMAKE nip {: size:n :}
   s re last first  VM-BYTES size 4 * cells + MEM:BYTES-ALLOC-LEN
   [: SCAN ;] MEM:WITH-BYTES ;

: NO-CLASS ( str bool ^ALLOC:allocator -- nullable<VEC:vector<n>> ) drop 2drop NULLABLE:NONE ;

public

\ The pattern's program, in arena a; a pattern outside the dialect throws
\ E-PATTERN with its text.
: COMPILE ( str ^ARENA:arena -- regex )
   construct mode text false ['] NO-CLASS ['] BUILD ARENA:WITH ;

\ The provider allocates a vector of sorted disjoint inclusive pairs,
\ or none for an unknown name. The allocator lives through compilation;
\ already account for the supplied case flag. Ordinary characters/ranges
\ use Unicode simple directional maps in this mode, not fold equivalence.
: COMPILE-CLASSES ( str ^ARENA:arena mode [ str bool ^ALLOC:allocator -- nullable<VEC:vector<n>> ] -- regex )
   true swap ['] BUILD ARENA:WITH ;

\ Groups with mixed length preferences are not uniform shortest/longest.
: MIXED? ( regex -- bool ) REGEX-UNMAKE 1- INST-AT INST-X @ MIXED = ;

private
: CONTINUATION? ( str n -- bool ) {: text:str at:n :}
   text STR:DATA at + c@ $C0 and $80 = ;
: CHECK-START ( str n -- ) {: text:str at:n :}
   at 0= at text STR:LEN = or if exit then
   text at CONTINUATION? 0= if exit then
   4 1 do
      at i - dup 0< if drop unloop exit then {: prior:n :}
      text prior CONTINUATION? 0= if
         text prior UTF8:NEXT MATCH UTF8:scalar-step
            scalar OF nip at > if E-START throw then ENDOF
            raw-byte OF 2drop ENDOF
         ;MATCH unloop exit
      then
   loop ;
public

\ Whole match then captures, half-open byte-offset pairs; unmatched slots
\ are -1. COMPILE and noncapturing modes only fill the whole match.
\ Start must not split a valid UTF-8 scalar. Malformed bytes use the usual
\ replacement scalar. An absolute monotonic deadline of 0 means no limit.
: FIND-FROM ( str regex n SPAN:span<n> n -- bool )
   {: text:str re start:n result deadline:n :}
   result SPAN:CELL-LEN {: width:n :} re REGEX-UNMAKE nip {: size:n :}
   width 2 < width 1 and 0<> or start 0< or start text STR:LEN > or if E-SPAN-LENGTH throw then
   text start CHECK-START
   width MEM-MAX-N 32 / size / > if E-SPAN-CAPACITY throw then
   text re start result deadline VM-BYTES size width 2 * 4 + * width + cells + MEM:BYTES-ALLOC-LEN
   [: SEARCH ;] MEM:WITH-BYTES ;

\ Whether the program matches anywhere in the text.
: MATCH? ( str regex -- bool ) {: s:str re :}
   s re  s STR:LEN 0 RUN-OVER ;

\ Whether the program matches the whole text, from its first byte to its
\ last.
: WHOLE? ( str regex -- bool ) {: s:str re :}
   s re  0 s STR:LEN RUN-OVER ;

;package
