\ unicode.f - Unicode whitespace, locale-independent full casefold equality
\ and full lowercasing, from the pinned Unicode 16.0.0 case data generated
\ into src/lib/unicode/case-data.f, and NFC and NFD from its composition and
\ decomposition data. CASEFOLD= compares whole UTF-8 spans by
\ full case folding (Straße equals STRASSE), with no normalization, keeping
\ embedded NULs. FOLD appends a span's full case folding to a vector and
\ LOWER its full lowercase, the span lying outside that vector, whose growth
\ releases it (Straße folds to strasse but lowercases to straße).
\ LOWERS-TO? tells whether a span's full lowercase is another span byte for
\ byte, and LOWER= whether two spans' full lowercases are the same bytes.
\ SIMPLE-UPPER and SIMPLE-LOWER append a span's simple (one-to-one) uppercase
\ and lowercase, as .NET's ToUpperInvariant and ToLowerInvariant do (ß stays
\ ß), keeping .NET's exceptions: ı under SIMPLE-UPPER and İ under
\ SIMPLE-LOWER stay as they are. SIMPLE-CASE= compares two spans' simple
\ uppercases, with ı and ſ as their own uppercase, as .NET's
\ OrdinalIgnoreCase does.
\ No language applies: each scalar maps by itself except U+03A3 under LOWER,
\ which lowers by Final_Sigma as Rust's str::to_lowercase decides it, to ς
\ when, past Case_Ignorable scalars, a Cased scalar precedes it and none
\ follows. The case words walk a span's mapped scalars with NEXT; only FOLD,
\ LOWER, SIMPLE-UPPER, SIMPLE-LOWER, NFC and NFD allocate, growing the vector
\ they append to.
\ NFC appends a span's Normalization Form C (UAX #15) to a vector, the span
\ lying outside it, in place in the bytes it appends: the full canonical
\ decomposition, Hangul syllables by arithmetic, is written as UTF-8; each
\ run of nonzero canonical combining classes is copied to scratch past it and
\ back one class at a time, lowest first, a stable sort; then one walk
\ composes each scalar with the last starter when no scalar between has class
\ 0 or one at least its own, else copies it down. A composite's UTF-8 is
\ never longer than its pair's, so the composed bytes never overtake the
\ bytes still to read.
\ NFD appends a span's Normalization Form D: the same decomposition and
\ reordering, with no composition.
\ STORAGE CLASS. PROCESS-WIDE read-only tables; any task may call.

require src/lib/unicode/class.f
require src/lib/unicode/table.f
require src/lib/unicode/case-data.f
require src/lib/unicode/decompose.f
require src/lib/unicode/compose-data.f
require src/lib/utf8-scalar.f
require src/lib/string.f
require src/lib/span.f
require src/lib/vector.f

package UNICODE

public

-9150 s" a negative length or malformed UTF-8" ERROR:CODE E-UTF8

EXPORT UNICODE-CLASS:WHITE-SPACE?
EXPORT UNICODE-CLASS:ALPHABETIC?
EXPORT UNICODE-CLASS:UPPERCASE?
EXPORT UNICODE-CLASS:MARK?

private

$80 constant ASCII-LIMIT
$3A3 constant CAPITAL-SIGMA
$3C3 constant SMALL-SIGMA
$3C2 constant FINAL-SIGMA
$131 constant DOTLESS-I
$130 constant DOTTED-CAPITAL-I
$17F constant LONG-S
$C0 constant CONTINUATION-MASK
$80 constant CONTINUATION-TAG
21 constant TARGET-BITS
$1FFFFF constant TARGET-MASK
\ Hangul syllables are SYLLABLE-BASE + (lead * VOWEL-COUNT + vowel) *
\ TRAIL-COUNT + trail, trail 0 for none.
$AC00 constant SYLLABLE-BASE
11172 constant SYLLABLE-COUNT
$1100 constant LEAD-BASE
19 constant LEAD-COUNT
$1161 constant VOWEL-BASE
21 constant VOWEL-COUNT
$11A7 constant TRAIL-BASE
28 constant TRAIL-COUNT
\ A class above every canonical combining class: nothing composes past it.
256 constant BLOCKED

\ A walk's mode: a span's scalars as they are, folded, lowered, by simple
\ uppercase or lowercase, or by OrdinalIgnoreCase's uppercase.
0 constant AS-IS
1 constant FOLDING
2 constant LOWERING
3 constant SIMPLE-UPPERING
4 constant SIMPLE-LOWERING
5 constant ORDINAL-UPPERING

: VALID-LENGTH ( n -- )
   0 < if E-UTF8 throw then ;

: VALID-UTF8 ( str -- )
   {: source:str :}
   source STR:LEN VALID-LENGTH
   source UTF8:VALID? 0= if E-UTF8 throw then ;

\ The scalar at a cursor of valid UTF-8 and the cursor after it.
: SCALAR@ ( str n -- n n )
   UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF ENDOF
      raw-byte OF ENDOF
   ;MATCH ;

\ The cursor of the scalar before a cursor of valid UTF-8.
: SCALAR-BEFORE ( str n -- n )
   {: text:str at:n :}
   at 1- begin
      dup text STR:DATA + c@ CONTINUATION-MASK and
      CONTINUATION-TAG =
   while 1- repeat ;

: CASED? ( n -- bool )
   UNICODE-CASE-DATA:CASED-RANGES UNICODE-TABLE:IN-RANGES? ;

: IGNORABLE? ( n -- bool )
   UNICODE-CASE-DATA:CASE-IGNORABLE-RANGES
   UNICODE-TABLE:IN-RANGES? ;

\ A mapping table's packed targets for cp, else cp itself.
: MAPPING ( n ^n n -- n )
   {: cp:n table:^ count:n :}
   cp table count UNICODE-TABLE:PAIR 0= if drop cp then ;

\ Whether the first scalar before a cursor that is not Case_Ignorable is
\ Cased; false at the start.
: CASED-BEFORE? ( str n -- bool )
   {: text:str at:n :}
   at begin dup 0 > while
      text swap SCALAR-BEFORE {: before:n :}
      text before SCALAR@ drop {: cp:n :}
      cp IGNORABLE? 0= if cp CASED? exit then
      before
   repeat
   drop false ;

\ Whether the first scalar from a cursor that is not Case_Ignorable is
\ Cased; false at the end.
: CASED-AFTER? ( str n -- bool )
   {: text:str at:n :}
   at begin dup text STR:LEN < while
      text swap SCALAR@ {: cp:n next:n :}
      cp IGNORABLE? 0= if cp CASED? exit then
      next
   repeat
   drop false ;

\ The lowercase of the U+03A3 between two cursors. A scalar both Cased
\ and Case_Ignorable is passed.
: SIGMA ( str n n -- n )
   {: text:str at:n next:n :}
   text at CASED-BEFORE? text next CASED-AFTER? 0= and
   if FINAL-SIGMA else SMALL-SIGMA then ;

\ The packed targets of the scalar cp between two cursors in a mode.
: MAPPED ( str n n n n -- n )
   {: text:str at:n next:n cp:n mode:n :}
   mode AS-IS = if cp exit then
   mode SIMPLE-UPPERING = mode ORDINAL-UPPERING = or if
      cp ASCII-LIMIT < if cp >U8 STR:ASCII-UPPER exit then
      cp DOTLESS-I = if cp exit then
      mode ORDINAL-UPPERING = cp LONG-S = and if cp exit then
      cp UNICODE-CASE-DATA:SIMPLE-UPPER-MAPPINGS MAPPING exit
   then
   cp ASCII-LIMIT < if cp >U8 STR:ASCII-LOWER exit then
   mode FOLDING = if
      cp UNICODE-CASE-DATA:FOLD-MAPPINGS MAPPING exit
   then
   mode SIMPLE-LOWERING = if
      cp DOTTED-CAPITAL-I = if cp exit then
      cp UNICODE-CASE-DATA:SIMPLE-LOWER-MAPPINGS MAPPING exit
   then
   cp CAPITAL-SIGMA = if text at next SIGMA exit then
   cp UNICODE-CASE-DATA:LOWER-MAPPINGS MAPPING ;

\ A Unicode scalar value's one target in a simple mode; any other number
\ answers itself.
: SIMPLE-SCALAR ( n n -- n )
   {: cp:n mode:n :}
   cp UNICODE-CLASS:SCALAR? 0= if cp exit then
   s" " 0 0 cp mode MAPPED ;

\ The rest of packed targets and the first.
: TARGET ( n -- n n )
   {: packed:n :}
   packed TARGET-BITS rshift packed TARGET-MASK and ;

\ One step of a valid span's walk in a mode from a cursor and packed
\ targets left: the next of both, a mapped scalar and true, or false.
: NEXT ( n n str n -- n n n bool )
   {: at:n rest:n text:str mode:n :}
   rest 0<> if at rest TARGET true exit then
   at text STR:LEN >= if at 0 0 false exit then
   text at SCALAR@ {: cp:n next:n :}
   next text at next cp mode MAPPED TARGET true ;

\ The UTF-8 length of a valid span's walk.
: WALK-LENGTH ( str n -- n )
   {: text:str mode:n :}
   0 0 0 begin
      {: size:n at:n rest:n :}
      at rest text mode NEXT {: next:n left:n cp:n more:bool :}
      more 0= if size exit then
      size cp UTF8:SCALAR-WIDTH + next left
   again ;

\ Writes a valid span's walk into a span of its WALK-LENGTH bytes.
: WALK-WRITE ( str n SPAN:span<u8> -- )
   SPAN:$ STR:DATA {: text:str mode:n out:^ :}
   out 0 0 begin
      {: to:^ at:n rest:n :}
      at rest text mode NEXT {: next:n left:n cp:n more:bool :}
      more 0= if exit then
      cp to UTF8:SCALAR! next left
   again ;

\ Appends a span's walk; malformed UTF-8 throws E-UTF8 before the vector
\ changes.
: MAP-INTO ( str ^VEC:vector<u8> n -- )
   {: text:str v:^ mode:n :}
   text VALID-UTF8
   text mode v text mode WALK-LENGTH VEC:EXTEND-N WALK-WRITE ;

\ Whether two valid spans' walks answer the same scalars.
: SAME-WALKS? ( str n str n -- bool )
   {: left:str lmode:n right:str rmode:n :}
   0 0 0 0 begin
      {: la:n lr:n ra:n rr:n :}
      la lr left lmode NEXT {: la2:n lr2:n lc:n lmore:bool :}
      ra rr right rmode NEXT {: ra2:n rr2:n rc:n rmore:bool :}
      lmore 0= if rmore 0= exit then
      rmore 0= if false exit then
      lc rc <> if false exit then
      la2 lr2 ra2 rr2
   again ;

public

\ A scalar's Canonical_Combining_Class, 0 for a starter.
: COMBINING-CLASS ( n -- n )
   UNICODE-COMPOSE-DATA:CLASSES 3 UNICODE-TABLE:RANGE-ENTRY
   if 2 cells + @ else drop 0 then ;

private

: SYLLABLE? ( n -- bool )
   {: cp:n :}
   cp SYLLABLE-BASE >= cp SYLLABLE-BASE SYLLABLE-COUNT + < and ;

\ A syllable's leading and vowel jamo, and its trailing jamo or 0.
: JAMO ( n -- n n n )
   SYLLABLE-BASE - {: s:n :}
   s VOWEL-COUNT TRAIL-COUNT * / LEAD-BASE +
   s VOWEL-COUNT TRAIL-COUNT * mod TRAIL-COUNT / VOWEL-BASE +
   s TRAIL-COUNT mod dup 0<> if TRAIL-BASE + then ;

\ The UTF-8 length of a scalar's full canonical decomposition.
: DECOMPOSED-WIDTH ( n -- n )
   {: cp:n :}
   cp SYLLABLE? if
      cp JAMO {: l:n v:n t:n :}
      l UTF8:SCALAR-WIDTH v UTF8:SCALAR-WIDTH +
      t 0<> if t UTF8:SCALAR-WIDTH + then exit
   then
   cp UNICODE-DECOMPOSE:MAPPING {: type:n bytes:str :}
   type UNICODE-DECOMPOSE:DT-CANONICAL <> if cp UTF8:SCALAR-WIDTH exit then
   0 0 begin dup bytes STR:LEN < while
      {: size:n at:n :}
      bytes at SCALAR@ {: d:n next:n :}
      size d recurse + next
   repeat drop ;

\ Writes a scalar's full canonical decomposition at an address and answers
\ the address after it.
: DECOMPOSE ( n ^u8 -- ^u8 )
   {: cp:n to:^ :}
   cp SYLLABLE? if
      cp JAMO {: l:n v:n t:n :}
      l to UTF8:SCALAR! v swap UTF8:SCALAR!
      t 0<> if t swap UTF8:SCALAR! then exit
   then
   cp UNICODE-DECOMPOSE:MAPPING {: type:n bytes:str :}
   type UNICODE-DECOMPOSE:DT-CANONICAL <> if cp to UTF8:SCALAR! exit then
   to 0 begin dup bytes STR:LEN < while
      {: out:^ at:n :}
      bytes at SCALAR@ {: d:n next:n :}
      d out recurse next
   repeat drop ;

: DECOMPOSED-BYTES ( str -- n )
   {: text:str :}
   0 0 begin dup text STR:LEN < while
      {: size:n at:n :}
      text at SCALAR@ {: cp:n next:n :}
      size cp DECOMPOSED-WIDTH + next
   repeat drop ;

: DECOMPOSE-ALL ( str ^u8 -- )
   {: text:str to:^ :}
   to 0 begin dup text STR:LEN < while
      {: out:^ at:n :}
      text at SCALAR@ {: cp:n next:n :}
      cp out DECOMPOSE next
   repeat 2drop ;

\ The cursor after the run of nonzero classes from a cursor.
: RUN-END ( str n -- n )
   {: text:str at:n :}
   at begin
      {: r:n :}
      r text STR:LEN >= if r exit then
      text r SCALAR@ {: cp:n next:n :}
      cp COMBINING-CLASS 0= if r exit then
      next
   again ;

\ Writes a run's scalars of one class from an address and answers the
\ address after them and the least class in the run above it, else BLOCKED.
: GATHER ( str ^u8 n -- ^u8 n )
   {: run:str to:^ class:n :}
   to BLOCKED 0 begin dup run STR:LEN < while
      {: out:^ least:n at:n :}
      run at SCALAR@ {: cp:n next:n :}
      cp COMBINING-CLASS {: c:n :}
      c class = if cp out UTF8:SCALAR! else out then
      c class > c least < and if c else least then
      next
   repeat drop ;

: SORT-RUN ( ^u8 str -- )
   {: to:^ run:str :}
   to 0 begin
      {: out:^ class:n :}
      run out class GATHER {: after:^ least:n :}
      least BLOCKED = if exit then
      after least
   again ;

: REORDER ( str ^u8 -- )
   {: text:str scratch:^ :}
   0 begin dup text STR:LEN < while
      {: at:n :}
      text at RUN-END {: end:n :}
      end at = if
         text at SCALAR@ nip
      else
         text STR:DATA at + {: from:^ :}
         from scratch end at - BYTE-COPY
         from scratch end at - >str SORT-RUN
         end
      then
   repeat drop ;

\ The scalar a pair composes to and true, else false.
: COMPOSITE ( n n -- n bool )
   {: first:n second:n :}
   first LEAD-BASE - {: lead:n :}
   second VOWEL-BASE - {: vowel:n :}
   lead 0 >= lead LEAD-COUNT < and vowel 0 >= vowel VOWEL-COUNT < and and if
      lead VOWEL-COUNT * vowel + TRAIL-COUNT * SYLLABLE-BASE + true exit
   then
   second TRAIL-BASE - {: trail:n :}
   first SYLLABLE? first SYLLABLE-BASE - TRAIL-COUNT mod 0= and
   trail 0 > and trail TRAIL-COUNT < and if first trail + true exit then
   first second UNICODE-COMPOSE-DATA:KEY
   UNICODE-COMPOSE-DATA:PAIRS UNICODE-TABLE:PAIR ;

\ Copies n bytes between overlapping places, either way.
: SHIFT ( ^u8 ^u8 n -- )
   {: from:^ to:^ len:n :}
   to from <= if from to len BYTE-COPY exit then
   len 0 ?do from len 1- i - + c@ to len 1- i - + c! loop ;

\ The scalar at r joins starter scp (sa, ws bytes) or is written at w; last is
\ the class written last, BLOCKED at first. scp starts at U+0000, in no pair.
: COMPOSE-STEP ( str n n n n n n -- n n n n n n )
   {: text:str sa:n ws:n scp:n last:n r:n w:n :}
   text r SCALAR@ {: cp:n next:n :}
   cp COMBINING-CLASS {: class:n :}
   last class < last 0= or if
      scp cp COMPOSITE if
         {: made:n :}
         made UTF8:SCALAR-WIDTH {: wide:n :}
         text STR:DATA sa + {: at:^ :}
         at ws + at wide + w sa - ws - SHIFT
         made at UTF8:SCALAR! drop
         sa wide made last next w wide + ws - exit
      then drop
   then
   cp text STR:DATA w + UTF8:SCALAR! drop
   class 0= if w next r - cp else sa ws scp then
   class next w next r - + ;

\ Composes reordered bytes in place and answers their new length.
: COMPOSE ( str -- n )
   {: text:str :}
   0 0 0 BLOCKED 0 0 begin
      {: sa:n ws:n scp:n last:n r:n w:n :}
      r text STR:LEN >= if w exit then
      text sa ws scp last r w COMPOSE-STEP
   again ;

\ Appends a span's canonical decomposition in canonical order, with room
\ for REORDER's scratch past it; answers the count before it and the bytes.
: ORDERED ( str ^VEC:vector<u8> -- n str )
   {: text:str v:^ :}
   text VALID-UTF8
   v VEC:COUNT
   text DECOMPOSED-BYTES {: size:n :}
   v size size + VEC:EXTEND-N SPAN:$ STR:DATA {: at:^ :}
   text at DECOMPOSE-ALL
   at size >str {: out:str :}
   out at size + REORDER
   out ;

public

: CASEFOLD= ( str str -- bool )
   {: left:str right:str :}
   left VALID-UTF8 right VALID-UTF8
   left FOLDING right FOLDING SAME-WALKS? ;

: FOLDED-BYTES ( str -- n )
   dup VALID-UTF8 FOLDING WALK-LENGTH ;

: FOLD ( str ^VEC:vector<u8> -- )
   FOLDING MAP-INTO ;

: LOWERED-BYTES ( str -- n )
   dup VALID-UTF8 LOWERING WALK-LENGTH ;

: LOWER ( str ^VEC:vector<u8> -- )
   LOWERING MAP-INTO ;

: LOWERS-TO? ( str str -- bool )
   {: source:str target:str :}
   target VALID-UTF8 source VALID-UTF8
   source LOWERING target AS-IS SAME-WALKS? ;

: LOWER= ( str str -- bool )
   {: left:str right:str :}
   left VALID-UTF8 right VALID-UTF8
   left LOWERING right LOWERING SAME-WALKS? ;

: SIMPLE-UPPER ( str ^VEC:vector<u8> -- )
   SIMPLE-UPPERING MAP-INTO ;

: SIMPLE-LOWER ( str ^VEC:vector<u8> -- )
   SIMPLE-LOWERING MAP-INTO ;

\ The scalar SIMPLE-UPPER maps that scalar's UTF-8 to.
: SIMPLE-UPPER-SCALAR ( n -- n )
   SIMPLE-UPPERING SIMPLE-SCALAR ;

\ The scalar SIMPLE-LOWER maps that scalar's UTF-8 to.
: SIMPLE-LOWER-SCALAR ( n -- n )
   SIMPLE-LOWERING SIMPLE-SCALAR ;

: SIMPLE-CASE= ( str str -- bool )
   {: left:str right:str :}
   left VALID-UTF8 right VALID-UTF8
   left ORDINAL-UPPERING right ORDINAL-UPPERING SAME-WALKS? ;

\ Malformed UTF-8 throws E-UTF8 before the vector changes.
: NFC ( str ^VEC:vector<u8> -- )
   {: text:str v:^ :}
   text v ORDERED {: old:n out:str :}
   v old out COMPOSE + VEC:RESIZE-N ;

\ Malformed UTF-8 throws E-UTF8 before the vector changes.
: NFD ( str ^VEC:vector<u8> -- )
   {: text:str v:^ :}
   text v ORDERED {: old:n out:str :}
   v old out STR:LEN + VEC:RESIZE-N ;

seal-package
;package
