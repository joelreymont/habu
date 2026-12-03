\ unicode.f - Unicode whitespace, locale-independent full casefold equality
\ and full lowercasing, from the pinned Unicode 16.0.0 case data generated
\ into src/lib/unicode/case-data.f. CASEFOLD= compares whole UTF-8 spans by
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
\ follows. Every span word walks a span's mapped scalars with NEXT; only FOLD,
\ LOWER, SIMPLE-UPPER and SIMPLE-LOWER allocate, growing the vector they
\ append to.
\ STORAGE CLASS. PROCESS-WIDE read-only tables; any task may call.

require src/lib/unicode/class.f
require src/lib/unicode/table.f
require src/lib/unicode/case-data.f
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
      cp ASCII-LIMIT < if cp STR:ASCII-UPPER exit then
      cp DOTLESS-I = if cp exit then
      mode ORDINAL-UPPERING = cp LONG-S = and if cp exit then
      cp UNICODE-CASE-DATA:SIMPLE-UPPER-MAPPINGS MAPPING exit
   then
   cp ASCII-LIMIT < if cp STR:ASCII-LOWER exit then
   mode FOLDING = if
      cp UNICODE-CASE-DATA:FOLD-MAPPINGS MAPPING exit
   then
   mode SIMPLE-LOWERING = if
      cp DOTTED-CAPITAL-I = if cp exit then
      cp UNICODE-CASE-DATA:SIMPLE-LOWER-MAPPINGS MAPPING exit
   then
   cp CAPITAL-SIGMA = if text at next SIGMA exit then
   cp UNICODE-CASE-DATA:LOWER-MAPPINGS MAPPING ;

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
   text mode v text mode WALK-LENGTH VEC:EXTEND WALK-WRITE ;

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

: SIMPLE-CASE= ( str str -- bool )
   {: left:str right:str :}
   left VALID-UTF8 right VALID-UTF8
   left ORDINAL-UPPERING right ORDINAL-UPPERING SAME-WALKS? ;

seal-package
;package
