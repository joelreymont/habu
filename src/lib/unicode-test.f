require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/property.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/unicode.f
require src/lib/unicode/class.f
require src/lib/unicode/table.f
require src/lib/utf8-scalar.f

package UNICODE-TEST
using UNICODE
using PROP
TYPED-VARIABLE OUT ^VEC:vector<u8>
TYPED-VARIABLE SECOND ^VEC:vector<u8>
TYPED-VARIABLE FOLD-RUN PROP:config

: NEW-VECTORS ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW OUT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW SECOND ! ;

: DELETE-VECTORS ( -- )
   OUT @ VEC:DELETE SECOND @ VEC:DELETE ;

: FOLDED= ( str str -- )
   {: expected:str :}
   dup FOLDED-BYTES expected STR:LEN T=
   OUT @ 0 VEC:RESIZE
   OUT @ UNICODE:FOLD
   OUT @ VEC:BYTES expected T$= ;

: LOWERED= ( str str -- )
   {: expected:str :}
   dup expected LOWERS-TO? TTRUE
   dup LOWERED-BYTES expected STR:LEN T=
   OUT @ 0 VEC:RESIZE
   OUT @ UNICODE:LOWER
   OUT @ VEC:BYTES expected T$= ;

: SIMPLE-UPPERED= ( str str -- )
   {: expected:str :}
   OUT @ 0 VEC:RESIZE
   OUT @ UNICODE:SIMPLE-UPPER
   OUT @ VEC:BYTES expected T$= ;

: SIMPLE-LOWERED= ( str str -- )
   {: expected:str :}
   OUT @ 0 VEC:RESIZE
   OUT @ UNICODE:SIMPLE-LOWER
   OUT @ VEC:BYTES expected T$= ;

: ONE-SCALAR ( n -- str )
   SECOND @ 0 VEC:RESIZE
   SECOND @ UTF8:APPEND-SCALAR
   SECOND @ VEC:BYTES ;

: UPPER-SAME? ( n -- bool )
   {: cp:n :}
   OUT @ 0 VEC:RESIZE
   cp ONE-SCALAR OUT @ SIMPLE-UPPER
   cp SIMPLE-UPPER-SCALAR ONE-SCALAR OUT @ VEC:BYTES STR:= ;

: LOWER-SAME? ( n -- bool )
   {: cp:n :}
   OUT @ 0 VEC:RESIZE
   cp ONE-SCALAR OUT @ SIMPLE-LOWER
   cp SIMPLE-LOWER-SCALAR ONE-SCALAR OUT @ VEC:BYTES STR:= ;

\ The first scalar a test answers false for, else -1.
: FIRST-MISMATCH ( [ n -- bool ] -- n )
   {: same :}
   $110000 0 ?do
      i UNICODE-CLASS:SCALAR? if
         i same execute 0= if i unloop exit then
      then
   loop -1 ;

: SIMPLE-SCALARS ( -- )
   [: UPPER-SAME? ;] FIRST-MISMATCH -1 T=
   [: LOWER-SAME? ;] FIRST-MISMATCH -1 T=
   $131 SIMPLE-UPPER-SCALAR $131 T=
   $130 SIMPLE-LOWER-SCALAR $130 T=
   $D800 SIMPLE-UPPER-SCALAR $D800 T=
   $110000 SIMPLE-LOWER-SCALAR $110000 T= ;

2 TYPED-BUFFER UT-CELLS n
2 BUFFER: UT-BYTES

\ A generated table whose entry is no decimal number fitting its storage.
: TABLE-REFUSALS ( -- )
   s" 0 UT-CELLS UNICODE-TABLE:ENTRIES 1 x2 ;ENTRIES drop"
   TEST-EVAL:RC UNICODE-TABLE:E-ENTRY T=
   s" UT-BYTES UNICODE-TABLE:BYTES 1 256 ;BYTES drop"
   TEST-EVAL:RC UNICODE-TABLE:E-ENTRY T= ;

: CANARY! ( -- )
   OUT @ 0 VEC:RESIZE s" ab" OUT @ VEC:APPEND ;

: CANARY= ( -- )
   OUT @ VEC:BYTES s" ab" T$= ;

: FOLD-PREFLIGHT ( -- )
   CANARY!
   [: s\" x\xFF" OUT @ UNICODE:FOLD ;] E-UTF8 TTHROWSQ CANARY=
   [: s\" \xC0\xAF" FOLDED-BYTES drop ;] E-UTF8 TTHROWSQ
   s" İ" OUT @ UNICODE:FOLD
   OUT @ VEC:BYTES s\" abi\xCC\x87" T$=
   s" Straße" s" strasse" FOLDED= ;

: LOWER-PREFLIGHT ( -- )
   CANARY!
   [: s\" x\xFF" OUT @ UNICODE:LOWER ;] E-UTF8 TTHROWSQ CANARY=
   [: s\" \xC0\xAF" LOWERED-BYTES drop ;] E-UTF8 TTHROWSQ
   [: s" x" STR:DATA -1 >str LOWERED-BYTES drop ;] E-UTF8 TTHROWSQ
   s" Az" s" Az" LOWERS-TO? TFALSE
   s" STRASSE" s" straße" LOWERS-TO? TFALSE
   s" Straße" s" Straße" LOWERS-TO? TFALSE
   [: s\" x\xFF" s" x" LOWERS-TO? drop ;] E-UTF8 TTHROWSQ
   [: s" x" s\" x\xFF" LOWERS-TO? drop ;] E-UTF8 TTHROWSQ ;

: SAME-LOWER ( -- )
   s" Ꭰ.txt" s" ꭰ.txt" LOWER= TTRUE
   s" Straße" s" strasse" LOWER= TFALSE
   s" ABC" s" abc" LOWER= TTRUE
   s" ΟΔΟΣ" s" οδος" LOWER= TTRUE
   [: s\" x\xFF" s" x" LOWER= drop ;] E-UTF8 TTHROWSQ
   [: s" x" s\" x\xFF" LOWER= drop ;] E-UTF8 TTHROWSQ ;

: SAME-SIMPLE-CASE ( -- )
   s" ß" s" SS" SIMPLE-CASE= TFALSE
   [: s\" x\xFF" s" x" SIMPLE-CASE= drop ;] E-UTF8 TTHROWSQ ;

: CHUNK$ ( -- str )
   8 RND% case
      0 of s" ẞ" endof
      1 of s" İ" endof
      2 of s" УКРАЇНА" endof
      3 of s" ﬃ" endof
      4 of s" Σςσ" endof
      5 of s" é😀" endof
      6 of s\" A\zB" endof
      s" abc 019" swap
   endcase ;

\ Text of up to 15 chunks folds to FOLDED-BYTES bytes, matches its fold under
\ CASEFOLD= and folds to itself again.
: FOLD-OK? ( -- bool )
   PROP:BUF-RESET
   0 begin dup 15 <  11 MORE?  and while CHUNK$ BUF+ 1+ repeat drop
   s" text [" NOTE  BUF$ NOTE  s" ]; " NOTE
   OUT @ 0 VEC:RESIZE BUF$ OUT @ UNICODE:FOLD
   OUT @ VEC:BYTES {: folded:str :}
   BUF$ FOLDED-BYTES folded STR:LEN s" FOLDED-BYTES" AGREE
   BUF$ folded CASEFOLD= 0= if
      s" text and its fold differ under CASEFOLD=" FAIL
   then
   SECOND @ 0 VEC:RESIZE folded SECOND @ UNICODE:FOLD
   SECOND @ VEC:BYTES folded s" second fold" AGREE$
   true ;

: RANDOM-FOLDS ( -- )
   2048 FOLD-RUN PROP-CONFIG:COUNT !
   913 FOLD-RUN PROP-CONFIG:SEED !
   FOLD-RUN [: FOLD-OK? ;] CHECK TTRUE ;

: EQUAL ( str str -- )
   over over CASEFOLD= TTRUE
   swap CASEFOLD= TTRUE ;

: DIFFERENT ( str str -- )
   over over CASEFOLD= TFALSE
   swap CASEFOLD= TFALSE ;

: INVALID ( str -- )
   [: dup s" " CASEFOLD= drop ;] catch E-UTF8 T=
   [: dup s" " swap CASEFOLD= drop ;] catch E-UTF8 T=
   drop ;

: BAD-UTF8 ( -- )
   s" x" STR:DATA -1 >str INVALID
   s\" \x80" INVALID
   s\" \xC0\xAF" INVALID
   s\" \xC2" INVALID
   s\" \xE2\x82" INVALID
   s\" \xF0\x9F\x98" INVALID
   s\" \xED\xA0\x80" INVALID
   s\" \xF4\x90\x80\x80" INVALID
   s\" x\xFF" INVALID ;

T-RESET
NEW-VECTORS
s" " s" " EQUAL
s" AbCd" s" aBcD" EQUAL
s" УКРАЇНА Ґ Є І Ї" s" україна ґ є і ї" EQUAL
s" Straße" s" STRASSE" EQUAL
s" ẞ" s" ss" EQUAL
s" Σσς" s" σσσ" EQUAL
s" ﬃ" s" FFI" EQUAL
s" İ" s" i̇" EQUAL
s" I" s" i" EQUAL
s" K" s" k" EQUAL
s" 😀名" s" 😀名" EQUAL
s\" A\zB" s\" a\zb" EQUAL
s" @AZ[`az{ MiXeD" s" @az[`AZ{ mIxEd" EQUAL
s" I" s" ı" DIFFERENT
s" İ" s" i" DIFFERENT
s" é" s" é" DIFFERENT
s" ab" s" abc" DIFFERENT
s" " s" x" DIFFERENT
s\" a\zB" s\" a\zC" DIFFERENT
s" @" s" `" DIFFERENT
s" [" s" {" DIFFERENT
$20 WHITE-SPACE? TTRUE
$A0 WHITE-SPACE? TTRUE
$2009 WHITE-SPACE? TTRUE
$202F WHITE-SPACE? TTRUE
$3000 WHITE-SPACE? TTRUE
$200B WHITE-SPACE? TFALSE
$FEFF WHITE-SPACE? TFALSE
$D800 WHITE-SPACE? TFALSE
$301 MARK? TTRUE
$93E MARK? TTRUE
$20DD MARK? TTRUE
$E48 MARK? TTRUE
$41 MARK? TFALSE
$915 MARK? TFALSE
$30 MARK? TFALSE
$20 MARK? TFALSE
$DC00 MARK? TFALSE
$110000 MARK? TFALSE
$30 UNICODE-CLASS:DIGIT? TTRUE
$39 UNICODE-CLASS:DIGIT? TTRUE
$661 UNICODE-CLASS:DIGIT? TTRUE
$FF10 UNICODE-CLASS:DIGIT? TTRUE
$1D7CE UNICODE-CLASS:DIGIT? TTRUE
$2F UNICODE-CLASS:DIGIT? TFALSE
$3A UNICODE-CLASS:DIGIT? TFALSE
$B2 UNICODE-CLASS:DIGIT? TFALSE
$2160 UNICODE-CLASS:DIGIT? TFALSE
-1 UNICODE-CLASS:DIGIT? TFALSE
$D800 UNICODE-CLASS:DIGIT? TFALSE
$5F UNICODE-CLASS:PUNCTUATION? TTRUE
$2014 UNICODE-CLASS:PUNCTUATION? TTRUE
$28 UNICODE-CLASS:PUNCTUATION? TTRUE
$29 UNICODE-CLASS:PUNCTUATION? TTRUE
$AB UNICODE-CLASS:PUNCTUATION? TTRUE
$BB UNICODE-CLASS:PUNCTUATION? TTRUE
$21 UNICODE-CLASS:PUNCTUATION? TTRUE
$2B UNICODE-CLASS:SYMBOL? TTRUE
$A3 UNICODE-CLASS:SYMBOL? TTRUE
$5E UNICODE-CLASS:SYMBOL? TTRUE
$A9 UNICODE-CLASS:SYMBOL? TTRUE
$41 UNICODE-CLASS:PUNCTUATION? TFALSE
$30 UNICODE-CLASS:PUNCTUATION? TFALSE
$20 UNICODE-CLASS:PUNCTUATION? TFALSE
$E000 UNICODE-CLASS:PUNCTUATION? TFALSE
$378 UNICODE-CLASS:PUNCTUATION? TFALSE
$200B UNICODE-CLASS:PUNCTUATION? TFALSE
$41 UNICODE-CLASS:SYMBOL? TFALSE
$30 UNICODE-CLASS:SYMBOL? TFALSE
$20 UNICODE-CLASS:SYMBOL? TFALSE
$E000 UNICODE-CLASS:SYMBOL? TFALSE
$378 UNICODE-CLASS:SYMBOL? TFALSE
$200B UNICODE-CLASS:SYMBOL? TFALSE
BAD-UTF8
s" " s" " FOLDED=
s" STRAẞE" s" strasse" FOLDED=
s" İ" s" i̇" FOLDED=
s" ẞ" s" ss" FOLDED=
s" УКРАЇНА" s" україна" FOLDED=
s\" A\zB" s\" a\zb" FOLDED=
s" @AZ[`az{ MiXeD" s" @az[`az{ mixed" FOLDED=
FOLD-PREFLIGHT
s" " s" " LOWERED=
s" Straße" s" straße" LOWERED=
s" İ" s" i̇" LOWERED=
s" ΟΔΟΣ" s" οδος" LOWERED=
s" ΓΙΑΝΝΗΣ'S.doc" s" γιαννησ's.doc" LOWERED=
s" Α'Σ" s" α'ς" LOWERED=
s" ʰΣ" s" ʰσ" LOWERED=
s" ΑΣʰ" s" αςʰ" LOWERED=
s" ΑΣ" s" ας" LOWERED=
s" Σ" s" σ" LOWERED=
s" ΑΣΑ" s" ασα" LOWERED=
s\" A\zB" s\" a\zb" LOWERED=
s" @AZ[`az{ MiXeD" s" @az[`az{ mixed" LOWERED=
LOWER-PREFLIGHT
SAME-LOWER
s" Straße" s" STRAßE" SIMPLE-UPPERED=
s" ΑΣ ΟΔΟΣ Σ" s" ασ οδοσ σ" SIMPLE-LOWERED=
SIMPLE-SCALARS
SAME-SIMPLE-CASE
TABLE-REFUSALS
RANDOM-FOLDS
DELETE-VECTORS
T-REPORT
;using
;using
;package
