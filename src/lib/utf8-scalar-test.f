\ utf8-scalar-test.f - UTF8:NEXT at every cursor and UTF8:VALID? against a
\ model of Unicode Table 3-7 over bytes drawn by class, and direct tests of
\ calls in turn, cursor bounds, the boundary cut UTF8:FIT, the cut-character
\ check UTF8:CUT?, the predicate UTF8:SCALAR?, the writer UTF8:APPEND-SCALAR
\ and the WTF-8 step UTF8:NEXT-WTF8.

require src/lib/heap.f
require src/lib/test/assert.f
require src/lib/property.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

package UTF8-SCALAR-TEST

$A5 constant CANARY
8 constant MOST-BYTES
2000 constant PROPERTY-CASES

create CASE-BUF 6 allot
create DRAWN MOST-BYTES 2 + allot  \ a canary, the drawn bytes, a canary
variable DRAWN-LEN
TYPED-VARIABLE PROPERTY-RUN PROP:config

: FAIL ( -- )
   1 0 T= ;

: PREP4 ( u8 u8 u8 u8 -- ^u8 )
   CANARY CASE-BUF c!
   CANARY CASE-BUF 5 + c!
   CASE-BUF 4 + c!  CASE-BUF 3 + c!
   CASE-BUF 2 + c!  CASE-BUF 1+ c!
   CASE-BUF 1+ ;

: CANARIES ( -- )
   CASE-BUF c@ CANARY T=
   CASE-BUF 5 + c@ CANARY T= ;

: ASSERT-SCALAR ( str n n n -- )
   {: source:str cursor:n want-scalar:n want-next:n :}
   source cursor UTF8:NEXT
   MATCH UTF8:scalar-step
      scalar OF
         want-next T= want-scalar T=
      ENDOF
      raw-byte OF
         2drop FAIL
      ENDOF
   ;MATCH ;

: DISCARD-STEP ( UTF8:scalar-step -- )
   MATCH UTF8:scalar-step
      scalar OF
         2drop
      ENDOF
      raw-byte OF
         2drop
      ENDOF
   ;MATCH ;

create NESTED-OUTER $C2 c, $A2 c,
create NESTED-INNER $F0 c, $9F c, $98 c, $80 c,

: ASSERT-INNER ( -- )
   NESTED-INNER 4 >str 0 $1F600 4 ASSERT-SCALAR ;

: NESTED-CALL ( -- )
   NESTED-OUTER 2 >str 0 UTF8:NEXT
   MATCH UTF8:scalar-step
      scalar OF
         ASSERT-INNER 2 T= $A2 T=
      ENDOF
      raw-byte OF
         2drop FAIL
      ENDOF
   ;MATCH ;

create STATE-A-BUF $C2 c, $A2 c, $41 c,
create STATE-B-BUF $F0 c, $9F c, $98 c, $80 c, $42 c,
variable STATE-A-CURSOR
variable STATE-B-CURSOR

: STATE-A-FIRST ( -- )
   STATE-A-BUF 3 >str STATE-A-CURSOR @ UTF8:NEXT
   MATCH UTF8:scalar-step
      scalar OF
         STATE-A-CURSOR ! $A2 T=
      ENDOF
      raw-byte OF
         2drop FAIL
      ENDOF
   ;MATCH ;

: STATE-A-SECOND ( -- )
   STATE-A-BUF 3 >str STATE-A-CURSOR @ UTF8:NEXT
   MATCH UTF8:scalar-step
      scalar OF
         STATE-A-CURSOR ! $41 T=
      ENDOF
      raw-byte OF
         2drop FAIL
      ENDOF
   ;MATCH ;

: STATE-B-FIRST ( -- )
   STATE-B-BUF 5 >str STATE-B-CURSOR @ UTF8:NEXT
   MATCH UTF8:scalar-step
      scalar OF
         STATE-B-CURSOR ! $1F600 T=
      ENDOF
      raw-byte OF
         2drop FAIL
      ENDOF
   ;MATCH ;

: STATE-B-SECOND ( -- )
   STATE-B-BUF 5 >str STATE-B-CURSOR @ UTF8:NEXT
   MATCH UTF8:scalar-step
      scalar OF
         STATE-B-CURSOR ! $42 T=
      ENDOF
      raw-byte OF
         2drop FAIL
      ENDOF
   ;MATCH ;

: INTERLEAVED-STATES ( -- )
   0 STATE-A-CURSOR !  0 STATE-B-CURSOR !
   STATE-A-FIRST STATE-B-FIRST STATE-A-SECOND STATE-B-SECOND
   STATE-A-CURSOR @ 3 T=
   STATE-B-CURSOR @ 5 T= ;

: BAD-NEGATIVE-LENGTH ( -- )
   CASE-BUF 1+ -1 >str 0 UTF8:NEXT DISCARD-STEP ;

: BAD-NEGATIVE-CURSOR ( -- )
   CASE-BUF 1+ 1 >str -1 UTF8:NEXT DISCARD-STEP ;

: BAD-END-CURSOR ( -- )
   CASE-BUF 1+ 1 >str 1 UTF8:NEXT DISCARD-STEP ;

: BAD-PAST-CURSOR ( -- )
   CASE-BUF 1+ 1 >str 2 UTF8:NEXT DISCARD-STEP ;

: CURSOR-BOUNDS ( -- )
   $41 0 0 0 PREP4 drop
   [: BAD-NEGATIVE-LENGTH ;] E-STR-BOUNDS TTHROWSQ
   [: BAD-NEGATIVE-CURSOR ;] E-STR-BOUNDS TTHROWSQ
   [: BAD-END-CURSOR ;] E-STR-BOUNDS TTHROWSQ
   [: BAD-PAST-CURSOR ;] E-STR-BOUNDS TTHROWSQ
   [: CASE-BUF 1+ -1 >str UTF8:VALID? drop ;] E-STR-BOUNDS TTHROWSQ
   CANARIES ;

\ The byte classes Table 3-7 tells apart, as least and most byte.
create CLASSES
   $00 , $7F ,  $80 , $8F ,  $90 , $9F ,  $A0 , $BF ,
   $C0 , $C1 ,  $C2 , $DF ,  $E0 , $E0 ,  $E1 , $EC ,
   $ED , $ED ,  $EE , $EF ,  $F0 , $F0 ,  $F1 , $F3 ,
   $F4 , $F4 ,  $F5 , $FF ,
14 constant CLASS-COUNT

: CELL@ ( ^n n -- n ) cells + @ ;

: IN-CLASS ( n n -- n )
   {: lo:n hi:n :}
   3 PROP:RND% {: how:n :}
   how 0= if lo exit then
   how 1 = if hi exit then
   hi lo - 1+ PROP:RND% lo + ;

: DRAW-BYTE ( -- u8 )
   CLASS-COUNT PROP:RND% 2 * {: k:n :}
   CLASSES k CELL@  CLASSES k 1+ CELL@ IN-CLASS >U8 ;

: DRAW ( -- )
   0 DRAWN-LEN !
   begin DRAWN-LEN @ MOST-BYTES <  24 PROP:MORE?  and while
      DRAW-BYTE DRAWN DRAWN-LEN @ 1+ + c!  1 DRAWN-LEN +!
   repeat
   CANARY DRAWN c!  CANARY DRAWN DRAWN-LEN @ 1+ + c! ;

: SOURCE ( -- str ) DRAWN 1+ DRAWN-LEN @ >str ;

: CANARIES-KEPT? ( -- bool )
   DRAWN c@ CANARY =  DRAWN DRAWN-LEN @ 1+ + c@ CANARY =  and ;

: BYTE-AT ( str n -- n ) {: s:str k:n :} s STR:DATA k + c@ ;

\ Table 3-7: a byte's sequence width and the range of the byte after
\ it; width 0 for a byte that starts no well-formed sequence.
: LEAD-FORM ( n -- n n n )
   {: b:n :}
   b $80 < if 1 0 0 exit then
   b $C2 < if 0 0 0 exit then
   b $E0 < if 2 $80 $BF exit then
   b $E0 = if 3 $A0 $BF exit then
   b $ED = if 3 $80 $9F exit then
   b $F0 < if 3 $80 $BF exit then
   b $F0 = if 4 $90 $BF exit then
   b $F4 < if 4 $80 $BF exit then
   b $F4 = if 4 $80 $8F exit then
   0 0 0 ;

: TRAIL-OK? ( str n n n n -- bool )
   {: s:str at:n w:n lo:n hi:n :}
   at w + s STR:LEN > if false exit then
   s at 1+ BYTE-AT {: second:n :}
   second lo < second hi > or if false exit then
   true w 2 ?do s at i + BYTE-AT $C0 and $80 = and loop ;

\ The model's step at a cursor: the scalar or the byte, the next cursor and
\ whether it is a scalar.
: MODEL ( str n -- n n bool )
   {: s:str at:n :}
   s at BYTE-AT {: b:n :}
   b LEAD-FORM {: w:n lo:n hi:n :}
   w 1 = if b at 1+ true exit then
   w 0= if b at 1+ false exit then
   s at w lo hi TRAIL-OK? 0= if b at 1+ false exit then
   b $FF w 1+ rshift and
   w 1 ?do 6 lshift s at i + BYTE-AT $3F and or loop
   at w + true ;

: STEP-OK? ( str n -- bool )
   {: s:str at:n :}
   s at MODEL {: v:n next:n scalar?:bool :}
   s at UTF8:NEXT
   MATCH UTF8:scalar-step
      scalar OF next = swap v = and scalar? and ENDOF
      raw-byte OF next = swap v = and scalar? 0= and ENDOF
   ;MATCH ;

: VALID-STEP ( bool str n -- bool n )
   {: ok:bool s:str at:n :}
   s at MODEL {: v:n next:n scalar?:bool :}
   ok scalar? and next ;

: MODEL-VALID? ( str -- bool )
   {: s:str :}
   true 0 begin dup s STR:LEN < while s swap VALID-STEP repeat drop ;

\ Every cursor decodes as the model says, VALID? agrees with the model's
\ walk, no character takes a byte past the span and neither canary is written.
: DECODES? ( -- bool )
   DRAW SOURCE {: s:str :}
   s" bytes " PROP:NOTE  s PROP:NOTE
   s MODEL-VALID? bool>n  s UTF8:VALID? bool>n  =
   s STR:LEN 0 ?do s i STEP-OK? and loop
   CANARIES-KEPT? and ;

: DECODE-PROPERTY ( -- )
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" NEXT and VALID? against Table 3-7" T-LABEL
   PROPERTY-RUN [: DECODES? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

\ A cap that falls inside a character backs up to its lead; a stray
\ continuation byte is a character of its own, so a cap before one stays.
: FIT-CUTS ( -- )
   $41 $42 0 0 PREP4 2 >str 4 UTF8:FIT 2 T=
   $41 $C3 $A9 $41 PREP4 4 >str 2 UTF8:FIT 1 T=
   $41 $C3 $A9 $41 PREP4 4 >str 3 UTF8:FIT 3 T=
   $F0 $9F $98 $80 PREP4 4 >str 3 UTF8:FIT 0 T=
   $41 $C3 $A9 $41 PREP4 4 >str 0 UTF8:FIT 0 T=
   S\" A\x80\x80\x80\x80\x80" 5 UTF8:FIT 5 T=
   S\" AAAAAAAAAAAAAAAAAAAAAAAAAAAA\xF0\x9F\x98\x80\x80B" 32 UTF8:FIT 32 T=
   S\" \xE0\x80\x80" 1 UTF8:FIT 1 T=
   \ The byte before the span leads a character that crosses the cap; FIT
   \ never reads it.
   S\" \xE2\x80\x80" STR:DATA 1+ 2 >str 1 UTF8:FIT 1 T=
   [: CASE-BUF 1+ 2 >str -1 UTF8:FIT drop ;] E-STR-BOUNDS TTHROWSQ
   [: CASE-BUF 1+ -1 >str 2 UTF8:FIT drop ;] E-STR-BOUNDS TTHROWSQ
   CANARIES ;

\ A lead and fewer continuations than its width are cut only when some ending
\ decodes: the second-byte ranges after $E0, $ED, $F0 and $F4 decide.
: CUT-CHECKS ( -- )
   S\" \xC3" 0 UTF8:CUT? TTRUE
   S\" \xC3\xA9" 0 UTF8:CUT? TFALSE
   S\" \xC0" 0 UTF8:CUT? TFALSE
   S\" \xE0" 0 UTF8:CUT? TTRUE
   S\" \xE0\x80" 0 UTF8:CUT? TFALSE
   S\" \xE0\xA0" 0 UTF8:CUT? TTRUE
   S\" \xED\xA0" 0 UTF8:CUT? TFALSE
   S\" \xED\x9F" 0 UTF8:CUT? TTRUE
   S\" \xF0\x8F" 0 UTF8:CUT? TFALSE
   S\" \xF4\x8F\xBF" 0 UTF8:CUT? TTRUE
   S\" \xF4\x90" 0 UTF8:CUT? TFALSE
   S\" \xF5" 0 UTF8:CUT? TFALSE
   S\" \x80" 0 UTF8:CUT? TFALSE
   S\" A" 0 UTF8:CUT? TFALSE
   S\" A" 1 UTF8:CUT? TFALSE
   S\" A\xC3" 1 UTF8:CUT? TTRUE
   [: CASE-BUF 1+ -1 >str -1 UTF8:CUT? drop ;] E-STR-BOUNDS TTHROWSQ
   [: CASE-BUF 1+ 1 >str 2 UTF8:CUT? drop ;] E-STR-BOUNDS TTHROWSQ ;

\ Each end of the scalar range and of the surrogates, from either side.
: SCALAR-CHECKS ( -- )
   0 UTF8:SCALAR? TTRUE
   $D7FF UTF8:SCALAR? TTRUE
   $E000 UTF8:SCALAR? TTRUE
   $10FFFF UTF8:SCALAR? TTRUE
   -1 UTF8:SCALAR? TFALSE
   $D800 UTF8:SCALAR? TFALSE
   $DFFF UTF8:SCALAR? TFALSE
   $110000 UTF8:SCALAR? TFALSE ;

\ The bytes one scalar appends to an empty vector.
: SCALAR= ( n str -- )
   {: scalar:n want:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   scalar v UTF8:APPEND-SCALAR
   v VEC:BYTES want T$=
   v VEC:DELETE ;

\ The last and first scalar of each UTF-8 length.
: APPEND-SCALARS ( -- )
   $7F s\" \x7F" SCALAR=
   $80 s\" \xC2\x80" SCALAR=
   $7FF s\" \xDF\xBF" SCALAR=
   $800 s\" \xE0\xA0\x80" SCALAR=
   $FFFF s\" \xEF\xBF\xBF" SCALAR=
   $10000 s\" \xF0\x90\x80\x80" SCALAR=
   $10FFFF s\" \xF4\x8F\xBF\xBF" SCALAR= ;

\ A step as its variant (0 scalar, 1 raw byte), number and next cursor.
: STEP-FIELDS ( UTF8:scalar-step -- n n n )
   MATCH UTF8:scalar-step
      scalar OF 0 -rot ENDOF
      raw-byte OF 1 -rot ENDOF
   ;MATCH ;

: WTF8= ( str n n n n -- )
   {: source:str cursor:n want-kind:n want:n want-next:n :}
   source cursor UTF8:NEXT-WTF8 STEP-FIELDS
   want-next T= want T= want-kind T= ;

\ Surrogates in three bytes, lone or after another character, are scalars; a
\ high one's bytes before a low one's are not WTF-8; a four-byte scalar steps as
\ NEXT steps.
: WTF8-STEPS ( -- )
   S\" \xED\xA0\x80" 0 0 $D800 3 WTF8=
   S\" \xED\xBF\xBF" 0 0 $DFFF 3 WTF8=
   S\" \xED\xA0\x80\xED\xB0\x80" 0 1 $ED 1 WTF8=
   S\" \xED\xB0\x80A" 0 0 $DC00 3 WTF8=
   S\" \xED\xB0\x80A" 3 0 $41 4 WTF8=
   S\" \xF0\x9F\x98\x80" 0 UTF8:NEXT STEP-FIELDS
   S\" \xF0\x9F\x98\x80" 0 UTF8:NEXT-WTF8 STEP-FIELDS
   {: kind:n n:n next:n :}
   next T= n T= kind T= ;

public

: RUN ( -- )
   T-RESET
   NESTED-CALL INTERLEAVED-STATES CURSOR-BOUNDS DECODE-PROPERTY
   FIT-CUTS CUT-CHECKS SCALAR-CHECKS APPEND-SCALARS WTF8-STEPS ;

;package

UTF8-SCALAR-TEST:RUN
T-REPORT
