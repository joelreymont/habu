\ calm-words-test.f - the engine words a catch keeps its cells over are words tier 0
\ compiles to code of its own on every target.
\     bin/hb --load test/calm-words-test.f
\ Such a word calls nothing, faults nowhere and writes no cell but its results. Each
\ primitive is checked in a caught body that empties its inputs' places, runs it and puts
\ a pointer there. Where the pointer may be read after the catch, a word holding the
\ primitive alone must be one callers copy, with no call in its steps. `>r`, `2>r` and
\ their kin state no effect and are not judged here.

require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/float32.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/compiler/native/dict.f

package CALM-WORDS-TEST
public
variable CALM-CELL
private

variable INS                         \ the values the effect takes, and those it leaves
variable OUTS
PTR-VARIABLE SIDE                    \ the one PART counts
TYPED-VARIABLE FIT bool              \ whether a body that holds only values can run it

\ One token of an effect; an input's type goes on the signature in SB.
: PART ( str -- ) {: s:str :}
   s STR:LEN 0= if exit then
   s s" --" STR:= if OUTS SIDE ! exit then
   s STR:DATA c@ [char] [ =  s s" R" STR:= or if false FIT ! then
   1 SIDE @ +!
   SIDE @ INS = if s SB-APPEND s"  " SB-APPEND then ;

\ Puts the inputs of effect E on the signature in SB.
: TAKES ( str -- )
   0 INS !  0 OUTS !  INS SIDE !  true FIT !
   $20 [: PART ;] STR:EACH-SPLIT ;

: ARGS ( -- ) INS @ 0 ?do s" a" SB-APPEND i FMT:SB-INT s"  " SB-APPEND loop ;

\ Whether a catch keeps its cells over word W, whose effect is E.
: CALM? ( str str -- bool ) {: w:str e:str :}
   SB-RESET  s" CALM ( " SB-APPEND e TAKES  s" -- n ) {: " SB-APPEND ARGS
   FIT @ 0= if false exit then
   s" :} 0 0 0 0 0 0 0 0 [: ( n n n n n n n n -- ^n n n n n n n n ) 2drop 2drop 2drop 2drop " SB-APPEND
   ARGS  w SB-APPEND  OUTS @ 0 ?do s"  drop" SB-APPEND loop
   s"  CALM-WORDS-TEST:CALM-CELL 0 0 0 0 0 0 0 ;] catch drop 2drop 2drop 2drop drop @" SB-APPEND
   SB$ CHECK-QUIET-CANDIDATE! -1 = ;

\ Whether record REC is a word callers copy whose steps enter no code.
: INLINE? ( ^n -- bool ) {: rec:^ :}
   rec NDICT:COPY? 0= if false exit then
   rec NDICT:COPY-STEPS {: s:str :}
   0 begin dup s STR:LEN < while
      s swap NDICT:STEP-NEXT {: op:n v:n next:n :}
      op NDICT:STEP-CALL = if false exit then
      next
   repeat drop true ;

variable CALMS                       \ the words found calm, each defined in a word of its own
: HOLDER$ ( -- str ) SB-RESET s" CALM-HOLDER" SB-APPEND CALMS @ FMT:SB-INT SB$ ;

: JUDGE ( str str -- ) {: w:str e:str :}
   w e CALM? 0= if exit then
   1 CALMS +!
   w T-LABEL
   SB-RESET s" : CALM-HOLDER" SB-APPEND CALMS @ FMT:SB-INT
   s"  ( " SB-APPEND e SB-APPEND s" ) " SB-APPEND w SB-APPEND s"  ;" SB-APPEND
   SB$ TEST-EVAL:RC 0 T=
   HOLDER$ XREF-FIND MATCH nullable
      none OF false ENDOF
      some OF INLINE? ENDOF
   ;MATCH TTRUE ;

\ Each effect a primitive's facts text states, between its parentheses.
: EFFECTS ( str -- ) {: w:str :}
   w XREF-FIND MATCH nullable
      none OF exit ENDOF
      some OF XREF:EFFECT$ ENDOF
   ;MATCH
   begin [char] ( STR:CUT while nip
      [char] ) STR:CUT drop swap w swap JUDGE
   repeat 2drop ;

public
: RUN ( -- )
   T-RESET
   s" a word that can fault is not calm" T-LABEL
   s" char+" s" ^u8 -- ^u8 " CALM? TFALSE
   s" /" s" n n -- n " CALM? TFALSE
   s" @" s" ^n -- n " CALM? TFALSE
   PRIM-SPEC:COUNT 0 ?do
      i PRIM-SPEC:KIND@ PRIM-SPEC:K-PRIM =
      i PRIM-SPEC:NAME$ s" NULL-PTR" STR:= 0= and if i PRIM-SPEC:NAME$ EFFECTS then
   loop
   s" NULL-PTR" s" -- ^n " JUDGE     \ alone in a word it is no `^a`
   s" STR:len" s" str -- n " JUDGE
   s" STR:data" s" str -- ^u8 " JUDGE
   s" F32:widen" s" n -- r " JUDGE
   s" F32:narrow" s" r -- n " JUDGE
   s\" s\" ab\"" s" -- str " JUDGE
   s\" s\\\" ab\"" s" -- str " JUDGE
   s" a catch keeps its cells over a calm word" T-LABEL
   s" 2swap" s" a b c d -- c d a b " CALM? TTRUE
   s" STR:len" s" str -- n " CALM? TTRUE
   s\" s\" ab\"" s" -- str " CALM? TTRUE
   T-REPORT ;
;package

CALM-WORDS-TEST:RUN
