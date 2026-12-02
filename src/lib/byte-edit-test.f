require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/property.f
require src/lib/byte-edit.f

package BYTE-EDIT-TEST
using EDIT
$100 constant OUTPUT-CAP
create OUTPUT OUTPUT-CAP allot
create BINARY $41 c, 0 c, $FF c, $42 c,
create BINARY-EXPECTED $41 c, $7F c, 0 c, $42 c,
create BINARY-INSERT $7F c, 0 c,

: OPEN ( str -- EDIT:editor )
   {: source:str :}
   HEAP:ALLOCATOR source INIT ;

: RESULT= ( EDIT:editor str -- EDIT:editor )
   {: expected:str :}
   OUTPUT OUTPUT-CAP EDIT:WRITE
   OUTPUT swap >str expected T$= ;

: EXACT-PRESERVATION ( -- )
   BINARY 4 >str OPEN
   1 >OFF 2 >LEN BINARY-INSERT 2 >str REPLACE
   BINARY-EXPECTED 4 >str RESULT= EDIT:CLOSE ;

\ ---- the caught bodies of the failure cases ---------------------------------
\ Each failure body is a word reached by `[']`, not a quotation literal: the
\ editor is read after the catch, `catch` restores stack depth but not contents,
\ and a literal would leave stale<EDIT:editor>, which can be neither read nor
\ dropped. Callee evidence in the checker would admit a literal.
: REPLACE-NEG-OFF ( EDIT:editor -- EDIT:editor ) -1 >OFF 1 >LEN s" x" REPLACE ;
: REPLACE-PAST-END ( EDIT:editor -- EDIT:editor ) 4 >OFF 0 >LEN s" x" REPLACE ;
: REPLACE-PAST-LEN ( EDIT:editor -- EDIT:editor ) 1 >OFF 3 >LEN s" x" REPLACE ;
: REPLACE-NEG-LEN ( EDIT:editor -- EDIT:editor ) 1 >OFF -1 >LEN s" x" REPLACE ;
: REPLACE-NEG-SIZE ( EDIT:editor -- EDIT:editor ) 1 >OFF 1 >LEN s" x" STR:DATA -1 >str REPLACE ;
: WRITE-TINY ( EDIT:editor -- EDIT:editor ) OUTPUT 1 EDIT:WRITE drop ;
: WRITE-SOURCE ( EDIT:editor -- EDIT:editor ) BINARY 4 EDIT:WRITE drop ;
: WRITE-OUTPUT ( EDIT:editor -- EDIT:editor ) OUTPUT OUTPUT-CAP EDIT:WRITE drop ;

: BAD-RANGES ( -- )
   s" abc" OPEN
   ['] REPLACE-NEG-OFF catch E-RANGE T=
   ['] REPLACE-PAST-END catch E-RANGE T=
   ['] REPLACE-PAST-LEN catch E-RANGE T=
   ['] REPLACE-NEG-LEN catch E-RANGE T=
   ['] REPLACE-NEG-SIZE catch E-RANGE T=
   s" abc" RESULT= EDIT:CLOSE ;

: NO-PARTIAL-WRITE ( -- )
   $5A OUTPUT c!
   s" abc" OPEN
   1 >OFF 1 >LEN s" long replacement" REPLACE
   ['] WRITE-TINY catch E-CAPACITY T=
   OUTPUT c@ $5A T=
   s" along replacementc" RESULT= EDIT:CLOSE ;

: ALIAS-FAILURES ( -- )
   BINARY 4 >str OPEN
   ['] WRITE-SOURCE catch E-ALIAS T=
   0 >OFF 0 >LEN OUTPUT 1 >str REPLACE
   ['] WRITE-OUTPUT catch E-ALIAS T=
   EDIT:CLOSE ;

\ ---- WRITE against a splice of drawn edits ---------------------------------
\ Edits are drawn in source order, each a short step past the last one's end,
\ so inserts, replaces and deletes meet at adjacent and equal offsets. MODEL
\ holds the source with each accepted edit spliced in at its shifted offset.
\ Before each edit an edit starting inside the plan may be tried: it must be
\ rejected E-ORDER and change nothing.

500 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config
16 constant ORIGINAL-MOST
16 constant EDITS-MOST
\ Bound on an offset step and on a removed length.
4 constant STEP-MOST
4 constant PUT-MOST
create ORIGINAL ORIGINAL-MOST allot
create POOL EDITS-MOST PUT-MOST * allot
create MODEL OUTPUT-CAP allot
create SPLICED OUTPUT-CAP allot
variable ORIGINAL-LEN
variable POOL-LEN
variable MODEL-LEN
variable LAST-END
variable DELTA
variable EDIT-COUNT
variable EARLY-AT
variable WRONG-CODES

: ORIGINAL$ ( -- str ) ORIGINAL ORIGINAL-LEN @ >str ;
: MODEL$ ( -- str ) MODEL MODEL-LEN @ >str ;

: ORIGINAL-DRAW ( -- )
   0 begin dup ORIGINAL-MOST <  4 PROP:RND% 0<>  and while
      26 PROP:RND% [char] a +  over ORIGINAL + c!  1+
   repeat ORIGINAL-LEN ! ;

: MODEL-RESET ( -- )
   ORIGINAL MODEL ORIGINAL-LEN @ BYTE-COPY
   ORIGINAL-LEN @ MODEL-LEN !
   0 POOL-LEN !  0 LAST-END !  0 DELTA !
   0 EDIT-COUNT !  0 WRONG-CODES ! ;

\ Replacement bytes are upper case, so they stand apart from the source's.
: PUT-DRAW ( -- str )
   POOL POOL-LEN @ + {: base:^ :}
   0 begin dup PUT-MOST <  3 PROP:RND% 0<>  and while
      26 PROP:RND% [char] A +  over base + c!  1+
   repeat {: k:n :}
   POOL-LEN @ k + POOL-LEN !
   base k >str ;

: STEP-DRAW ( n -- n ) 1+ STEP-MOST min PROP:RND% ;

: SPLICE ( n n str -- )
   {: at:n cut:n put:str :}
   at cut + {: rest:n :}
   at put STR:LEN + {: after:n :}
   MODEL SPLICED at BYTE-COPY
   put STR:DATA SPLICED at + put STR:LEN BYTE-COPY
   MODEL rest +  SPLICED after +  MODEL-LEN @ rest -  BYTE-COPY
   MODEL-LEN @ cut - put STR:LEN + MODEL-LEN !
   SPLICED MODEL MODEL-LEN @ BYTE-COPY ;

: NOTE-EDIT ( n n str -- )
   {: at:n cut:n put:str :}
   s" at " at PROP:NOTE-N  s" cut " cut PROP:NOTE-N
   s\" put \"" PROP:NOTE  put PROP:NOTE  s\" \"; " PROP:NOTE ;

: EDIT-DRAW ( EDIT:editor -- EDIT:editor )
   ORIGINAL-LEN @ LAST-END @ - STEP-DRAW LAST-END @ + {: at:n :}
   ORIGINAL-LEN @ at - STEP-DRAW {: cut:n :}
   PUT-DRAW {: put:str :}
   at cut put NOTE-EDIT
   at >OFF cut >LEN put REPLACE
   at DELTA @ + cut put SPLICE
   DELTA @ put STR:LEN + cut - DELTA !
   at cut + LAST-END ! ;

: REPLACE-EARLY ( EDIT:editor -- EDIT:editor )
   EARLY-AT @ >OFF 0 >LEN s" !" REPLACE ;

: EARLY-DRAW ( EDIT:editor -- EDIT:editor )
   LAST-END @ 0= if exit then
   2 PROP:RND% 0= if exit then
   LAST-END @ PROP:RND% EARLY-AT !
   s" early at " EARLY-AT @ PROP:NOTE-N
   ['] REPLACE-EARLY catch E-ORDER <> if
      WRONG-CODES @ 1+ WRONG-CODES !
   then ;

: SAME? ( EDIT:editor -- EDIT:editor bool )
   OUTPUT OUTPUT-CAP EDIT:WRITE {: len:n :}
   OUTPUT len >str MODEL$ STR:= ;

\ WRITE twice: it leaves the plan as it was.
: WRITE-OK? ( -- bool )
   ORIGINAL-DRAW  MODEL-RESET
   s\" source \"" PROP:NOTE  ORIGINAL$ PROP:NOTE  s\" \"; " PROP:NOTE
   ORIGINAL$ OPEN
   begin EDIT-COUNT @ EDITS-MOST <  4 PROP:RND% 0<>  and while
      EARLY-DRAW EDIT-DRAW  EDIT-COUNT @ 1+ EDIT-COUNT !
   repeat
   EARLY-DRAW
   SAME? {: once:bool :}  SAME? {: twice:bool :}
   EDIT:CLOSE
   once twice and  WRONG-CODES @ 0= and ;

: SPLICE-PROPERTY ( -- )
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" WRITE gives the source with the drawn edits spliced in" T-LABEL
   PROPERTY-RUN [: WRITE-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

: CHECKED-OWNERSHIP ( -- )
   s" BYTE-EDIT-DUP ( EDIT:editor -- EDIT:editor EDIT:editor ) dup" CHECK! 0 T=
   s" BYTE-EDIT-DROP ( EDIT:editor -- ) drop" CHECK! 0 T=
   s" BYTE-EDIT-SWAP ( EDIT:editor len off str -- EDIT:editor ) EDIT:REPLACE"
   CHECK! 0 T= ;

T-RESET
EXACT-PRESERVATION
SPLICE-PROPERTY
BAD-RANGES
NO-PARTIAL-WRITE
ALIAS-FAILURES
CHECKED-OWNERSHIP
T-REPORT
;using
;package
