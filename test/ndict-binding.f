\ Indexed compiler lookup follows live scope and definition changes.
require src/lib/test/assert.f
require src/habu/fnv.f
require src/habu/verify-source.f
require src/lib/fmt.f
require src/compiler/native/dict.f

17 constant NDB-GLOBAL
20 constant SHARED

package NDB-LEFT
7 constant HIDDEN
10 constant SHARED
public
get-current constant WID
19 constant NDB-GLOBAL
29 constant SOLO
31 constant AMBIG
;package

package NDB-RIGHT
public
30 constant SHARED
32 constant AMBIG
;package

package NDB-IMMEDIATE
private
: REPLAY-RA ( -- ) [: s" : NDB-RA ( -- n ) 5 ;" VERIFY:SOURCE-BUF-IN-SCOPE ;] CHECK:SCOPED ;
public

: REPLAY ( str -- ) EFFECT:EMPTY EFFECT:N EFFECT:OUT define-word REPLAY-RA ;

: REPLAY-DOES ( str -- )
   EFFECT:EMPTY EFFECT:N EFFECT:IN define-word
   s" create , does> ( -- n )" evaluate-closed REPLAY-RA ;

;package

package NDICT-BINDING-TEST
using NDICT

\ Test-only record identity and retired-wordlist inspection.
\ No raw record is exported.
: RECORD ( str n -- ^n )
   CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF s" ndict-binding: a record the test made is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF ENDOF
   ;MATCH ;
CAST: REF-WORD ( n -- [ -- n ] )
: REF-VALUE ( n n -- n ) DEF-OCC:CALLABLE REF-WORD execute ;
variable ROLL-SLOT
variable ROLL-OCC
variable MADE-SLOT
variable MADE-OCC


: EV ( str -- ) evaluate-closed ;


: OPEN-SCOPE ( -- )
   S\" package NDB-LEFT using NDICT s\q SHARED\q str> FIXED-VALUE 10 T= ;using ;package" EV
   S\" package NDB-LEFT using NDB-RIGHT using NDICT s\q SHARED\q str> FIXED-VALUE 10 T= ;using ;using ;package" EV
   s" SHARED" str> FIXED-VALUE 20 T=
   s" NDB-LEFT:SOLO" str> FIXED-VALUE 29 T=
   s" NDB-LEFT:HIDDEN" str> SPELL-START 0 T=
   s" HIDDEN" str> SPELL-START 0 T=
   s" NDB-LEFT:SHARED:BAD" str> SPELL-START 0 T=
   s" NDB-NO-PACKAGE:SHARED" str> SPELL-START 0 T= ;


: AMBIGUOUS ( -- )
   S\" using NDB-LEFT using NDB-RIGHT using NDICT s\q AMBIG\q str> SPELL-START drop" EV ;


: USED-SCOPE ( -- )
   S\" using NDB-LEFT using NDB-LEFT using NDICT s\q SOLO\q str> FIXED-VALUE 29 T= ;using ;using ;using" EV
   S\" using NDB-LEFT using NDICT s\q NDB-GLOBAL\q str> FIXED-VALUE 17 T= ;using ;using" EV
   ['] AMBIGUOUS E-USING-AMBIGUOUS TTHROWS
   s" SOLO" str> SPELL-START 0 T=
   s" using NDB-LEFT : NDB-USED ( -- n ) SOLO ; ;using NDB-USED 29 T=" EV ;


: HASH-SLOT ( str n -- n )
   {: name:str wid:n :}
   FNV:BASIS
   name STR:LEN 0 ?do name STR:DATA i + c@ STR:ASCII-LOWER FNV:STEP loop
   wid xor HIDX-MIX *  64 HIDX-BITS - rshift ;


4096 constant PAIR-CAP
PAIR-CAP TYPED-BUFFER PAIRS n
128 constant TEXT-CAP
create TEXT-BUF TEXT-CAP allot
variable TEXT-U


: TEXT$ ( -- str ) TEXT-BUF TEXT-U @ >str ;


: TEXT+ ( str -- )
   {: src:str :}
   src STR:DATA TEXT-BUF TEXT-U @ + src STR:LEN BYTE-COPY
   TEXT-U @ src STR:LEN + TEXT-U ! ;


: NUM+ ( n -- ) FMT:INT$ TEXT+ ;


\ TEXT holds the prefix then k's digits.
: SPELL ( str n -- )
   {: p:str k:n :}
   0 TEXT-U !  p TEXT+  k NUM+ ;


: SLOT-OF ( n -- n )
   {: k:n :}
   s" NDB-COLLIDE-" k SPELL TEXT$ NDB-LEFT:WID HASH-SLOT ;


: EARLIER ( n -- n )                   \ an index below k on k's slot, or -1
   {: k:n :}
   k 0 ?do i PAIRS @ k PAIRS @ = if i unloop exit then loop
   -1 ;


\ The odds that no two of PAIR-CAP names share one of the 2^HIDX-BITS slots
\ are e^-32.
: FIND-PAIR ( -- n n bool )
   PAIR-CAP 0 ?do
      i SLOT-OF i PAIRS !
      i EARLIER dup 0< 0= if i true unloop exit then drop
   loop -1 -1 false ;


: DEFINE-PAIR ( n n -- )
   {: a:n b:n :}
   s" package NDB-LEFT public 41 constant NDB-COLLIDE-"
   a SPELL
   s"  42 constant NDB-COLLIDE-" TEXT+ b NUM+ s"  ;package" TEXT+
   TEXT$ EV ;


: CHECK-PAIR ( n n -- )
   {: a:n b:n :}
   a b DEFINE-PAIR
   s" NDB-LEFT:NDB-COLLIDE-" a SPELL TEXT$ str> FIXED-VALUE 41 T=
   s" ndb-left:ndb-collide-" b SPELL TEXT$ str> FIXED-VALUE 42 T=
   s" undefine NDB-LEFT:NDB-COLLIDE-" a SPELL TEXT$ EV
   s" NDB-LEFT:NDB-COLLIDE-" a SPELL TEXT$ str> SPELL-START 0 T=
   s" NDB-LEFT:NDB-COLLIDE-" b SPELL TEXT$ str> FIXED-VALUE 42 T= ;


: COLLISIONS ( -- )
   FIND-PAIR dup TTRUE {: a:n b:n found:bool :}
   found if a b CHECK-PAIR then ;


: REPLAY-PENDING ( -- )
   S\" s\q NDB-REPLAYED\q NDB-IMMEDIATE:REPLAY 81 ; NDB-REPLAYED 81 T=" EV
   S\" s\q NDB-KEEPER\q NDB-IMMEDIATE:REPLAY-DOES @ ; 83 NDB-KEEPER NDB-KEPT NDB-KEPT 83 T=" EV ;


: REDECLARATION ( -- )
   s" 31 constant NDB-REBIND : NDB-BEFORE ( -- n ) NDB-REBIND ;" EV
   s" NDB-REBIND" 0 RECORD DEF-OCC:SELECT {: old-slot:n old-occ:n :}
   s" undefine NDB-REBIND 32 constant NDB-REBIND" EV
   old-slot old-occ REF-VALUE 31 T=
   s" NDB-REBIND" 0 RECORD DEF-OCC:SELECT {: new-slot:n new-occ:n :}
   new-slot new-occ REF-VALUE 32 T=
   old-occ new-occ T<>
   s" : NDB-AFTER ( -- n ) NDB-REBIND ; NDB-BEFORE 31 T= NDB-AFTER 32 T=" EV
   s" NDB-REBIND" str> FIXED-VALUE 32 T= ;


: RETIRED-LATEST ( -- )
   s" 11 constant NDB-RETIRED" EV
   s" NDB-RETIRED" str> SPELL-START {: first:n :}
   s" undefine NDB-RETIRED 22 constant NDB-RETIRED" EV
   s" NDB-RETIRED" str> SPELL-START {: latest:n :}
   s" undefine NDB-RETIRED" EV
   s" NDB-RETIRED" str> SPELL-START 0 T=
   s" NDB-RETIRED" XREF-RETIRED-WL RECORD XREF-START latest T=
   latest first T<>
   s" NDB-RETIRED" XREF-RETIRED-WL CHECKER-RESOLVE:WL-PROBE
   s" NDB-RETIRED" XREF-RETIRED-WL XREF-FIND-WL = TTRUE ;


public
: CAPTURE-ROLLBACK ( -- )
   s" NDB-ROLLBACK" 0 RECORD DEF-OCC:SELECT
   ROLL-OCC !  ROLL-SLOT ! ;
private

: FAIL-EVALUATION ( -- )
   S\" : NDB-ROLLBACK ( -- n ) 71 ; using NDICT s\q NDB-ROLLBACK\q str> SPELL-START 0<> TTRUE ;using NDICT-BINDING-TEST:CAPTURE-ROLLBACK 73 throw" EV ;


: ROLL-REF ( -- ) ROLL-SLOT @ ROLL-OCC @ REF-VALUE drop ;

: ROLLBACK-CUT ( -- )
   ndict@ {: before:n :}
   \ The whole source frame, the successful definition included, gives back its record.
   ['] FAIL-EVALUATION 73 TTHROWS
   ndict@ before T=
   ROLL-SLOT @ before T=
   s" NDB-ROLLBACK" str> SPELL-START 0 T=
   s" 74 constant NDB-AFTER-ROLLBACK" EV
   s" NDB-AFTER-ROLLBACK" 0 RECORD before XREF-REC = TTRUE
   s" NDB-AFTER-ROLLBACK" str> FIXED-VALUE 74 T=
   \ The occurrence the failed text selected is stale once its slot is reissued.
   ['] ROLL-REF DEF-OCC:E-STALE TTHROWS ;


public
: CAPTURE-MADE ( -- )
   s" NDB-MADE" 0 RECORD DEF-OCC:SELECT
   MADE-OCC !  MADE-SLOT ! ;
private

: MADE-REF ( -- ) MADE-SLOT @ MADE-OCC @ REF-VALUE drop ;

\ does> rewrites the code of the word create made: the occurrence selected
\ before it is stale, and the word's slot holds a new one.
: DOES-REISSUE ( -- )
   S\" : NDB-MAKE ( n -- ) create , NDICT-BINDING-TEST:CAPTURE-MADE does> ( -- n ) @ ; 61 NDB-MAKE NDB-MADE" EV
   ['] MADE-REF DEF-OCC:E-STALE TTHROWS
   s" NDB-MADE" 0 RECORD DEF-OCC:SELECT {: slot:n occ:n :}
   slot MADE-SLOT @ T=
   occ MADE-OCC @ T<>
   slot occ REF-VALUE 61 T= ;


\ A postponed immediate finds its package through the checker's package index
\ (NS-INDEX, src/core/checker.f), which indexes only records made since its last
\ lookup until DICT-CHANGES-CELL moves: an NDICT lowering, namespace-private and
\ replay-private each move it. Each case first postpones a word of the package,
\ so the index has passed that package's record; without the move, the later
\ postpone finds no package and is E-UNDEFINED.

: GONE-TEXT ( -- )
   S\" package NDB-GONE public : NDB-G1 ( -- n ) 1 ; immediate ;package : NDB-GONE-USE ( -- n ) postpone NDB-GONE:NDB-G1 ; 75 throw" EV ;

\ The new package takes the cut package's record, with fresh wids.
: CUT-REINDEX ( -- )
   ndict@ {: before:n :}
   ['] GONE-TEXT 75 TTHROWS
   ndict@ before T=
   s" package NDB-BACK public : NDB-B1 ( -- n ) 2 ; immediate 3 constant NDB-B2 4 constant NDB-B3 ;package" EV
   s" NDB-BACK" BOOT:NAMESPACE-WL RECORD before XREF-REC = TTRUE
   s" : NDB-BACK-USE ( -- n ) postpone NDB-BACK:NDB-B1 ; NDB-BACK-USE 2 T=" EV ;

\ `package` gives the record a qualified definition made a private wordlist.
: REOPEN-PRIVATE ( -- )
   s" : NDB-QUAL:NDB-Q1 ( -- n ) 5 ; immediate : NDB-QUAL-USE ( -- n ) postpone NDB-QUAL:NDB-Q1 ;" EV
   s" package NDB-QUAL private : NDB-Q2 ( -- n ) 6 ; immediate public : NDB-Q3 ( -- n ) postpone NDB-Q2 ; ;package NDB-QUAL:NDB-Q3 6 T=" EV ;

\ The replayed `package` grants it one for the replay's time.
: REPLAY-GRANT ( -- )
   s" : NDB-RQ:NDB-R1 ( -- n ) 7 ; immediate : NDB-RQ-USE ( -- n ) postpone NDB-RQ:NDB-R1 ;" EV
   s" package NDB-RQ private : NDB-R2 ( -- n ) 8 ; immediate public : NDB-R3 ( -- n ) postpone NDB-R2 ; ;package"
   VERIFY:SOURCE-BUF ;


: RUN ( -- )
   T-RESET
   s" package visibility and scope precedence" T-LABEL OPEN-SCOPE T-NEXT
   s" using identity and ambiguity" T-LABEL USED-SCOPE T-NEXT
   s" folded hash collisions retain exact identity" T-LABEL COLLISIONS T-NEXT
   s" a checker replay inside a definition leaves it pending" T-LABEL REPLAY-PENDING T-NEXT
   s" compiled calls retain the binding they captured" T-LABEL REDECLARATION T-NEXT
   s" the retired wordlist returns the latest matching record" T-LABEL RETIRED-LATEST T-NEXT
   s" failed source evaluation gives back its records and occurrences" T-LABEL ROLLBACK-CUT T-NEXT
   s" does> reissues the created word's occurrence" T-LABEL DOES-REISSUE T-NEXT
   s" a package at a cut package's record binds" T-LABEL CUT-REINDEX T-NEXT
   s" a reopened package's private words bind" T-LABEL REOPEN-PRIVATE T-NEXT
   s" a replay's granted private words bind" T-LABEL REPLAY-GRANT T-NEXT
   T-REPORT ;

' RUN
;using
;package
execute
