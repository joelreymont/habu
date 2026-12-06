\ pool-test.f - POOL: RETIRE runs its hit and then last, and gives the entry
\ back; a retired handle finds nothing and its entry's next fill answers
\ another handle; USE and RETIRE of a stale handle run miss; FIND answers
\ none for 0, a number never claimed and a generation made even; entries
\ past the first chunk keep their own marks; NUMBER-OF answers an entry's
\ number from its address, in the first chunk and later ones, and 0 for an
\ address one cell into an entry or of another pool's entry; BOUNDS spans
\ every number claimed, released ones included, and no more; tasks claiming
\ and releasing at once never hold one entry twice; RETIRE returns while a
\ USE is inside, and the last use to end runs last once, after which the
\ entry is claimable; a throw inside USE wins over the throw of a last run
\ after it and reaches USE's caller; a throw out of last reaches its caller
\ and the entry is given back.
\ Run: bin/hb --load src/lib/pool-test.f </dev/null
require src/lib/test/assert.f
require src/lib/task.f
require src/lib/test/wait.f
require src/lib/adt/result.f
require src/lib/adt/nullable.f
require src/lib/pool.f

package POOL-TEST
private

-9963 constant E-HOLDER   \ this file's own fixture rejection, outside every lib block
-9964 constant E-LAST     \ this file's own fixture rejection, outside every lib block
1 32 lshift constant GEN-ONE

STRUCTURE item DERIVE addr
   FIELD mark n
;STRUCTURE

TYPED-VARIABLE ONE POOL:pool<item> SCRATCH-ONLY
TYPED-VARIABLE SHARED POOL:pool<item> SCRATCH-ONLY
TYPED-VARIABLE USED POOL:pool<item> SCRATCH-ONLY

: CLAIM ( ^POOL:pool<item> -- n )
   [type] item POOL:CLAIM ;

: FOUND? ( ^POOL:pool<item> n -- bool )
   POOL:FIND MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

: MARK-OF ( ^POOL:pool<item> n -- n )
   POOL:FIND MATCH nullable
      none OF -1 ENDOF
      some OF ITEM-MARK @ ENDOF
   ;MATCH ;

\ last of every USE and RETIRE here: counts its runs, keeps the mark.
variable LASTS
variable LAST-MARK

: COUNT-LAST ( ^item -- )
   ITEM-MARK @ LAST-MARK !  1 LASTS atomic-add drop ;

: LAST-THROW ( ^item -- )
   COUNT-LAST  E-LAST throw ;

: RETIRE ( ^POOL:pool<item> n -- n )
   [: drop 1 ;] [: 0 ;] [: COUNT-LAST ;] POOL:RETIRE ;

: JOIN-OK ( ^n -- )
   TASK:JOIN MATCH result
      ok OF 0 T= ENDOF
      err OF 0 T= ENDOF
   ;MATCH ;

\ ---- one task -------------------------------------------------------------
: STALE-USE ( n -- n )
   ONE swap [: drop 1 ;] [: 0 ;] [: COUNT-LAST ;] POOL:USE ;

: T-CYCLE ( -- )
   s" a retired handle finds nothing; the entry's next fill has another handle"
   T-LABEL
   0 LASTS !  0 LAST-MARK !
   ONE CLAIM {: n:n :}
   7 ONE n POOL:AT ITEM-MARK !
   ONE n POOL:OPEN {: h:n :}
   ONE h MARK-OF 7 T=
   ONE h RETIRE 1 T=
   LASTS @ 1 T=
   LAST-MARK @ 7 T=
   ONE h FOUND? TFALSE
   ONE CLAIM {: m:n :}
   m n T=
   8 ONE m POOL:AT ITEM-MARK !
   ONE m POOL:OPEN {: h2:n :}
   h2 h T<>
   ONE h FOUND? TFALSE
   ONE h RETIRE 0 T=
   h STALE-USE 0 T=
   LASTS @ 1 T=
   ONE h2 [: ITEM-MARK @ ;] [: -1 ;] [: COUNT-LAST ;] POOL:USE 8 T=
   LASTS @ 1 T=
   ONE h2 RETIRE 1 T=
   LASTS @ 2 T=
   LAST-MARK @ 8 T= ;

\ A number past every chunk linked faults unless FIND bounds it first.
: T-FIND-NONE ( -- )
   s" FIND answers none for 0, a number never claimed, an even generation"
   T-LABEL
   ONE CLAIM {: n:n :}
   ONE n POOL:OPEN {: h:n :}
   ONE h RETIRE 1 T=
   ONE 0 FOUND? TFALSE
   ONE  n 100000 + GEN-ONE or  FOUND? TFALSE
   ONE  h GEN-ONE +  FOUND? TFALSE ;

\ 10000 entries fill eight chunks; an entry placed outside its chunk or
\ over another entry faults or loses its mark.
10000 constant GROWN
TYPED-VARIABLE WIDE POOL:pool<item> SCRATCH-ONLY
variable LOST

: MARKED ( -- n )
   WIDE CLAIM {: n:n :}
   n WIDE n POOL:AT ITEM-MARK !
   n ;

: KEPT ( n -- ) {: n:n :}
   WIDE n POOL:AT ITEM-MARK @ n = if exit then
   1 LOST +! ;

: T-GROW ( -- )
   s" entries of later chunks keep their own marks" T-LABEL
   0 LOST !
   MARKED {: n:n :}
   GROWN 1 ?do MARKED drop loop
   GROWN 0 ?do n i + KEPT loop
   LOST @ 0 T= ;

\ An address inside an entry, for NUMBER-OF to reject.
CAST: >ITEM ( ^n -- ^item )

\ After T-GROW: WIDE's next number is GROWN past its first.
: T-NUMBER-OF ( -- )
   s" NUMBER-OF answers an entry's number from its address" T-LABEL
   WIDE CLAIM {: m:n :}
   m GROWN - {: n:n :}
   WIDE  WIDE n POOL:AT  POOL:NUMBER-OF n T=
   WIDE  WIDE n 64 + POOL:AT  POOL:NUMBER-OF n 64 + T=
   WIDE  WIDE m POOL:AT  POOL:NUMBER-OF m T=
   WIDE  WIDE m POOL:AT ITEM-MARK CELL + >ITEM
   POOL:NUMBER-OF 0 T=
   ONE CLAIM {: k:n :}
   WIDE  ONE k POOL:AT  POOL:NUMBER-OF 0 T=
   ONE k POOL:RELEASE
   WIDE m POOL:RELEASE ;

TYPED-VARIABLE BOUNDED POOL:pool<item> SCRATCH-ONLY

: SPANNED? ( n n n -- bool ) {: n:n lim:n start:n :}
   n start >= n lim < and ;

: T-BOUNDS ( -- )
   s" BOUNDS spans every number claimed, released ones too"
   T-LABEL
   BOUNDED POOL:BOUNDS 0 T= 0 T=
   BOUNDED CLAIM BOUNDED CLAIM {: a:n b:n :}
   BOUNDED b POOL:RELEASE
   BOUNDED CLAIM b T=
   BOUNDED CLAIM {: c:n :}
   BOUNDED c POOL:RELEASE
   BOUNDED POOL:BOUNDS {: lim:n start:n :}
   a lim start SPANNED? TTRUE
   b lim start SPANNED? TTRUE
   c lim start SPANNED? TTRUE
   lim start - 3 T= ;
\ ---- tasks claiming at once ------------------------------------------------
100000 constant ROUNDS
variable NEXT-MARK
variable CLASHES
TASK:MIN-STACK TASK:TASK CLAIMER-A
TASK:MIN-STACK TASK:TASK CLAIMER-B
TASK:MIN-STACK TASK:TASK CLAIMER-C
TASK:MIN-STACK TASK:TASK CLAIMER-D

: CHECK-MARK ( n n -- ) {: n:n mark:n :}
   SHARED n POOL:AT ITEM-MARK @ mark = if exit then
   1 CLASHES atomic-add drop ;

\ Two entries held at once, so pops and pushes meet a stack of any depth.
: ROUND ( n -- ) {: mark:n :}
   SHARED CLAIM SHARED CLAIM {: a:n b:n :}
   mark SHARED a POOL:AT ITEM-MARK !
   mark SHARED b POOL:AT ITEM-MARK !
   a mark CHECK-MARK  b mark CHECK-MARK
   SHARED a POOL:RELEASE  SHARED b POOL:RELEASE ;

: CLAIMER-BODY ( -- )
   1 NEXT-MARK atomic-add 1+ {: mark:n :}
   ROUNDS 0 ?do mark ROUND loop
   0 TASK:RETURN ;

: T-TASKS ( -- )
   s" tasks claiming and releasing at once never hold one entry twice"
   T-LABEL
   0 CLASHES !
   ['] CLAIMER-BODY CLAIMER-A TASK:ACTIVATE
   ['] CLAIMER-BODY CLAIMER-B TASK:ACTIVATE
   ['] CLAIMER-BODY CLAIMER-C TASK:ACTIVATE
   ['] CLAIMER-BODY CLAIMER-D TASK:ACTIVATE
   CLAIMER-A JOIN-OK  CLAIMER-B JOIN-OK
   CLAIMER-C JOIN-OK  CLAIMER-D JOIN-OK
   CLASHES @ 0 T= ;

\ ---- a use that races RETIRE --------------------------------------------
\ A holder's use ends only once LET-GO is set after RETIRE returned, so a
\ RETIRE that waited for it never returns and the holder's use ends last.
variable HANDLE
variable ENTERED
variable LET-GO
variable ENDED
TASK:MIN-STACK TASK:TASK HOLDER
TASK:MIN-STACK TASK:TASK THROWER

: AWAIT-LET-GO ( -- )
   [: LET-GO atomic@ 0<> ;] TEST-WAIT:POLL ;

: HOLD ( ^item -- )
   drop  1 ENTERED atomic!
   AWAIT-LET-GO
   1 ENDED atomic! ;

: HOLDER-BODY ( -- )
   USED HANDLE @ [: HOLD ;] [: ;] [: COUNT-LAST ;] POOL:USE
   0 TASK:RETURN ;

: HOLD-THROW ( ^item -- )
   drop  1 ENTERED atomic!
   AWAIT-LET-GO  E-HOLDER throw ;

: THROWER-USE ( -- )
   USED HANDLE @ [: HOLD-THROW ;] [: ;] [: LAST-THROW ;] POOL:USE ;

: THROWER-BODY ( -- )
   [: THROWER-USE ;] catch TASK:RETURN ;

\ An entry of USED opened, its handle in HANDLE; answers its number.
: OPEN-USED ( -- n )
   USED CLAIM {: n:n :}
   USED n POOL:OPEN HANDLE !
   0 ENTERED !  0 LET-GO !  0 ENDED !  0 LASTS !
   n ;

: T-USE-WAIT ( -- )
   s" RETIRE returns while a USE is inside; the last use to end runs last"
   T-LABEL
   OPEN-USED {: n:n :}
   ['] HOLDER-BODY HOLDER TASK:ACTIVATE
   ENTERED 1 HOLDER TEST-WAIT:FOR-CELL
   USED HANDLE @ RETIRE 1 T=
   ENDED atomic@ 0 T=
   LASTS atomic@ 0 T=
   USED CLAIM {: other:n :}
   other n T<>
   1 LET-GO atomic!
   HOLDER JOIN-OK
   LASTS @ 1 T=
   USED CLAIM n T=
   USED n POOL:RELEASE
   USED other POOL:RELEASE ;

: T-USE-THROW ( -- )
   s" a throw inside USE wins over last's and reaches USE's caller" T-LABEL
   OPEN-USED {: n:n :}
   ['] THROWER-BODY THROWER TASK:ACTIVATE
   ENTERED 1 THROWER TEST-WAIT:FOR-CELL
   USED HANDLE @ RETIRE 1 T=
   LASTS atomic@ 0 T=
   1 LET-GO atomic!
   THROWER TASK:JOIN MATCH result
      ok OF ENDOF
      err OF drop 0 ENDOF
   ;MATCH E-HOLDER T=
   LASTS @ 1 T=
   USED CLAIM n T=
   USED n POOL:RELEASE ;

: T-LAST-THROW ( -- )
   s" a throw out of last reaches its caller and the entry is given back"
   T-LABEL
   OPEN-USED {: n:n :}
   [: USED HANDLE @ [: drop 1 ;] [: 0 ;] [: LAST-THROW ;] POOL:RETIRE drop ;]
   catch E-LAST T=
   LASTS @ 1 T=
   USED CLAIM n T=
   USED n POOL:RELEASE ;

public

: POOL-TEST-RUN ( -- )
   T-RESET
   T-CYCLE
   T-FIND-NONE
   T-GROW
   T-NUMBER-OF
   T-BOUNDS
   T-TASKS
   T-USE-WAIT
   T-USE-THROW
   T-LAST-THROW
   T-REPORT ;

;package

POOL-TEST:POOL-TEST-RUN
