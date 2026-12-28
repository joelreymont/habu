\ number-types-test.f - NUMBER's role boundary and static-rejection matrix.
\ Run: bin/hb --load src/lib/number-types-test.f; test/gate-stdlib-cases.f
\ schedules it. option<a> has no polymorphic eliminator (only whole-bundle
\ MATCH), so each `*-SOME?` word MATCHes one concrete instantiation.

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/adt/option.f
require src/lib/number/types.f

\ The bounds mirror the library's independently.
$7FFFFFFFFFFFFFFF constant T-MAX-N                 \ largest nonnegative cell

: BL-SOME? ( option<NUMBER:byte-len> -- bool )
   MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;
: IC-SOME? ( option<NUMBER:item-count> -- bool )
   MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;
: IDX-SOME? ( option<NUMBER:index> -- bool )
   MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;
: BO-SOME? ( option<NUMBER:byte-off> -- bool )
   MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;
: AB-SOME? ( option<NUMBER:alloc-byte-len> -- bool )
   MATCH option
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ A negative raw cell is rejected by the base validator and never reaches the
\ allocator sink (its some arm is where AS-ALLOC-BYTE-LEN runs).
: ALLOC-SOME? ( n -- bool )
   NUMBER:BYTE-LEN
   MATCH option
      none OF false ENDOF
      some OF NUMBER:AS-ALLOC-BYTE-LEN AB-SOME? ENDOF
   ;MATCH ;

: RT-ORDINARY ( -- )                         \ zero valid; positive valid; negative rejected
   5 NUMBER:BYTE-LEN BL-SOME? TTRUE
   0 NUMBER:BYTE-LEN BL-SOME? TTRUE
   T-MAX-N NUMBER:BYTE-LEN BL-SOME? TTRUE
   -1 NUMBER:BYTE-LEN BL-SOME? TFALSE
   5 NUMBER:ITEM-COUNT IC-SOME? TTRUE
   0 NUMBER:ITEM-COUNT IC-SOME? TTRUE
   T-MAX-N NUMBER:ITEM-COUNT IC-SOME? TTRUE
   -1 NUMBER:ITEM-COUNT IC-SOME? TFALSE
   5 NUMBER:INDEX IDX-SOME? TTRUE
   0 NUMBER:INDEX IDX-SOME? TTRUE
   T-MAX-N NUMBER:INDEX IDX-SOME? TTRUE
   -1 NUMBER:INDEX IDX-SOME? TFALSE
   5 NUMBER:BYTE-OFF BO-SOME? TTRUE
   0 NUMBER:BYTE-OFF BO-SOME? TTRUE
   T-MAX-N NUMBER:BYTE-OFF BO-SOME? TTRUE
   -1 NUMBER:BYTE-OFF BO-SOME? TFALSE ;

: RT-ALLOC ( -- )                            \ the allocation sink rejects zero
   1 ALLOC-SOME? TTRUE
   T-MAX-N ALLOC-SOME? TTRUE
   0 ALLOC-SOME? TFALSE
   -1 ALLOC-SOME? TFALSE ;

: RT ( -- )
   T-RESET
   RT-ORDINARY
   RT-ALLOC
   T-REPORT ;
RT

\ CHECK-QUIET-CANDIDATE!: -1 accepted, 0 rejected (type error), 1 uncheckable.
: STAT ( -- )
   T-RESET
   \ positives: a role-preserving swap and the two constructor edges resolve.
   s" GOOD-OFF-SWAP ( NUMBER:byte-off NUMBER:byte-len -- NUMBER:byte-len NUMBER:byte-off ) swap"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" GOOD-BYTE-LEN ( n -- option<NUMBER:byte-len> ) NUMBER:BYTE-LEN"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" GOOD-AS-ALLOC ( NUMBER:byte-len -- option<NUMBER:alloc-byte-len> ) NUMBER:AS-ALLOC-BYTE-LEN"
      CHECK-QUIET-CANDIDATE! -1 T=
   \ negatives: swapped roles, raw n where a role is required, cross-role sink.
   s" BAD-OFF-SWAP ( NUMBER:byte-off NUMBER:byte-len -- NUMBER:byte-off NUMBER:byte-len ) swap"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" BAD-RAW-OFF ( n -- NUMBER:byte-off )"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" BAD-RAW-ALLOC ( n -- option<NUMBER:alloc-byte-len> ) NUMBER:AS-ALLOC-BYTE-LEN"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" BAD-ROLE-ALLOC ( NUMBER:item-count -- option<NUMBER:alloc-byte-len> ) NUMBER:AS-ALLOC-BYTE-LEN"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" BAD-ROLE-VALIDATOR ( NUMBER:byte-off -- option<NUMBER:byte-len> ) NUMBER:BYTE-LEN"
      CHECK-QUIET-CANDIDATE! 0 T=
   T-REPORT ;
STAT

T-RESET

package NUMBER-TYPES-TEST
private

: YES   ( str -- )   CHECK-QUIET-CANDIDATE! -1 T= ;
: NO    ( str -- )   CHECK-QUIET-CANDIDATE!  0 T= ;

\ Every role is one cell wide, so only the nominal family separates an item count
\ from a byte length: `some` rejects a wrong payload role and a wrong instantiation.
s" NF-OK ( NUMBER:byte-len -- option<NUMBER:byte-len> ) OPTION:SOME" YES
s" NF-RAW ( n -- option<NUMBER:byte-len> ) OPTION:SOME" NO
s" NF-BARE ( NUMBER:byte-len -- n ) OPTION:SOME" NO
s" NF-NONE ( -- option<NUMBER:byte-len> ) OPTION:SOME" NO
s" NF-XROLE ( NUMBER:item-count -- option<NUMBER:byte-len> ) OPTION:SOME" NO
s" NF-INST ( NUMBER:byte-len -- option<NUMBER:item-count> ) OPTION:SOME" NO
s" NF-PAY ( NUMBER:byte-len -- option<NUMBER:byte-len> ) OPTION:NONE" NO

;package

T-REPORT
