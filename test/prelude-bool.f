\ prelude-bool.f - bool>n gives -1 for true and 0 for false whatever made
\ the bool: a literal, a compare, a `0=` of a fetched cell, a fetched `bool`
\ field and a narrow field fetched and tested with `0<>`, each in a definition
\ and at top level.

require src/lib/prelude.f
require src/lib/test/assert.f

package PRELUDE-BOOL
public

variable CELL

private

STRUCTURE held DERIVE addr
   FIELD on bool
   FIELD mark u8
;STRUCTURE

TYPED-VARIABLE REC held

public

: ON-AT ( -- ^bool ) REC HELD-ON ;
: MARK-AT ( -- ^u8 ) REC HELD-MARK ;

private

: SET ( -- )
   true REC HELD-ON !  1 REC HELD-MARK c!  0 CELL ! ;

: LITERALS ( -- )
   true bool>n -1 T=  false bool>n 0 T= ;

: COMPARES ( -- )
   3 4 < bool>n -1 T=  4 3 < bool>n 0 T= ;

: FETCHED ( -- )
   CELL @ 0= bool>n -1 T=  CELL @ 1+ 0= bool>n 0 T= ;

: FIELDS ( -- )
   REC HELD-ON @ bool>n -1 T=  REC HELD-ON @ 0= bool>n 0 T=
   REC HELD-MARK c@ 0<> bool>n -1 T=  REC HELD-MARK c@ 1- 0<> bool>n 0 T= ;

public

: RUN ( -- )
   SET LITERALS COMPARES FETCHED FIELDS ;

;package

T-RESET
PRELUDE-BOOL:RUN
true bool>n -1 T=  false bool>n 0 T=
3 4 < bool>n -1 T=  4 3 < bool>n 0 T=
PRELUDE-BOOL:CELL @ 0= bool>n -1 T=
PRELUDE-BOOL:ON-AT @ bool>n -1 T=
PRELUDE-BOOL:MARK-AT c@ 0<> bool>n -1 T=
PRELUDE-BOOL:MARK-AT c@ 1- 0<> bool>n 0 T=
T-CASES 18 T=
T-REPORT
