\ emission.f - one sealed transient emission: bytes, function starts, call and
\ address sites, in no machine's terms. publish.f reads
\ them while they stand sealed and decodes nothing; the backend decodes its
\ own forms when sealing. Offsets are bytes from the emission's first byte;
\ targets are absolute addresses. The readers answer from SEAL until CLEAR.

require src/lib/prelude.f
require src/lib/error.f
require src/compiler/target.f

package NEMIT
private

ENUM state empty open sealed ;ENUM
TYPED-VARIABLE ST state

PTR-VARIABLE CODE-AT                 \ the emission's first byte
variable CODE-N                      \ and how many bytes it is
variable PATCH-AT                    \ x86 created-word does> jump, or -1
variable HAS-PLACE                   \ whether the emission was measured from a placement
variable PLACE-N                     \ and which
TYPED-VARIABLE ARCH-AT CTARGET:arch  \ the machine the bytes are for

variable N-FUNS
DYNAMIC-BUFFER FUN-OFF-BUF n         \ where each function starts
variable N-CALLS
DYNAMIC-BUFFER CALL-OFF-BUF n        \ where a call or leaving branch sits
DYNAMIC-BUFFER CALL-KIND-BUF n       \ CALL or TAIL
DYNAMIC-BUFFER CALL-TGT-BUF n        \ the absolute address it goes to
DYNAMIC-BUFFER CALL-IMPL-BUF n       \ published implementation id at emission
DYNAMIC-BUFFER CALL-LOC-BUF n        \ retained definition-body offset
variable N-ADDRS
DYNAMIC-BUFFER ADDR-OFF-BUF n        \ where an address chain starts
DYNAMIC-BUFFER ADDR-KIND-BUF n       \ which kind of address it carries
DYNAMIC-BUFFER ADDR-VALUE-BUF n      \ the address, or its own function's offset
variable SHAPE-IN                    \ the record's register shape: cells it takes
variable SHAPE-OUT                   \ and gives back in registers

: SEAL-CK ( -- )
   ST @
   MATCH state
      empty OF E-NEMIT-STATE throw ENDOF
      open OF E-NEMIT-STATE throw ENDOF
      sealed OF ENDOF
   ;MATCH ;


: OPEN-CK ( -- )
   ST @
   MATCH state
      empty OF E-NEMIT-STATE throw ENDOF
      open OF ENDOF
      sealed OF E-NEMIT-STATE throw ENDOF
   ;MATCH ;


: IDX-CK ( n n -- n ) {: i:n count:n :}
   i 0 <  i count >= or if E-NEMIT-ENTRY throw then
   i ;

: OFFSET-CK ( n -- n )
   CODE-N @ IDX-CK ;

public

\ The kinds of a call site: a call that comes back, and a branch that leaves the
\ emission for good.
0 constant CALL
1 constant TAIL

\ The kinds ADDR-SITE-KIND@ answers: the site holds a data or a code address.
1 constant ADDR-DATA
2 constant ADDR-CODE
ADDR-CODE constant ADDR-KIND-MAX

: SIZE ( -- n )
   SEAL-CK CODE-N @ ;

: BYTES ( -- ^u8 )
   SEAL-CK CODE-AT @ ;

: PATCH-SLOT ( -- n )
   SEAL-CK PATCH-AT @ ;

: ARCH ( -- CTARGET:arch )
   SEAL-CK ARCH-AT @ ;

: FUNCTIONS ( -- n )
   SEAL-CK N-FUNS @ ;

: FUNCTION-OFFSET@ ( n -- n )
   SEAL-CK N-FUNS @ IDX-CK FUN-OFF-BUF @ ;

: PLACED? ( -- bool )
   SEAL-CK HAS-PLACE @ 0<> ;

: PLACEMENT ( -- n )
   SEAL-CK
   HAS-PLACE @ 0= if E-NEMIT-STATE throw then
   PLACE-N @ ;

: CALL-SITES ( -- n )
   SEAL-CK N-CALLS @ ;

: CALL-SITE@ ( n -- n )
   SEAL-CK N-CALLS @ IDX-CK CALL-OFF-BUF @ ;

: CALL-KIND@ ( n -- n )
   SEAL-CK N-CALLS @ IDX-CK CALL-KIND-BUF @ ;

: CALL-TARGET@ ( n -- n )
   SEAL-CK N-CALLS @ IDX-CK CALL-TGT-BUF @ ;

: CALL-IMPL@ ( n -- n )
   SEAL-CK N-CALLS @ IDX-CK CALL-IMPL-BUF @ ;

: CALL-LOC@ ( n -- n )
   SEAL-CK N-CALLS @ IDX-CK CALL-LOC-BUF @ ;

: ADDR-SITES ( -- n )
   SEAL-CK N-ADDRS @ ;

: ADDR-SITE@ ( n -- n )
   SEAL-CK N-ADDRS @ IDX-CK ADDR-OFF-BUF @ ;

: ADDR-SITE-KIND@ ( n -- n )
   SEAL-CK N-ADDRS @ IDX-CK ADDR-KIND-BUF @ ;

: ADDR-SITE-VALUE@ ( n -- n )
   SEAL-CK N-ADDRS @ IDX-CK ADDR-VALUE-BUF @ ;

\ The register shape its record's units trailer records, n then m; 0 0 for an
\ emission whose unit 0 is no entry unit.
: SHAPE ( -- n n )
   SEAL-CK SHAPE-IN @ SHAPE-OUT @ ;

\ ---- filling the tables, which only a backend does ---------------------------
\ Nonthrowing: the backend runs it on both paths, the rejecting one
\ included.
: CLEAR ( -- )
   construct state empty ST !
   s" " STR:DATA CODE-AT !
   0 CODE-N !
   -1 PATCH-AT !
   0 HAS-PLACE !  0 PLACE-N !
   0 N-FUNS !  0 N-CALLS !  0 N-ADDRS !
   0 SHAPE-IN !  0 SHAPE-OUT ! ;

\ The bytes stay the backend's: they are read in place until CLEAR. OPEN over an
\ uncleared emission is rejected, and the architecture it names makes a reader
\ for another machine reject before copying a byte.
: OPEN ( str CTARGET:arch -- ) {: s:str a:CTARGET:arch :}
   ST @
   MATCH state
      empty OF ENDOF
      open OF E-NEMIT-STATE throw ENDOF
      sealed OF E-NEMIT-STATE throw ENDOF
   ;MATCH
   s STR:LEN 1 < if E-NEMIT-ENTRY throw then
   s STR:DATA CODE-AT !  s STR:LEN CODE-N !
   -1 PATCH-AT !
   a ARCH-AT !
   construct state open ST ! ;

: PLACE ( n -- ) {: at:n :}
   OPEN-CK
   at PLACE-N !  1 HAS-PLACE ! ;

: PATCH-SLOT! ( n -- ) {: off:n :}
   OPEN-CK off OFFSET-CK drop
   PATCH-AT @ -1 <> if E-NEMIT-ENTRY throw then
   off PATCH-AT ! ;

: FUNCTION+ ( n -- ) {: off:n :}
   OPEN-CK off OFFSET-CK drop
   N-FUNS @ {: k:n :}
   k 1+ FUN-OFF-BUF-RESERVE
   off k FUN-OFF-BUF !
   k 1+ N-FUNS ! ;

: CALL-SITE+ ( n n n n n -- )
   {: off:n kind:n target:n impl:n loc:n :}
   OPEN-CK off OFFSET-CK drop
   kind CALL <>  kind TAIL <> and if E-NEMIT-ENTRY throw then
   N-CALLS @ {: k:n :}
   k 1+ CALL-OFF-BUF-RESERVE
   k 1+ CALL-KIND-BUF-RESERVE
   k 1+ CALL-TGT-BUF-RESERVE
   k 1+ CALL-IMPL-BUF-RESERVE
   k 1+ CALL-LOC-BUF-RESERVE
   off k CALL-OFF-BUF !
   kind k CALL-KIND-BUF !
   target k CALL-TGT-BUF !
   impl k CALL-IMPL-BUF ARENA-CELL!
   loc k CALL-LOC-BUF !
   k 1+ N-CALLS ! ;

: ADDR-SITE+ ( n n n -- )
   {: off:n kind:n value:n :}
   OPEN-CK off OFFSET-CK drop
   N-ADDRS @ {: k:n :}
   k 1+ ADDR-OFF-BUF-RESERVE
   k 1+ ADDR-KIND-BUF-RESERVE
   k 1+ ADDR-VALUE-BUF-RESERVE
   off k ADDR-OFF-BUF !
   kind k ADDR-KIND-BUF !
   value k ADDR-VALUE-BUF !
   k 1+ N-ADDRS ! ;

: SHAPE! ( n n -- ) {: n:n m:n :}
   OPEN-CK n SHAPE-IN !  m SHAPE-OUT ! ;

: SEAL ( -- )
   OPEN-CK construct state sealed ST ! ;

\ Whether machine a lowers a copy word's call and branch steps in its caller, so its images hold such steps.
: CALL-STEPS? ( CTARGET:arch -- bool ) CTARGET-ARCH:AARCH64 CTARGET-ARCH:EQ ;

seal-package

;package
