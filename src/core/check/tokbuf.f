\ check/tokbuf.f - TOKBUF owns the checker's token buffers. A token read from
\ a buffer that grew under it would name other bytes, so a grow keeps the old
\ mapping.

package CHECK
private
package TOKBUF

EXPORT POINTER-STORAGE:PERSISTED-TABLE-BASE

$1000 constant TOKBUF-INIT-CAP
$10000 constant TOKBUF-GRAIN
create FAILTK-BOOT TOKBUF-INIT-CAP allot
create TKF-BOOT TOKBUF-INIT-CAP allot
create NMB-BOOT TOKBUF-INIT-CAP allot
\ CHECK-RESET ensures the family for the whole scan text, and a decoded payload
\ is never longer than its raw slice of that text, so it needs no ceiling.
create SDEC-BOOT TOKBUF-INIT-CAP allot
PERSISTED-TABLE-BASE FAILTK-P   PERSISTED-TABLE-BASE TKF-P   PERSISTED-TABLE-BASE NMB-P   PERSISTED-TABLE-BASE SDEC-P   variable TOKBUF-CAP-U
public
variable FAILTU
private
FAILTK-BOOT FAILTK-P !   TKF-BOOT TKF-P !   NMB-BOOT NMB-P !   SDEC-BOOT SDEC-P !
TOKBUF-INIT-CAP TOKBUF-CAP-U !
: FAILTK-FIELD FAILTK-P 0 ptr-field ;
: TKF-FIELD TKF-P 0 ptr-field ;
: NMB-FIELD NMB-P 0 ptr-field ;
: SDEC-FIELD SDEC-P 0 ptr-field ;
public
: FAILTK FAILTK-FIELD @ ;
: TKF TKF-FIELD @ ;
: NMB NMB-FIELD @ ;
: SDEC SDEC-FIELD @ ;
: FAILTK! FAILTK-FIELD ! ;
: TKF! TKF-FIELD ! ;
: NMB! NMB-FIELD ! ;
: SDEC! SDEC-FIELD ! ;
\ the engine folds A-Z in keyword and dict matching — fold every token the same
\ way (into a scratch copy: the source text may live in the read-only image).
variable TKFU
private
: TOKBUF-ROUND-CAP {: need :}
   need 1 - TOKBUF-GRAIN / 1 + TOKBUF-GRAIN * ;
: TOKBUF-ALLOC ( n -- ^u8 ) {: bytes:n :}
   bytes map-anon 0 <> IF drop bytes s" the checker's token buffer" REJECTION:MAP-PASS THEN ;

public
: CCOPY ( ^u8 ^u8 n -- ) {: a:^ d:^ u:n :}
   0 BEGIN dup u < WHILE
      dup a + c@
      over d + c!
      1 +
   REPEAT drop ;
private

: TOKBUF-CARRY ( ^u8 n -- ^u8 )
   {: old:^ cap:n :}
   cap TOKBUF-ALLOC {: new:^ :}
   old new TOKBUF-CAP-U @ CCOPY  new ;

\ A grown buffer starts with the old one's bytes, and the old mapping stays:
\ a caller may hold a pointer into it across a TOKBUF-ENSURE. A grow at least
\ doubles the capacity, so the old mappings kept total less than the current one.
: TOKBUF-GROW {: need :}
   need TOKBUF-CAP-U @ 2 * max TOKBUF-ROUND-CAP {: cap :}
   FAILTK cap TOKBUF-CARRY FAILTK!
   TKF cap TOKBUF-CARRY TKF!
   NMB cap TOKBUF-CARRY NMB!
   SDEC cap TOKBUF-CARRY SDEC!
   cap TOKBUF-CAP-U ! ;
public
: TOKBUF-ENSURE {: need :}
   need TOKBUF-CAP-U @ <= IF exit THEN
   need TOKBUF-GROW ;
private

;package
;package
