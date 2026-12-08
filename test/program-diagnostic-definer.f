\ program-diagnostic-definer.f - does> definers rejected at the head, the clause and a TRUSTED:
\ clause, each in its own multi-error load, for test/program-diagnostics-test.f DEFINER-ONCE.
package PROGRAM-DIAG-DEFINER
public
: START ( -- ) CHECK:MULTI-ERR-BEGIN ;
: FINISH ( -- n ) CHECK:MULTI-ERR-END ;
: FOUND ( str -- n ) get-current search-wl 0<> if 1 else 0 then ;
;package

PROGRAM-DIAG-DEFINER:START
: DEFR ( n -- ) drop drop create 0 , does> ( -- n ) @ ;
: USER ( -- ) 3 DEFR ;
PROGRAM-DIAG-DEFINER:FINISH .
s" DEFR" PROGRAM-DIAG-DEFINER:FOUND .
s" USER" PROGRAM-DIAG-DEFINER:FOUND .

PROGRAM-DIAG-DEFINER:START
: DQ4 ( -- ) create 0 , does> ( -- n ) drop ;
: DQU ( -- ) DQ4 ;
: DQ-NEXT ( -- n ) 7 ;
PROGRAM-DIAG-DEFINER:FINISH .
s" DQ4" PROGRAM-DIAG-DEFINER:FOUND .
s" DQU" PROGRAM-DIAG-DEFINER:FOUND .
s" DQ-NEXT" PROGRAM-DIAG-DEFINER:FOUND .

\ A name rejected in an earlier load is a duplicate in a later one, so this
\ definer is not DEFR.
PROGRAM-DIAG-DEFINER:START
: DEFR2 ( n -- ) drop drop create 0 , does> ( -- n ) @ ;
: DEFG ( n -- ) create , does> ( -- n ) @ ;
5 DEFG FIVE  FIVE .
PROGRAM-DIAG-DEFINER:FINISH .
s" DEFG" PROGRAM-DIAG-DEFINER:FOUND .

PROGRAM-DIAG-DEFINER:START
TRUSTED: TD ( n -- ) create , does> ( -- n ) drop ;
: TDU ( -- ) 5 TD ;
: TD-NEXT ( -- n ) 7 ;
PROGRAM-DIAG-DEFINER:FINISH .
s" TD" PROGRAM-DIAG-DEFINER:FOUND .
s" TDU" PROGRAM-DIAG-DEFINER:FOUND .
s" TD-NEXT" PROGRAM-DIAG-DEFINER:FOUND .
s" ok" type cr
