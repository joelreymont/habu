\ A counted native checker rejection ends its pending definition without
\ publishing it, and the surrounding source keeps its earlier definitions.
require src/habu/layout.f
require src/habu/xref.f

: SHADOW-RECOVERY ( n -- n ) 1+ ;
: TOP-RECOVERY ( n -- n ) 1+ ;
: EXPORT-RECOVERY ( n -- n ) 1+ ;

package NATIVE-MULTI-RECOVERY
public

: BEFORE ( -- n ) 17 ;
: START ( -- ) CHECK:MULTI-ERR-BEGIN ;
: FINISH ( -- n ) CHECK:MULTI-ERR-END ;
: CHECK-RECOVERY ( -- )
   FINISH 1 <> if s" native multi-error count" 1 die then
   s" BAD" get-current search-wl 0<> if s" native rejected definition published" 1 die then
   s" FOLLOW" get-current search-wl 0<> if s" native recovery dependent published" 1 die then
   s" FOLLOW-2" get-current search-wl 0<> if s" native recovery chain published" 1 die then
   s" QUALIFIED" get-current search-wl 0<> if s" native qualified recovery published" 1 die then ;

START
: BAD ( n -- n ) drop ;
: FOLLOW ( n -- n ) BAD ;
: FOLLOW-2 ( n -- n ) FOLLOW ;
: QUALIFIED ( n -- n ) NATIVE-MULTI-RECOVERY:BAD ;
CHECK-RECOVERY

: CHECK-STALE ( -- )
   FINISH 1 <> if s" native stale recovery record" 1 die then
   s" STALE" get-current search-wl 0<> if s" native stale recovery published" 1 die then ;

START
: STALE ( n -- n ) BAD ;
CHECK-STALE

: AFTER ( -- n ) 25 ;
: CHECK-AFTER ( -- )
   BEFORE AFTER + 42 <> if s" native multi-error continuation" 1 die then ;
CHECK-AFTER

: CHECK-SHADOW ( -- )
   FINISH 1 <> if s" native shadow recovery count" 1 die then
   s" SHADOW-RECOVERY" get-current search-wl 0<> if s" native shadow rejection published" 1 die then
   s" SHADOW-FOLLOW" get-current search-wl 0<> if s" native shadow dependent published" 1 die then ;

START
: SHADOW-RECOVERY ( n -- n ) drop ;
: SHADOW-GOOD ( -- n ) 17 ;
: SHADOW-FOLLOW ( n -- n ) SHADOW-RECOVERY ;
CHECK-SHADOW

\ A trusted body is not judged, but its walk binds a recovery record all the same,
\ so it is withheld as a checked body is and the load reads on.
: CHECK-TRUSTED ( -- )
   FINISH 1 <> if s" native trusted recovery count" 1 die then
   s" TRUSTED-FOLLOW" get-current search-wl 0<> if s" native trusted dependent published" 1 die then ;

START
: TRUSTED-BAD ( n -- n ) drop ;
TRUSTED: TRUSTED-FOLLOW ( n -- n ) TRUSTED-BAD ;
CHECK-TRUSTED

\ A definer whose head binds a recovery record is withheld, though its clause binds
\ none, and so is a word that calls it, with no second report.
: CHECK-DEFINER ( -- )
   FINISH 1 <> if s" native definer recovery count" 1 die then
   s" DEFINER-FOLLOW" get-current search-wl 0<> if s" native definer dependent published" 1 die then
   s" DEFINER-USE" get-current search-wl 0<> if s" native definer recovery chain published" 1 die then ;

START
: DEFINER-BAD ( n -- n ) drop ;
: DEFINER-FOLLOW ( n -- ) DEFINER-BAD drop create 0 , does> ( -- n ) @ ;
: DEFINER-USE ( -- ) 3 DEFINER-FOLLOW ;
CHECK-DEFINER

\ A definer whose does> clause alone binds a recovery record stays as a recovery
\ record, so a word that calls it is withheld with no second report.
: CHECK-CLAUSE-DEFINER ( -- )
   FINISH 1 <> if s" native clause definer recovery count" 1 die then
   s" CLAUSE-DEFINER" get-current search-wl 0<> if s" native clause definer published" 1 die then
   s" CLAUSE-USE" get-current search-wl 0<> if s" native clause definer caller published" 1 die then ;

START
: CLAUSE-BAD ( n -- n ) drop ;
: CLAUSE-DEFINER ( n -- ) create , does> ( -- n ) @ CLAUSE-BAD ;
: CLAUSE-USE ( -- ) 3 CLAUSE-DEFINER ;
CHECK-CLAUSE-DEFINER

\ A TRUSTED: definer whose head binds a recovery record keeps its declared record
\ as a recovery record, so a word that calls it is withheld with no second report.
: CHECK-TRUSTED-DEFINER ( -- )
   FINISH 1 <> if s" native trusted definer recovery count" 1 die then
   s" TRUSTED-DEFINER" get-current search-wl 0<> if s" native trusted definer published" 1 die then
   s" TRUSTED-DEFINER-USE" get-current search-wl 0<> if s" native trusted definer caller published" 1 die then ;

START
: TRUSTED-DEFINER-BAD ( n -- n ) drop ;
TRUSTED: TRUSTED-DEFINER ( n -- ) TRUSTED-DEFINER-BAD drop create 0 , does> ( -- n ) @ ;
: TRUSTED-DEFINER-USE ( -- ) 3 TRUSTED-DEFINER ;
CHECK-TRUSTED-DEFINER

\ The withheld definer's does> frame ends with it, so a later definition's `;`
\ still stores its facts text.
: CHECK-DEFINER-FACTS ( -- )
   LATEST MATCH nullable
      none OF s" native definer recovery left no record" 1 die ENDOF
      some OF ENDOF
   ;MATCH CK-REC-FACTS-SLOT XREF-CELL@ 0= if s" native definer recovery left its does> frame open" 1 die then ;
: DEFINER-AFTER ( -- n ) 5 ;
CHECK-DEFINER-FACTS

\ A top-level step runs at once, so it is typed against the global word the
\ engine runs, not the rejected definition's recovery record: `c@` on its cell is
\ rejected rather than admitted and run. The count holds the rejected definition
\ and the step's rejection, one record each.
: CHECK-TOP ( -- )
   [: s" 41 TOP-RECOVERY c@ drop" evaluate-closed ;] catch
   70 <> if s" native top step bound a recovery record" 1 die then
   FINISH 2 <> if s" native top recovery count" 1 die then
   s" TOP-RECOVERY" get-current search-wl 0<> if s" native top rejection published" 1 die then ;

START
: TOP-RECOVERY ( n -- ^u8 ) drop ;
CHECK-TOP

\ EXPORT runs at once too, so it publishes the global it finds under the
\ rejected private definition's name with that global's effect, and a top-level
\ step using the alias as the rejected record's type is rejected, and counted as
\ CHECK-TOP's is. The check runs in the private section, where the rejection
\ would have been published.
: CHECK-EXPORT ( -- )
   [: s" 41 EXPORT-RECOVERY c@ drop" evaluate-closed ;] catch
   70 <> if s" native export bound a recovery record" 1 die then
   FINISH 2 <> if s" native export recovery count" 1 die then
   s" EXPORT-RECOVERY" get-current search-wl 0<> if s" native export rejection published" 1 die then ;

START
private
: EXPORT-RECOVERY ( n -- ^u8 ) drop ;
public
EXPORT EXPORT-RECOVERY
private
CHECK-EXPORT
public

: CHECK-CAST ( -- )
   REJECTION:CAPTURE
   [: s" cast: CAST-WIDE ( n -- ^u8 n )" evaluate-closed ;] catch
   REJECTION:BUFFER-OFF
   70 <> if s" native cast rejection status" 1 die then
   REJECTION:BUFFER$ s" error[E-CAST-ARITY]" STR:CONTAINS? 0= if s" native cast rejection code" 1 die then
   FINISH 1 <> if s" native cast rejection count" 1 die then
   s" CAST-WIDE" get-current search-wl 0<> if s" native rejected cast published" 1 die then ;

START
CHECK-CAST

\ A rejected body proves nothing about the quotation it takes, so its row keeps
\ the declared block, and a caller may pass it a quotation that reads a local.
: CHECK-QUOT-LOCAL ( -- )
   FINISH 1 <> if s" native rejected body kept its quotation" 1 die then ;

START
: QUOT-BAD ( [ -- ] -- ) execute 1 ;
: QUOT-LOCAL ( -- ) 5 {: x:n :} [: x drop ;] QUOT-BAD ;
CHECK-QUOT-LOCAL

;package

: GLOBAL-START ( -- ) CHECK:MULTI-ERR-BEGIN ;
: GLOBAL-FINISH ( -- n ) CHECK:MULTI-ERR-END ;
GLOBAL-START
: GLOBAL-RECOVERY ( n -- n ) drop ;
: GLOBAL-GOOD ( -- n ) 17 ;

package NATIVE-RECOVERY-QUAL
public
: QUAL-FOLLOW ( n -- n ) NATIVE-RECOVERY-QUAL:GLOBAL-RECOVERY ;
: CHECK-QUAL ( -- )
   GLOBAL-FINISH 1 <> if s" native qualified global recovery count" 1 die then
   s" QUAL-FOLLOW" get-current search-wl 0<> if s" native qualified global dependent published" 1 die then ;
CHECK-QUAL
;package

GLOBAL-START
: GLOBAL-RECOVERY-CLOSED ( n -- n ) drop ;
: GLOBAL-GOOD-CLOSED ( -- n ) 18 ;
package NATIVE-RECOVERY-OTHER
public
: CLOSED-FOLLOW ( n -- n ) NATIVE-RECOVERY-QUAL:GLOBAL-RECOVERY-CLOSED ;
: CHECK-CLOSED ( -- )
   GLOBAL-FINISH 2 <> if s" native closed qualified recovery count" 1 die then
   s" CLOSED-FOLLOW" get-current search-wl 0<> if s" native closed qualified dependent published" 1 die then ;
CHECK-CLOSED
;package

\ A rejected public definition must not hide a live private word of the same
\ name while the recovery run continues, or after its recovery records expire.
package NATIVE-RECOVERY-PENDING
private
: ACTUAL ( n -- n ) 1+ ;
public
: START ( -- ) CHECK:MULTI-ERR-BEGIN ;
: FINISH ( -- n ) CHECK:MULTI-ERR-END ;
: CHECK-COUNT ( -- )
   FINISH 2 <> if s" native pending fallback count" 1 die then ;
START
: OTHER-BAD ( n -- n ) drop ;
: ACTUAL ( n -- n ) drop ;
: USE-ACTUAL ( n -- n ) ACTUAL ;
CHECK-COUNT
: CHECK-ACTUAL ( -- )
   41 USE-ACTUAL 42 <> if s" native pending private fallback" 1 die then ;
CHECK-ACTUAL
;package

package NATIVE-RECOVERY-EXPIRED
private
: ACTUAL ( n -- n ) 1+ ;
public
: START ( -- ) CHECK:MULTI-ERR-BEGIN ;
: FINISH ( -- n ) CHECK:MULTI-ERR-END ;
: CHECK-COUNT ( -- )
   FINISH 1 <> if s" native expired fallback count" 1 die then ;
START
: ACTUAL ( n -- n ) drop ;
CHECK-COUNT
: USE-EXPIRED ( n -- n ) ACTUAL ;
: CHECK-EXPIRED ( -- )
   41 USE-EXPIRED 42 <> if s" native expired private fallback" 1 die then ;
CHECK-EXPIRED
;package

s" ok" type cr
