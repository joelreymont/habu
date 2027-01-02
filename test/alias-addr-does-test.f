\ alias-addr-does-test.f - an EXPORT alias of a created word folds its address,
\ and the does> patch that follows clears that stamp on the alias, so a later
\ mention runs the clause. A variable alias folds the same way.

require src/lib/test/assert.f

package ALIAS-ADDR-DOES-TEST

variable SEEN
variable FOLDED

private

\ CELL is created private, exported public while it still pushes its address,
\ read through that alias, then patched. The patch has to clear the alias stamp:
\ a stale address stamp folds the cell again in POST.
: MAKE ( -- )
   create 7 ,
   s" public export CELL private" evaluate-closed
   s" CELL @ SEEN !" evaluate-closed
   s" : PRE ( -- n ) CELL @ ;" evaluate-closed
   does> ( -- n ) drop 42 ;

MAKE CELL

public

: POST ( -- n ) CELL ;

\ A private variable, exported, read through the alias.
private
variable SLOT
public
EXPORT SLOT

: READ-SLOT ( -- n ) SLOT @ ;

: RUN ( -- )
   T-RESET
   s" the alias reads the created cell before the patch" T-LABEL
   SEEN @ 7 T=
   s" a caller compiled before the patch still reads the cell" T-LABEL
   PRE 7 T=
   s" a caller compiled after the patch runs the does> clause" T-LABEL
   POST 42 T=
   9 SLOT !
   s" an exported variable alias reads the stored cell" T-LABEL
   READ-SLOT 9 T=
   T-REPORT ;

;package

ALIAS-ADDR-DOES-TEST:RUN
