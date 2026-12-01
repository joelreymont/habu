\ A caught failed load takes back the types the files it required declared.
require src/lib/test/assert.f

package LOAD-ROLLBACK-TYPES
: FAIL ( -- )
   s" require test/fixtures/load-rollback-types/bad.f" evaluate-closed ;
: REDECLARE ( -- )
   s" require test/fixtures/load-rollback-types/good.f" evaluate-closed ;

public
\ Runs with no package open: a package the fixtures open inside this one would
\ be its part.
: RUN ( -- )
   T-RESET
   s" a failed load's types are declared again by the next load" T-LABEL
   [: FAIL ;] catch 12345 T=
   [: REDECLARE ;] catch 0 T=
   T-REPORT ;
;package
LOAD-ROLLBACK-TYPES:RUN
