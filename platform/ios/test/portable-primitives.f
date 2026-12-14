package PORTABLE-PRIMITIVE-TEST
private

CAST: AS-MUL ( xt -- [ n n -- n ] )
CAST: AS-DROP ( xt -- [ n -- ] )

public
: RUN ( -- )
   6 7 ['] * AS-MUL execute .
   1 ['] drop AS-DROP execute
   depth . ;
;package

: MAIN ( -- ) PORTABLE-PRIMITIVE-TEST:RUN ;
