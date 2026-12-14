package PORTABLE-DISPATCH-FIXTURE
private
CAST: AS-MUL ( xt -- [ n n -- n ] )

: RISE ( n -- n ) 7 + ;
: TWOFOLD ( n -- n ) ['] RISE execute 2 ['] * AS-MUL execute ;
undefine RISE
: RISE ( n -- n ) 100 + ;
: TWOFOLD-NEXT ( n -- n ) ['] RISE execute 2 ['] * AS-MUL execute ;

public
: RUN ( -- ) 8 ['] TWOFOLD execute . 8 ['] TWOFOLD-NEXT execute . ;
;package
: MAIN ( -- ) PORTABLE-DISPATCH-FIXTURE:RUN ;
