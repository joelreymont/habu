package PORTABLE-DISPATCH-FIXTURE
private
CAST: AS-MUL ( xt -- [ n n -- n ] )

: RISE ( n -- n ) 7 + ;
: TWOFOLD ( n -- n ) ['] RISE execute 2 ['] * AS-MUL execute ;
undefine RISE
: RISE ( n -- n ) 100 + ;
: TWOFOLD-NEXT ( n -- n ) ['] RISE execute 2 ['] * AS-MUL execute ;

: BRANCHED ( n -- n ) dup 0 > if 9 + else 9 - then ;

public
: RUN ( -- ) 8 ['] TWOFOLD execute . 8 ['] TWOFOLD-NEXT execute .
   3 ['] BRANCHED execute . -7 ['] BRANCHED execute . ;
;package
: MAIN ( -- ) PORTABLE-DISPATCH-FIXTURE:RUN ;
