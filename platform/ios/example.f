\ A checked Habu program, compiled before the app is signed.
: FACT ( n -- n )
   1 swap 1+ 1 do i * loop ;

: MAIN ( -- )
   s" Habu checked and compiled this program." type cr
   s" 6 factorial = " type 6 FACT .
   s" 64-bit cells: " type 1 40 lshift . ;
