\ Native iOS device target, distinct from macOS even though both use Darwin.

: HB-TARGET-LINUX? ( -- bool )
   0 0= 0= ;

: HB-TARGET-MACOS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-WINDOWS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-IOS? ( -- bool )
   0 0= ;

: HB-TARGET-OS$ ( -- str )
   s" ios" ;

\ Darwin's PATH_MAX less its NUL.
1023 constant PATH-CAP

\ Darwin's setitimer bound.
100000000999999 constant TIMER-MAX-USEC
