\ The Linux targets' OS flags and name, the OS's path capacity and its timer
\ limit.

: HB-TARGET-LINUX? ( -- bool )
   0 0= ;

: HB-TARGET-MACOS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-WINDOWS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-IOS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-OS$ ( -- str )
   s" linux" ;

\ The OS's PATH_MAX (linux/limits.h, 4096) less its NUL.
4095 constant PATH-CAP

\ The longest interval in us timer_settime arms as given: a tv_sec of 9223372036
\ or more saturates.
9223372035999999 constant TIMER-MAX-USEC
