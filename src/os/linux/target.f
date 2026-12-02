\ linux-aarch64 runtime/build-script target flag, the OS's path
\ capacity and its timer limit.

: HB-TARGET-LINUX? ( -- bool )
   0 0= ;

: HB-TARGET-MACOS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-LINUX-X86-64? ( -- bool )
   0 0= 0= ;

: HB-TARGET-LINUX-ARM64? ( -- bool )
   0 0= ;

: HB-TARGET-WASM? ( -- bool )
   0 0= 0= ;

: HB-TARGET-X86-64? ( -- bool )
   0 0= 0= ;

: HB-TARGET-ARM64? ( -- bool )
   0 0= ;

: HB-TARGET-WINDOWS? ( -- bool )
   0 0= 0= ;

: HB-TARGET$ ( -- str )
   s" linux-aarch64" ;

\ The OS's PATH_MAX (linux/limits.h, 4096) less its NUL.
4095 constant PATH-CAP

\ The longest interval in us setitimer arms as given: a tv_sec of 9223372036
\ or more saturates.
9223372035999999 constant TIMER-MAX-USEC
