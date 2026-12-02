\ macos-aarch64 runtime/build-script target flag, the OS's path
\ capacity and its timer limit.

: HB-TARGET-LINUX? ( -- bool )
   0 0= 0= ;

: HB-TARGET-MACOS? ( -- bool )
   0 0= ;

: HB-TARGET-LINUX-X86-64? ( -- bool )
   0 0= 0= ;

: HB-TARGET-LINUX-ARM64? ( -- bool )
   0 0= 0= ;

: HB-TARGET-WASM? ( -- bool )
   0 0= 0= ;

: HB-TARGET-X86-64? ( -- bool )
   0 0= 0= ;

: HB-TARGET-ARM64? ( -- bool )
   0 0= ;

: HB-TARGET-WINDOWS? ( -- bool )
   0 0= 0= ;

: HB-TARGET$ ( -- str )
   s" macos-aarch64" ;

\ The OS's PATH_MAX (sys/syslimits.h, 1024) less its NUL.
1023 constant PATH-CAP

\ The longest interval in us setitimer arms: it rejects a tv_sec past
\ 100000000 with EINVAL.
100000000999999 constant TIMER-MAX-USEC
