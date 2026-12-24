\ Wasm's OS flags and name, empty since a module runs on no OS, and the path
\ capacity.

: HB-TARGET-LINUX? ( -- bool )
   0 0= 0= ;

: HB-TARGET-MACOS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-WINDOWS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-IOS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-OS$ ( -- str )
   s" " ;

\ Wasm has no OS path limit: it takes Linux's, PATH_MAX less its NUL.
4095 constant PATH-CAP
