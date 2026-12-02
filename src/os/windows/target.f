\ The Windows targets' OS flags and name and the OS's path capacity.

: HB-TARGET-LINUX? ( -- bool )
   0 0= 0= ;

: HB-TARGET-MACOS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-WINDOWS? ( -- bool )
   0 0= ;

: HB-TARGET-OS$ ( -- str )
   s" windows" ;

\ MAX_PATH less its NUL, 259 UTF-16 units of at most 3 UTF-8 bytes each
\ (learn.microsoft.com/windows/win32/fileio/maximum-file-path-limitation).
777 constant PATH-CAP
