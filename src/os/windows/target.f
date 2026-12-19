\ The Windows targets' OS flags and name and the OS's path capacity.

: HB-TARGET-LINUX? ( -- bool )
   0 0= 0= ;

: HB-TARGET-MACOS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-WINDOWS? ( -- bool )
   0 0= ;

: HB-TARGET-OS$ ( -- str )
   s" windows" ;

\ Windows' own limit on a path's whole string, 32766 UTF-16 units without its
\ NUL: behind and including `\\?\` for CreateFileW, and joined to the working
\ directory, before `.` and `..` collapse, for GetFullPathNameW, which refuses
\ a longer one. A unit is at most 3 WTF-8 bytes.
32766 3 * constant PATH-CAP
