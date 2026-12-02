\ windows-x86-64 runtime/build-script target flag and the path capacity.

: HB-TARGET-LINUX? ( -- bool )
   0 0= 0= ;

: HB-TARGET-MACOS? ( -- bool )
   0 0= 0= ;

: HB-TARGET-LINUX-X86-64? ( -- bool )
   0 0= 0= ;

: HB-TARGET-LINUX-ARM64? ( -- bool )
   0 0= 0= ;

: HB-TARGET-WASM? ( -- bool )
   0 0= 0= ;

: HB-TARGET-X86-64? ( -- bool )
   0 0= ;

: HB-TARGET-ARM64? ( -- bool )
   0 0= 0= ;

: HB-TARGET-WINDOWS? ( -- bool )
   0 0= ;

: HB-TARGET$ ( -- str )
   s" windows-x86-64" ;

\ MAX_PATH less its NUL, 259 UTF-16 units of at most 3 UTF-8 bytes each
\ (learn.microsoft.com/windows/win32/fileio/maximum-file-path-limitation).
777 constant PATH-CAP
