\ windows-x86-64 runtime/build-script target flag, the OS's path
\ capacity and its timer limit.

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

: HB-TARGET$ ( -- str )
   s" windows-x86-64" ;

\ The OS's MAX_PATH, 260 UTF-16 code units with its NUL ("Maximum Path Length
\ Limitation", learn.microsoft.com/windows/win32/fileio/maximum-file-path-limitation),
\ as UTF-8 bytes: 259 units of at most 3 each.
777 constant PATH-CAP

\ The longest interval in us a waitable timer arms as given: SetWaitableTimer's
\ due time is a signed 64-bit count of 100 ns, negative for an interval
\ (learn.microsoft.com/windows/win32/api/synchapi/nf-synchapi-setwaitabletimer),
\ so 2^63 / 10 rounded down.
922337203685477580 constant TIMER-MAX-USEC
