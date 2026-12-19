\ A LIBRARY $ORIGIN/ DLL opens from beside the .exe. A windows-x86-64 program:
\ build it with a bundle whose windows-x86-64/ holds the pinned
\ libcurl-x64.dll (docs/bootstrap.md "Bundle directory"), which hb-build
\ places beside the .exe, and run its MAIN by hand from another directory; it
\ runs in no suite. Fails on: libcurl-x64.dll not opened from the .exe's
\ directory, or curl_version not libcurl 8.24.0's. With the DLL removed, a
\ run ends with E-FFI-DLOPEN naming its path beside the .exe.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/ffi-abi.f
require src/lib/string.f
require src/lib/test/assert.f

package FFI-ORIGIN-WIN-TEST
private

LIBRARY $ORIGIN/libcurl-x64.dll
FUNCTION: CURL-VERSION curl_version ( -- ^u8 ) ;FUNCTION

global
: MAIN ( -- )
   T-RESET
   CURL-VERSION dup ZLEN >str {: v:str :}
   v type cr
   s" curl_version answers libcurl 8.24.0's" T-LABEL
   v s" libcurl/8.24.0 " STR:STARTS-WITH? TTRUE
   T-REPORT ;
private

;package
