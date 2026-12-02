\ The x86-64 targets' architecture flags and name.

: HB-TARGET-ARM64? ( -- bool )
   0 0= 0= ;

: HB-TARGET-X86-64? ( -- bool )
   0 0= ;

: HB-TARGET-WASM? ( -- bool )
   0 0= 0= ;

: HB-TARGET-ARCH$ ( -- str )
   s" x86-64" ;
