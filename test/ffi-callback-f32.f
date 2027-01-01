\ Actual C callers exercise binary32 arguments in floating registers and
\ after both register files spill, mixed with binary64 and integer values.
require src/lib/ffi-callback.f
require src/lib/ffi-abi.f
require src/lib/float32.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/task.f
require src/lib/test/c-library.f
require src/lib/test/assert.f

package FFI-CB-F32-TEST
private
HB-TARGET-WINDOWS? 0= [if]
create SRC-PATH PATH-CAP allot
create LIB-PATH PATH-CAP allot
: BUILD ( -- )
   s" habu-f32-callback" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" callback.c" SRC-PATH FS:JOIN-PATH SRC-PATH swap >str {: src:str :}
   dir s" callback.so" LIB-PATH FS:JOIN-PATH LIB-PATH swap >str {: lib:str :}
   src S\" #include <stdint.h>\ntypedef double (*mix)(long,float,double,long,float,long,double,long,float,long,double,long,float,long,float,long,float,long,float,float,float);\ndouble hb_f32_mix(uintptr_t p) { return ((mix)p)(1,2.25f,3.5,4,-5.25f,6,7.5,8,9.25f,10,11.5,12,13.25f,14,15.25f,16,17.25f,18,19.25f,-0.0f,0x1p-149f); }\n" FS:WRITE-ALL
   src lib C-LIBRARY:BUILD lib FFI:SELECT-LIBRARY ;
BUILD
FUNCTION: CALL-MIX hb_f32_mix ( n -- r ) ;FUNCTION
CALLBACK: MIX ( n f32 r n f32 n r n f32 n r n f32 n f32 n f32 n f32 f32 f32 -- r )
   -99.0 FFALLBACK ;CALLBACK
: MIX-BODY-CHECK ( n r r n r n r n r n r n r n r n r n r r r -- r )
   {: a:n b:r c:r d:n e:r f:n g:r h:n i:r j:n k:r l:n m:r n0:n o:r p:n q:r r0:n s:r t:r u:r :}
   a 1 = b 2.25 f= and c 3.5 f= and d 4 = and e -5.25 f= and f 6 = and g 7.5 f= and h 8 = and
   i 9.25 f= and j 10 = and k 11.5 f= and l 12 = and m 13.25 f= and n0 14 = and o 15.25 f= and
   p 16 = and q 17.25 f= and r0 18 = and s 19.25 f= and t F32:NARROW $80000000 = and u F32:NARROW 1 = and
   if 123.5 else -77.0 then ;
: RUN ( -- )
   ['] MIX-BODY-CHECK MIX-BODY !
   MIX TASK:SELF-CONTEXT FFI-CB:ENTRY {: fn:n :}
   [: fn CALL-MIX 123.5 f= TTRUE MIX FFI-CB:FAULT@ 0 T= ;]
   [: MIX FFI-CB:UNBIND ;] finally T-REPORT ;
RUN
[then]
;package
