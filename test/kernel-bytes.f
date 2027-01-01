\ kernel-bytes.f - the tree's kernel object for this host, which a test build that
\ loads no kernel part gives to LINKER:KERNEL. Each is the one a build of
\ tools/hb-build-core.f laid, taken as that build asks where to write its image:
\ TAKE throws there, so none is written. The build has forgotten the part's names
\ by then, so LAID$ (src/habu/kernel-format.f) is found by its record.
require src/core/exit-status.f
require src/core/bytes.f
require src/lib/string.f
require src/lib/memory.f
require src/habu/xref.f
require src/compiler/target/model.f
require tools/hb-build-core.f

package KERNEL-BYTES

300 constant E-KERNEL-TAKEN
CAST: >LAID ( n -- [ -- str ] )
TYPED-VARIABLE TAKEN str

\ The newest record named LAID$, a build's while it is open.
: LAID-START ( -- n )
   0 ndict@ 1- ?do
      i XREF-REC XREF-NAME$ s" LAID$" STR:= if i XREF-REC XREF-START unloop exit then
   -1 +loop
   s" kernel-bytes: the build laid no kernel" EXIT-STATUS:FAILURE die ;

\ The object's bytes, copied, stay until the process ends.
: TAKE ( -- str )
   LAID-START >LAID execute {: s:str :}
   s STR:LEN MEM-ALLOC-BYTES {: b:^ u:n :}
   s STR:DATA b u BYTE-COPY  b u >str TAKEN !
   E-KERNEL-TAKEN throw ;

: TAKEN$ ( n -- str ) {: code:n :}
   code E-KERNEL-TAKEN <> if code throw then
   TAKEN @ ;

: SOURCE$ ( -- str ) s" test/fixtures/file-objects/bare-main.f" ;

public

: PROGRAM$ ( -- str )
   [: SOURCE$ ['] TAKE RTARGET:HOST-TARGET HB-BUILD-CORE:APP ;] catch TAKEN$ ;
: ENGINE$ ( -- str )
   [: SOURCE$ ['] TAKE RTARGET:HOST-TARGET HB-BUILD-CORE:REPL ;] catch TAKEN$ ;

;package
