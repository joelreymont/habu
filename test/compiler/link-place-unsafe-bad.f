\ link-place-unsafe-bad.f - a stripped program rooted at PL-MAKE, whose own body
\ calls `create`, which a stripped program cannot run: its link exits 70 before
\ it writes. The script arguments are a file of the kernel object's bytes, which
\ the link adopts, and the program's path. test/compiler/link-place.f runs it and
\ checks the rejection.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/os/script-argv.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/vector.f
require src/habu/layout.f
require src/habu/xref.f
require src/compiler/target/model.f
require src/habu/linker.f
require src/habu/link-data.f

package LINK-PLACE-UNSAFE

CAST: ENTRY-XT ( n -- [ -- ] )


: BODY ( -- )
   s" test/compiler/link-place-fixture.f" included
   s" PL-MAKE" XREF-FIND MATCH nullable
      none OF s" link-place-unsafe-bad: a word the test defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF XREF-START ENDOF
   ;MATCH ENTRY-XT
   APP-ENTRY:XT-CELL!
   s" LINK-PLACE-UNSAFE-ARMED" type cr
   1 SCRIPT-ARGV$ LINKER:WRITE
   s" link-place-unsafe: PL-MAKE was not rejected" EXIT-STATUS:FAILURE die ;


\ The kernel object's bytes in the file at the path, to LINKER:KERNEL.
: KERNEL-READ ( str -- )
   {: path:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: path v FS:READ-FILE+ 0= if
         s" link-place-unsafe-bad: no kernel object file" EXIT-STATUS:FAILURE die
      then
      v VEC:BYTES LINKER:KERNEL ;]
   [: v VEC:DELETE ;] finally ;


public

: RUN ( -- )
   0 SCRIPT-ARGV$ KERNEL-READ
   s" app" RTARGET:HOST-TARGET [: BODY ;] LINKER:WITH ;

;package

LINK-PLACE-UNSAFE:RUN
