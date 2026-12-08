\ link-place-unsafe-bad.f - a stripped program rooted at PL-MAKE, whose own body
\ calls `create`, which a stripped program cannot run: its link exits 70 before
\ it writes. The script arguments are the kernel object the link adopts and the
\ program's path. test/compiler/link-place.f runs it and checks the rejection.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/os/script-argv.f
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


public

: RUN ( -- )
   0 SCRIPT-ARGV$ LINKER:KERNEL
   s" app" RTARGET:HOST-TARGET [: BODY ;] LINKER:WITH ;

;package

LINK-PLACE-UNSAFE:RUN
