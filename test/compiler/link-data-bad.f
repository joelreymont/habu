\ link-data-bad.f - a program whose link LINKER:WRITE rejects, one per
\ process, chosen by the first script argument: `data`, a cell declared as a
\ DATA pointer that holds an address outside the build's space, read by the
\ entry, since a stripped link checks only the data its entry reaches; `eval`,
\ an entry that calls `evaluate-closed`.
\ The second argument is a file of the kernel object's bytes, which the link
\ adopts, the third the path it would write.
\ test/compiler/link-data.f runs each and checks it.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/os/script-argv.f
require src/lib/fs.f
require src/lib/memory.f
require src/habu/layout.f
require src/habu/xref.f
require src/compiler/target/model.f
require src/habu/linker.f
require src/habu/link-data.f

package LINK-DATA-BAD

CAST: ENTRY-XT ( n -- [ -- ] )

: WORD-XT ( str -- [ -- ] )
   XREF-FIND MATCH nullable
      none OF s" link-data-bad: a word the test defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF XREF-START ENDOF
   ;MATCH ENTRY-XT ;

: WRITE ( -- )
   s" LINK-DATA-BAD-ARMED" type cr
   2 SCRIPT-ARGV$ LINKER:WRITE ;


\ The build's kernel object: the file's bytes, which stay until the process ends.
: KERNEL-READ ( -- )
   1 SCRIPT-ARGV$ {: path:str :}
   path FS:FILE-SIZE MEM-ALLOC-BYTES {: b:^ u:n :}
   b  path b u FS:READ-ALL  >str LINKER:KERNEL ;


: DATA-BODY ( -- )
   KERNEL-READ
   s" src/core/pointer-storage.f" included
   s" package LD-BAD private CAST: AT ( n -- ^n ) public PERSISTED-PTR-VARIABLE SLOT  1 AT SLOT ! ;package" evaluate-closed
   s" : LD-BAD-READ ( -- ) LD-BAD:SLOT @ drop ;" evaluate-closed
   s" LD-BAD-READ" WORD-XT  APP-ENTRY:XT-CELL!  WRITE
   s" link-data-bad: the DATA pointer was not rejected" EXIT-STATUS:FAILURE die ;


: EVAL-BODY ( -- )
   KERNEL-READ
   s\" : LD-EV ( -- ) s\" \" evaluate-closed ;" evaluate-closed
   s" LD-EV" WORD-XT  APP-ENTRY:XT-CELL!  WRITE
   s" link-data-bad: the evaluate-closed call was not rejected" EXIT-STATUS:FAILURE die ;


public

: RUN ( -- )
   0 SCRIPT-ARGV$ {: at:str :}
   at s" data" STR:= if s" app" RTARGET:HOST-TARGET [: DATA-BODY ;] LINKER:WITH exit then
   at s" eval" STR:= if s" app" RTARGET:HOST-TARGET [: EVAL-BODY ;] LINKER:WITH exit then
   s" link-data-bad: the case is data or eval" EXIT-STATUS:FAILURE die ;

;package

LINK-DATA-BAD:RUN
