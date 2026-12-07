\ capture-tree-subject.f - writes its line, spawns `yes` on its stdout with the
\ write end of the FIFO CAPTURE_TREE_FIFO names, and exits without waiting.

require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/test/fifo.f

package CAPTURE-TREE-SUBJECT

public

: MAIN ( -- )
   s" CAPTURE_TREE_FIFO" TEST-FIFO:WRITER {: w:fd :}
   s" before-exit" type cr
   PROC-ARGV-ENV-RESET PROC-ENV-INHERIT-MISSING
   s" /usr/bin/yes" -1 >FD -1 >FD -1 >FD w
   TEST-FIFO:SPAWN drop ;

;package

CAPTURE-TREE-SUBJECT:MAIN
