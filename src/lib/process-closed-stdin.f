\ process-closed-stdin.f - PROCESS:RUN from a process whose fd 0 is closed. The
\ shell's inherited stdin is closed too, so duplicating it fails. A Rust program
\ such as uutils cat would reopen a closed fd 0 on /dev/null and hide the fault.

require src/lib/process.f
require src/lib/span.f
require src/lib/spawn.f

package PROCESS-CLOSED-STDIN
private

32 constant OUT-CAP
create OUT OUT-CAP allot

public

\ Prints `stdin-closed` when the shell failed.
: RUN ( -- )
   0 close
   s" /bin/sh" PROCESS:NEW
   s" -c" PROCESS:ARG
   s" exec 3<&0" PROCESS:ARG
   PROCESS-STDIO:INHERIT OUT OUT-CAP SPAN:MAKE PROCESS-STDIO:PIPE
   PROCESS-STDIO:INHERIT PROCESS:RUN
   PROCESS:STATUS>RC RC>N nip nip
   0<> if s" stdin-closed" type then ;

;package
