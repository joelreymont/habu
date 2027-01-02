\ fd-lock.f - creating a descriptor and marking it close-on-exec run under
\ FD-LOCK:WITH, so they are one step to any other task that takes it. No start
\ of a program takes it: PROCESS:SPAWN's child (src/lib/spawn.f) keeps only the
\ descriptors its map names (close_range on Linux, POSIX_SPAWN_CLOEXEC_DEFAULT
\ on macOS, the handle list every CreateProcessW here names on Windows), and on
\ Linux and macOS a spawn makes no descriptor in this process. The lock does
\ not nest: no body under WITH takes it.
\ STORAGE CLASS. PROCESS-WIDE: one TASK:FACILITY, ready at load, never destroyed.

require src/lib/task.f

package FD-LOCK
TASK:FACILITY LOCK
LOCK TASK:FACILITY-INIT
public
: WITH ( R [ R -- S ] -- S )
   LOCK TASK:GET [: LOCK TASK:RELEASE ;] finally ;
;package
