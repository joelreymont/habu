\ fd-lock.f - order descriptor creation against fork. A forked child that execs
\ keeps every descriptor not yet close-on-exec, so creating and marking one run
\ under FD-LOCK:WITH, which PROC-FORK:RAW's fork also holds. PROCESS:SPAWN
\ (src/lib/spawn.f) takes no lock: its child keeps only the descriptors its map
\ names (close_range on Linux, POSIX_SPAWN_CLOEXEC_DEFAULT on macOS, the handle
\ list every CreateProcessW here names on Windows), and on Linux and macOS it
\ makes no descriptor in this process. The lock does not nest: no body under
\ WITH takes it or forks.
\ STORAGE CLASS. PROCESS-WIDE: one TASK:FACILITY, ready at load, never destroyed.

require src/lib/task.f

package FD-LOCK
TASK:FACILITY LOCK
LOCK TASK:FACILITY-INIT
public
: WITH ( R [ R -- S ] -- S )
   LOCK TASK:GET [: LOCK TASK:RELEASE ;] finally ;
;package
