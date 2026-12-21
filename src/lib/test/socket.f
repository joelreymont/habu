\ socket.f - the directory a test binds its Unix-domain sockets in. A socket's
\ path has to fit sun_path, 104 bytes on macOS and 108 on Linux, and a gate
\ test's TMPDIR may take most of that already, so the directory is the short
\ HB_SOCK_TMP the gate pool gives each child (test/gate-pool.f), else a fresh
\ 0700 directory under /tmp, never TMPDIR, whose length is the caller's. /tmp
\ is sticky, so HTTP's check of the directories above a socket passes too.
\
\ STORAGE CLASS. None: the answer is GETENV's or FS:MKTEMP-DIR-IN's.

require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/os/env-base.f

package TEST-SOCKET

public

\ HB_SOCK_TMP, which the pool removes, or a directory this makes and registers
\ with FS:CLEANUP-TREE+, so a run that dies leaves none; that answer lasts until
\ this task's next FS:MKTEMP-DIR-IN. Call it after any FS:CLEANUP-RESET.
: DIR ( -- str )
   s" HB_SOCK_TMP" GETENV drop dup STR:LEN 0 > if exit then drop
   s" /tmp" SOURCE-ROOT:CANONICAL drop s" hb-sock" FS:MKTEMP-DIR-IN
   dup FS:CLEANUP-TREE+ ;

;package
