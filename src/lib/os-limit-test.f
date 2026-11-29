\ os-limit-test.f - the process limits read and set through the host.
\ Run: bin/hb --load src/lib/os-limit-test.f
\ Failure modes: a resource number the host does not have, so GET is
\ rejected; a struct rlimit read or written in the wrong order or width, so
\ SET of what GET answered, or of a soft limit below the hard one, is
\ rejected or reads back changed; a rejected SET that does not throw E-SET
\ or leaves another errno than EINVAL in FS:ERRNO.

require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/os-limit.f

package OS-LIMIT-TEST
using OS-LIMIT

\ SET of what GET answered is admitted unprivileged and reads back the same.
: ROUND-TRIP ( resource -- ) {: r:resource :}
   r GET {: soft:n hard:n :}
   [: soft hard r SET ;] catch 0 T=
   r GET hard T= soft T= ;

: LOWER-SOFT ( -- )
   FILE-SIZE GET {: soft:n hard:n :}
   [: hard 1 rshift hard FILE-SIZE SET ;] catch 0 T=
   FILE-SIZE GET hard T= hard 1 rshift T=
   [: soft hard FILE-SIZE SET ;] catch 0 T= ;

: ALL ( [ resource -- ] -- ) {: case :}
   ADDRESS-SPACE case execute
   OPEN-FILES case execute
   FILE-SIZE case execute ;

: SOFT-ABOVE-HARD ( -- )
   [: 1 0 FILE-SIZE SET ;] E-SET TTHROWSQ
   FS:ERRNO 22 T= ;                     \ EINVAL on Linux and macOS

: RUN ( -- )
   T-RESET
   s" SET of the values GET answered round-trips" T-LABEL
   [: ROUND-TRIP ;] ALL
   s" SET of a soft limit below the hard one reads back as set" T-LABEL
   LOWER-SOFT
   s" SET with the soft limit above the hard one throws E-SET, EINVAL" T-LABEL
   SOFT-ABOVE-HARD
   T-REPORT ;

RUN
;using
;package
