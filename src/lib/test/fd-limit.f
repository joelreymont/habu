\ fd-limit.f - a test's descriptor limit, package FD-LIMIT. RAISE lifts the
\ soft descriptor limit to what a test holds open; SOFT and SOFT! read and set
\ it, keeping the hard one.
\
\ STORAGE CLASS. CALLER-OWNED: no storage; the limit is the process's.

require src/lib/os-limit.f
require src/lib/test/assert.f

package FD-LIMIT

private

\ Linux's RLIM_INFINITY reads as -1 and is left as it is.
: LIFT ( n -- ) {: want:n :}
   OS-LIMIT:OPEN-FILES OS-LIMIT:GET {: soft:n hard:n :}
   soft 0< soft want >= or if exit then
   want hard OS-LIMIT:OPEN-FILES OS-LIMIT:SET ;

public

\ launchd gives a macOS login shell a soft limit of 256, under what a test
\ holds open.
: RAISE ( n -- ) {: want:n :}
   [: want LIFT ;] catch 0 T= ;

: SOFT ( -- n )  OS-LIMIT:OPEN-FILES OS-LIMIT:GET drop ;
: SOFT! ( n -- ) {: soft:n :}
   OS-LIMIT:OPEN-FILES OS-LIMIT:GET nip {: hard:n :}
   soft hard OS-LIMIT:OPEN-FILES OS-LIMIT:SET ;

;package
