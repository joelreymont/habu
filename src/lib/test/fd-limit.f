\ fd-limit.f - a test's descriptor limit, package FD-LIMIT. RAISE lifts the
\ soft descriptor limit to what a test holds open; RAISE-ALL lifts it as far
\ as the host lets this process set it; SOFT and SOFT! read and set it,
\ keeping the hard one. Windows has no descriptor limit: there RAISE and
\ RAISE-ALL do nothing, and SOFT and SOFT! do not exist, so a test that
\ starves descriptors is rejected when built for Windows.
\
\ STORAGE CLASS. CALLER-OWNED: no storage; the limit is the process's.

HB-TARGET-MACOS? HB-TARGET-LINUX? or [if]
require src/lib/os-limit.f
[then]
require src/lib/test/assert.f

package FD-LIMIT

HB-TARGET-MACOS? HB-TARGET-LINUX? or [if]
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

: RAISE-ALL ( -- )
   [: OS-LIMIT:OPEN-FILES OS-LIMIT:CEILING LIFT ;] catch 0 T= ;
[then]

HB-TARGET-WINDOWS? [if]
public
: RAISE ( n -- ) drop ;
: RAISE-ALL ( -- ) ;
[then]

;package
