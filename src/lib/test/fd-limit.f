\ fd-limit.f - a test's descriptor limit, package FD-LIMIT. SOFT and SOFT!
\ read and set the soft descriptor limit, keeping the hard one. Windows has no
\ descriptor limit and they do not exist there, so a test that starves
\ descriptors is rejected when built for Windows.
\
\ STORAGE CLASS. CALLER-OWNED: no storage; the limit is the process's.

HB-TARGET-MACOS? HB-TARGET-LINUX? or [if]
require src/lib/os-limit.f
[then]

package FD-LIMIT

HB-TARGET-MACOS? HB-TARGET-LINUX? or [if]
public

: SOFT ( -- n )  OS-LIMIT:OPEN-FILES OS-LIMIT:GET drop ;
: SOFT! ( n -- ) {: soft:n :}
   OS-LIMIT:OPEN-FILES OS-LIMIT:GET nip {: hard:n :}
   soft hard OS-LIMIT:OPEN-FILES OS-LIMIT:SET ;
[then]

;package
