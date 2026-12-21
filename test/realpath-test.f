\ The OS bridge copies only a complete canonical C string into caller storage,
\ and a failed OS-FILE:REALPATH answers its own errno through OS-FILE:ERRNO,
\ not one an earlier failure left there.
require src/lib/test/assert.f
require src/lib/os-file.f
require src/lib/fs.f
require src/lib/fs-mutate.f

package REALPATH-TEST

PATH-CAP 2 + constant CAP
create OUT CAP allot
create EXPECT CAP allot
create ABSENT PATH-CAP allot
variable EXPECT-N
variable ABSENT-N


: CLEAR ( -- )
   CAP 0 ?do $5A OUT i + c! loop ;


: UNTOUCHED ( -- )
   CAP 0 ?do OUT i + c@ $5A T= loop ;


: CWD ( n -- n )
   s" ." FS:>PATHZ OUT 1+ rot >span realpath ;


: CAPACITY ( -- )
   CLEAR
   PATH-CAP CWD dup 0 > TTRUE EXPECT-N !
   OUT 1+ EXPECT EXPECT-N @ 1+ BYTE-COPY
   OUT c@ $5A T=
   OUT EXPECT-N @ 1+ + c@ 0 T=
   OUT EXPECT-N @ 2 + + c@ $5A T=
   CLEAR
   EXPECT-N @ 1+ CWD EXPECT-N @ T=
   OUT 1+ EXPECT-N @ >str EXPECT EXPECT-N @ >str T$=
   OUT c@ $5A T=
   OUT EXPECT-N @ 2 + + c@ $5A T=
   CLEAR
   EXPECT-N @ CWD -2 T=
   UNTOUCHED
   0 CWD -2 T=
   -1 CWD -2 T=
   UNTOUCHED ;


: MISSING ( -- )
   s" habu-realpath" FS:MKTEMP-DIR {: root:str :}
   root FS:CLEANUP-TREE+
   root s" absent.f" ABSENT FS:JOIN-PATH ABSENT-N !
   CLEAR
   ABSENT ABSENT-N @ >str FS:>PATHZ OUT 1+ PATH-CAP SPAN:MAKE realpath -1 T=
   UNTOUCHED
   root FS:>PATHZ FS:O-WRONLY 0 OS-FILE:OPEN-ERRNO -1 T=
   OS-FILE:ERRNO OS-FILE:ENOENT <> TTRUE
   ABSENT ABSENT-N @ >str FS:>PATHZ OUT 1+ PATH-CAP SPAN:MAKE OS-FILE:REALPATH
   -1 T=  OS-FILE:ERRNO OS-FILE:ENOENT T= ;


public

: RUN ( -- )
   T-RESET FS:CLEANUP-RESET
   CAPACITY
   MISSING
   FS:CLEANUP-RUN
   T-REPORT ;

;package

REALPATH-TEST:RUN
