\ seam-target-test.f - a check, on this host, of a file under another target's
\ seam directory, src/os/<os>-<arch>/, stops first with E-TARGET
\ (docs/forth-card.md "states them on its first code line"), so a check never
\ loads two seams that define the same words. Each file is checked in a fresh
\ hb, because a check's verdict is its process's status. The host's own seam
\ files are not checked: its emitters load only in an engine build, which may
\ take a package's private words before it seals the package, and its runtime
\ seams load in their libraries' tests.
\ Fails on: `hb --check` of another target's seam file whose first error
\ record is not E-TARGET, or whose status after it is not 70.

require src/lib/string.f
require src/lib/string-option.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/compiler/target/model.f
require src/lib/test/runner.f
require test/gate-common.f

package SEAM-TARGET-TEST

private

create DIR-BUF PATH-CAP allot
variable DIR-U
create FILE-BUF PATH-CAP allot
variable FILE-U

: DIR$ ( -- str ) DIR-BUF DIR-U @ >str ;
: FILE$ ( -- str ) FILE-BUF FILE-U @ >str ;

: CHECK ( str -- ) {: name:str :}
   name s" .f" STR:ENDS-WITH? 0= if exit then
   DIR$ name FILE-BUF FS:JOIN-PATH FILE-U !
   GE-HB-RESET  s" --check" GE-ARG+  FILE$ GE-ARG+  GE-HB$ GE-RUN-ENV
   GT-ERR$ s" error[E-TARGET]:" STR:STARTS-WITH? 0= if FILE$ GE-FAIL then
   70 FILE$ GE-EXPECT-RC ;

\ A seam directory's name is <os>-<arch>; an OS directory's has no hyphen.
: SEAM ( str -- ) {: name:str :}
   s" src/os" name DIR-BUF FS:JOIN-PATH DIR-U !
   DIR$ FS:DIR? 0= if exit then
   name s" -" STR:CONTAINS? 0= if exit then
   name RTARGET:HOST-TARGET RTARGET:PROFILE@ RTARGET:PLATFORM-NAME STR:= if exit then
   DIR$ [: CHECK ;] FS-LIST:EACH ;

public

: MAIN ( -- )
   s" src/os" [: SEAM ;] FS-LIST:EACH ;

MAIN

;package
