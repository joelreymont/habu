\ seam-target-test.f - a check, on this host, of a file under a seam
\ directory, src/os/<os>-<arch>/, finds no error or stops first with E-TARGET
\ (docs/forth-card.md "states them on its first code line"), so a check never
\ loads two seams that define the same words. Each file is checked in a fresh
\ hb, because a check's verdict is its process's status.
\ Fails on: `hb --check` of a seam file whose first error record is not
\ E-TARGET; status other than 70 after E-TARGET, or other than 0 with no error.

require src/lib/string.f
require src/lib/string-option.f
require src/lib/fs.f
require src/lib/fs-list.f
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
   GT-ERR$ s" error[E-TARGET]:" STR:STARTS-WITH? if
      70 FILE$ GE-EXPECT-RC exit
   then
   s" error[" FILE$ GE-EXPECT-ERR-LACKS
   0 FILE$ GE-EXPECT-RC ;

\ A seam directory's name is <os>-<arch>; an OS directory's has no hyphen.
: SEAM ( str -- ) {: name:str :}
   s" src/os" name DIR-BUF FS:JOIN-PATH DIR-U !
   DIR$ FS:DIR? 0= if exit then
   name s" -" STR:CONTAINS? 0= if exit then
   DIR$ [: CHECK ;] FS-LIST:EACH ;

public

: MAIN ( -- )
   s" src/os" [: SEAM ;] FS-LIST:EACH ;

MAIN

;package
