\ link-place-define-bad.f - a stripped program whose MAIN calls `define-word`,
\ whose run word a stripped program has no copy of: its build exits 70 before
\ it writes. test/compiler/link-place.f builds it and checks the rejection.

: MAIN ( -- ) s" PL-NEW" EFFECT:EMPTY define-word ;
