\ link-place-define-bad.f - a stripped program whose MAIN calls `define-word`,
\ whose run word a stripped program has no copy of: its build exits 70 before
\ it writes. test/compiler/link-place.f builds it and checks the rejection.
\ MAIN reads its effect from a cell, so no EFFECT word, whose run word the
\ program cannot run either, is reached before `define-word`.

CAST: N>TYPE ( n -- EFFECT:type )
variable PL-EFFECT
: MAIN ( -- ) s" PL-NEW" PL-EFFECT @ N>TYPE define-word ;
