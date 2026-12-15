\ These tests compare with arm64 machine code: they need the ARM host or its
\ source recovery.

\ shadow-kinds.f reads a native arm64 shadow beside the host's tier-0 routines.
SUITE compiler-shadow
   test/compiler/shadow-kinds.f
;SUITE

TEST:SUITE code-dump-arm64
   test/code-dump-arm64.f
TEST:;SUITE

SUITE kernel-homes
   test/kernel-homes.f
;SUITE
