---
title: "Print a keep rejection's types, never (nothing)"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T00:40:20.747978+01:00"
---

Problem: `: A ( -- ) [: IDR ;] dup KQR ! PASS [: ;] swap execute execute ;` (prelude: defer RW ( -- renders ), : IDR ( [ -- renders ] -- [ -- renders ] ) ; , : PASS ( a -- a ) ; , TYPED-VARIABLE KQR [ [ -- ] -- [ -- renders ] ], RUNR ( [ -- renders ] -- ) execute, KT a TYPED-VARIABLE [ [ -- ] -- ]) is rejected on master with expected: (nothing) and found: (nothing). Acceptance: the rejection prints the types it compares (or the program loads if it is safe: it is, L returns its input and never renders); a test in test/diag-position-test.f. Depends: habu-keep-a-run-7527b078.
