---
title: Accept a recursion that keeps a non-rendering literal
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T00:40:20.762063+01:00"
---

Problem: `: D ( [ -- renders ] n -- ) 0 > IF [: 0 recurse ;] KT ! drop ELSE execute THEN ;` (prelude: defer RW ( -- renders ), : IDR ( [ -- renders ] -- [ -- renders ] ) ; , : PASS ( a -- a ) ; , TYPED-VARIABLE KQR [ [ -- ] -- [ -- renders ] ], RUNR ( [ -- renders ] -- ) execute, KT a TYPED-VARIABLE [ [ -- ] -- ]) is rejected on master with expected [ -- renders ] and found [ -- renders ], a message naming no difference, though the program is safe. Acceptance: it loads, its cause fixed; nothing unsafe accepted (checker-soundness); a test in test/xt-effect-test.f. Depends: habu-keep-a-run-7527b078.
