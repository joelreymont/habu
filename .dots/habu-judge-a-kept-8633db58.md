---
title: Judge a kept ticked word by its own body when handed a value
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T00:40:20.806693+01:00"
---

Problem: `['] RUNR dup KT ! ['] RW swap execute` (prelude: defer RW ( -- renders ), : IDR ( [ -- renders ] -- [ -- renders ] ) ; , : PASS ( a -- a ) ; , TYPED-VARIABLE KQR [ [ -- ] -- [ -- renders ] ], RUNR ( [ -- renders ] -- ) execute, KT a TYPED-VARIABLE [ [ -- ] -- ]) is rejected on master, though docs/forth.md's rule ('A literal a cell keeps is still judged by its own body where the program hands it a value') says it loads. Acceptance: it loads; the rule holds for ticked words as for literals; nothing unsafe accepted; a test in test/xt-effect-test.f. Depends: habu-keep-a-run-7527b078.
