---
title: Show what differs when found equals expected in a keep rejection
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T23:27:47.450899+01:00"
---

Problem: with a literal that runs a renders input kept twice, `[: RUNR ;] PASS dup KT ! KR !` (RUNR ( [ -- renders ] -- ) execute, PASS an identity, KT a TYPED-VARIABLE [ [ -- ] -- ], KR [ [ -- renders ] -- renders ]), the rejection at `KR !` prints a found: type equal to its expected: type, so it does not say what is wrong. Acceptance: that rejection names the difference that rejects it (or the program is accepted if nothing does); a test in test/diag-position-test.f. Depends: none.
