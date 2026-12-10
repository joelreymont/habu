---
title: Return from Q-JUDGE only what a caller reads
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T10:40:56.174719+01:00"
---

Problem: with the own-input trial removed, Q-JUDGE (src/core/checker.f) still returns eleven results and takes a ceil input; its remaining callers may read none of stated, lacked, leaves or fterm. Acceptance: Q-JUDGE takes and returns only what a caller uses; test/xt-effect-test.f and test/diag-position-test.f answer as before. Depends: habu-judge-an-own-241d2213. Claim: unassigned.
