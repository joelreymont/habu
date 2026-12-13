---
title: "Count an effect's linear entries once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T09:14:25.507870+01:00"
---

Problem: EN-COUNT (src/core/checker.f near :18845, via LIN-EFF-PASS :18884), 0.73% of tenderd's self instructions: 411,981 passes cover 47,863 distinct effects, so 88% recount an effect already counted. Measured on Zen, tender, tenderd loads, master f3f746e1 (/tmp/jb-real5/out, /tmp/jb-real5/gdb). Acceptance: the count kept per effect (as the LM memo near :16086 keeps a callee's linear count, outside saved bytes) and reused; instructions fall by about that share; every verdict and message unchanged on the 9351 programs; warm equals cold; the nine suites pass. Depends: none.
