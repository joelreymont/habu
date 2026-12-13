---
title: Fold a symbol key once per token
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T09:35:29.077879+01:00"
---

Problem: HIDX-FOLD$ (src/core/checker.f near :15739), 0.87% of tenderd's self instructions: 43% of folds repeat the same package and name within one step, through SYM-FIND (:15911). Measured on the Zen, tender, tenderd loads, master f3f746e1 (/tmp/jb-real5/out, /tmp/jb-real5/gdb). Acceptance: each package and name folded once per token; instructions fall by about that share; every verdict and message unchanged on the 9351 programs; warm equals cold; the nine suites pass. Depends: none.
