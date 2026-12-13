---
title: Save a unify failure record only when written
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T09:35:29.086940+01:00"
---

Problem: CELLS-COPY (src/core/checker.f near :1740) via U-TRIAL (near :7917), 0.73% of tenderd's self instructions: every trial copies the 25-cell failure record whether or not the trial writes it. Measured on the Zen, tender, tenderd loads, master f3f746e1 (/tmp/jb-real5/out, /tmp/jb-real5/gdb). Acceptance: the record saved only when a trial writes it, with every restore unchanged; instructions fall by about that share; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
