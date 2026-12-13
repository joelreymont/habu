---
title: "Dispatch a variable node's kind by table"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T09:35:29.057797+01:00"
---

Problem: E-INST-FROM (src/core/checker.f near :18701), 1.02% of tenderd's self instructions, runs up to 12 KIND-OF compares in a row per variable node (:18708-18719); no repeated input. Measured on the Zen, tender, tenderd loads, master f3f746e1 (/tmp/jb-real5/out, /tmp/jb-real5/gdb). Acceptance: one table dispatch per node; instructions fall by about that share; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
