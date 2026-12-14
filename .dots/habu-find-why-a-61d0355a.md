---
title: Find why a symbol lookup costs 285 instructions
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T12:51:41.459645+01:00"
---

Problem: SYM-FIND-IN (src/core/checker.f near :16075) is 0.65% of the Zen load: 481k calls at 285 self instructions each, high for a table with SYM-CAP-V 32768 and short names; the cause was not found. Measured on the Zen load, master dde1a38f (/tmp/jb-real6m/out). Acceptance: the cost per call explained with counts (probe lengths, string compares, misses), and fixed at its cause if it is local; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
