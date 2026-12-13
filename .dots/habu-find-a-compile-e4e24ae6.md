---
title: "Find a compile window's first entry without repeating the search"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T09:14:25.460439+01:00"
---

Problem: PARTITION-POINT (src/habu/util.f:71) is 1.01% of tenderd's self instructions, 70% through CWIN-FIRST (src/core/checker.f near :22987): 82% of its calls look up the same ordinal again during one definition's compile, once per kind asked (about 1.6% inclusive). Measured on Zen, tender, tenderd loads, master f3f746e1 (/tmp/jb-real5/out, /tmp/jb-real5/gdb). Acceptance: one search per ordinal per definition (a cursor or the last lookup kept, its life stated); instructions fall by about that share; the loads' output and the 9351 checker programs unchanged; the nine suites pass. Depends: none.
