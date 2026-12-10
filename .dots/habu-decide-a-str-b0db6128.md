---
title: Decide a string order at the first unequal cell
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:27:50.530610+01:00"
---

Problem: src/lib/string.f:290 STR:< skips equal cells, then re-reads the first unequal cell a byte at a time; member names share a 7-byte head, so each FIND-MEMBER comparison reads almost the whole name (rec5h-report.txt: 6.37 byte compares per comparison on q953). Acceptance: the first unequal cell is decided by one cell compare and one byte compare; string order unchanged (tests where a later byte in the cell differs the other way); q953's FIND-MEMBER instructions down; no corpus case slower past 1 in 10,000. Depends: none. Claim: unassigned.
