---
title: Cut an arena in constant time when nothing settles
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:43:12.051801+01:00"
---

Problem: src/lib/arena.f CUT costs enough that a word cutting its own scratch is slower than one leaving it to the enclosing cut: argf2's cuts raise if-exists and if-native by 942 instructions each (/home/joel/carl-briefs/zen-load/argf2-report.txt); which of CUT's steps (SETTLE, ACTION-SINCE, ENDING, CHOP, RESTORE, the zero fill) costs it is not measured. Acceptance: a CUT with nothing to settle above its mark costs a constant few instructions; behaviour unchanged (arena-test, memory-test); if-exists and if-native at most master's with argf2's cuts; no corpus case slower past 1 in 10,000. Depends: none. Claim: unassigned.
