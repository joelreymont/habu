---
title: Find why nesting cost grows faster than linear past 64 levels
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T04:32:06.742473+01:00"
---

Problem: on master, the TWINS shapes of test/signature-nesting.f grow 3.3-3.95x in user-mode instructions from 64 to 128 levels (117M to 391M warm, 146M to 472M cold; /tmp/jb-nestload), where 'Let copies of one source pair without making' gave 1.7x from 16 to 64: another term grows faster than the depth past 64. Acceptance: the cause found (which walk or table grows with depth squared there), fixed where it lies, and RUN2, TK2, EXE and the TWINS shapes growing at most about 2.2x per doubling from 64 to 128 levels; every verdict and message unchanged on the 9351 checker programs; the nine suites pass. Depends: none.
