---
title: "Check a token's array capacity once per token"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T02:04:05.253344+01:00"
---

Problem: COMP:LAY-TOKEN (src/habu/t0.f:3297) makes 8 capacity checks per token, one per parallel array, each a division in DYNAMIC-STORAGE:RESERVE (1.66% cycles, 1.53% instructions on tenderd). Measured on Zen, tender, tenderd loads, master 0fc87715 (/tmp/jb-real3/out). Acceptance: one capacity check per token for the parallel arrays, no division per check; instructions fall by about that share; the loads' output and the 9351 programs unchanged; stage 3 = stage 4; the nine suites pass. Depends: none.
