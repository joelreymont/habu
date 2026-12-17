---
title: "Tail-call ENSURE from a dynamic buffer's reserve word"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T02:35:29.233246+01:00"
---

Problem: each generated -RESERVE word of a dynamic buffer (130 of them reached on the Zen load, e.g. CS-LAY, CACHE-MASK, CACHE-KEYS at 195,565 calls each; 4.71M calls in all, master a48a646f+) is 8 instructions with its own frame and a bl to DYNAMIC-STORAGE:ENSURE where a tail branch would do, about 4 instructions a call (19M, 0.14%). Acceptance: the -RESERVE body ends in a tail branch to ENSURE with no frame (find why tier 0 does not make it one today: the definer's body shape or a tail-call rule); the 9351 programs identical; the Zen load's instructions lower. Depends: none.
