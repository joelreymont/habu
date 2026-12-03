---
title: Check top-level tokens at a cost the stack does not set
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T17:13:11.978754+01:00"
---

Problem: every top-level token saves and rebuilds the whole interpret row (src/core/check-walk.f:3454-3506, CHECKER-TOP-LOAD/SAVE) and the step walks the whole row (checker.f STEP-AT-BASE?, LIN-DELTA): 14,783 lines of '1 drop' take 48 ms over an empty stack, 1,226 ms over 200 cells; generated tables (src/lib/unicode/decompose-data.f, 147 ms) pay the fixed part per token. Acceptance: a top-level step's cost does not grow with the cells beneath it, the checker accepts and rejects what it does today with the same text, and decompose-data.f loads in less CPU than today. Depends: none. Claim: unassigned.
