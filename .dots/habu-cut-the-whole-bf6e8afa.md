---
title: Cut the whole-row walks a checked token costs
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:15:10.899422+01:00"
---

Problem: in a cold engine build CHECK:R-RES (src/core/checker.f) is 9.7% of the CPU time, called by ROW-TERMS, LIN-ROW-COUNT, E-RES, ROW-TAIL, ROW-WINDOW-LOST, ROW-COMMON, STEP-CALL and ROW-OUTPUT-LOSS; its chains are short, so the cost is the number of places resolved. Not known: how many of those walks cover the whole stack row at each token although a step changes only its top. Acceptance: the cause is named from counts and removed, and resolving rows is under 3% of a cold engine build with every checker test passing. Depends: none. Claim: unassigned.
