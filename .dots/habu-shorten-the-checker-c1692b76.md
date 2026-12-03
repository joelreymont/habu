---
title: "Make fewer whole-row passes per checked step"
status: open
priority: 3
issue-type: task
created-at: "2026-12-03T19:43:13.408814+01:00"
---

Problem: loading src/lib/unicode/decompose-data.f, R-RES, RV-NEXT?, RV@ and ISROW take about 19% of the checker's self time, yet R-RES's chains are 0 or 1 links long (3.8M calls, 0.135 links each): the cost is the calls. Each top-level `D,` makes about 289 R-RES calls and each `c,` 99, from whole-row passes over rows of 0 to 2 entries: ROW-TERMS about 8 times a step, ROW-CELLS and LIN-ROW-COUNT 3 each, ROW-WINDOW-LOST, ROW-COMMON, ROW-TAIL, ROW-OUTPUT-LOSS; T-UNSTALE adds about 23 T-RES calls a step (src/core/checker.f). Acceptance: a step walks each row it touches a fixed few times, not once per pass that reads it; the checker's verdicts and texts unchanged; decompose-data.f's load CPU measured before and after. Depends: none. Claim: unassigned.
