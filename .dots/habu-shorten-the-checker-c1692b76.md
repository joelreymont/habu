---
title: "Make fewer whole-row passes per checked step"
status: open
priority: 3
issue-type: task
created-at: "2026-12-03T19:43:13.408814+01:00"
---

Problem: a checked step still makes tens of R-RES calls over rows of 0 to 2 entries, from whole-row passes (ROW-TERMS, ROW-CELLS, LIN-ROW-COUNT, ROW-WINDOW-LOST, ROW-COMMON, ROW-TAIL, ROW-OUTPUT-LOSS; src/core/checker.f). Loading src/lib/unicode/decompose-data.f, whose entries UNICODE-TABLE:ENTRIES and BYTES now read without a step each, its 14 top-level steps after its requires make 48 to 158 R-RES calls each on master (1254 in all), 53 to 180 on the engine installed 2026-12-13 (1494): fewer, but still several passes per row, not a fixed few. Acceptance: a step walks each row it touches a fixed few times, not once per pass that reads it; the checker's verdicts and texts unchanged; measured on the Zen load (/tmp/jb-real6/run.sh zen) as R-RES calls per checked step, counted by a temporary counter build, and instructions not above master's. Depends: none. Claim: unassigned.
