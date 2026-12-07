---
title: Judge slow SPARQL plans by their work, not a clock
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:38:24.979236+01:00"
---

Problem: src/lib/sparql-test.f UNMET-ROWS-IN and CHAIN tell a good plan from a bad one by statement_timeout (2 s and 5 s), so a loaded machine fails them with a good plan: UNMET-ROWS-IN answered 57014 on unchanged code at load 190. test/AGENTS.md says a hang is never ended by a clock. Acceptance: both cases pass whatever the load and fail for the plan each guards against, by a count the plan states; neither sets a timeout. Depends: none.
