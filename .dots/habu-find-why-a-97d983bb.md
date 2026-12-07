---
title: Find why a cold build reopens its own objects
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:55.573657+01:00"
---

Problem: a cold engine build (one hb-build run) opens 98 objects it already wrote, 13 at the start and 85 before the engine section, each after a publish of the staged objects (/tmp/jerry-kai/priorread-report.md). Acceptance: the cause named with path:line, and either each object is read at most once per run or the second read is shown needed. Depends: none. Claim: unassigned.
