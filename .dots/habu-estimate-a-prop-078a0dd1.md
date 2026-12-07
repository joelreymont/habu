---
title: "Estimate a property path's seed"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:35:37.441799+01:00"
---

Problem: a property path's recursive CTE seed is estimated at PostgreSQL's default of 200 distinct values (actual 22), so with Zen 4137c6fc's store zq-tender line 1263 on carl_load36 estimates its merged-into+ branch at 41,309 rows (actual 0) and takes a Merge Anti Join over every zen:produced-by statement: 56,310 buffers against master's 7,203, growing with the base. Acceptance: the path's SQL gives PostgreSQL an estimate that follows the seed; that query at most master's buffers; answers unchanged; no corpus query slower. Depends: none.
