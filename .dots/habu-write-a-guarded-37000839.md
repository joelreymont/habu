---
title: Write a guarded column bare where its guard holds
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:14:57.862658+01:00"
---

Problem: +SLOT-SQL (src/lib/sparql/emit-binding.f, near :716) writes a guarded column as CASE WHEN guard THEN column END even where the WHERE already tests the guard, so PostgreSQL passes no statistics through it, as from a CTE's column: a path's seed under Zen's one-source store is estimated from the default 200 distinct values (seed hunt, zq-tender 1263 on carl_load36). Acceptance: a guarded column is written bare where every row reaching the read has its guard true; answers unchanged over the corpus; no corpus query slower. Depends: none. Claim: unassigned.
