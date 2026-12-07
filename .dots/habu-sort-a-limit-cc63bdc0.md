---
title: "Sort a LIMIT's solutions by a top-N sort"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:46:02.635459+01:00"
---

Problem: ORDER BY with LIMIT gives each solution its place by row_number() OVER (ORDER BY keys) beside the LIMIT (src/lib/sparql/emit.f RANK-SQL, SELECTED), so PostgreSQL sorts every solution, on disk past work_mem, where the first n need only a top-N heap; a sub-select computes that place too and nothing reads it. Acceptance: a sliced ORDER BY plans a top-N sort under its LIMIT and writes its keys once; a sub-select computes no place; answers and their order unchanged. Depends: none.
