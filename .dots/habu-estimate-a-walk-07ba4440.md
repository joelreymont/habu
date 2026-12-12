---
title: "Estimate a walk's meet from its own rows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T01:32:05.264328+01:00"
---

Problem: Tender's query (zen-load corpus tender-now.jsonl line 2) joins a CTE of rows (t76r) with a UNION CTE of a walk's ends (t76w) on t78.v1 = t76w.k; PostgreSQL 18 takes v1's distinct count from the base column it is copied from (knowledge.quad.o_ref, 233,409 table-wide; selfuncs.c:5779, 2638-2640) instead of the CTE's 1,196, and does not clamp it on an inner join, so the join is estimated at 1 row for 3,565 and a nested loop rescans a HashAggregate 3,565 times once quad.p's statistics target rises (4.46G instructions against 2.63G; Zen lane carl-zst, change uznvvukz, waits on this). Writing the column as t74.c3 + 0 gives 31 rows and the merge plan (2.49G), which is a workaround. Acceptance: where only the level's FILTERs at the meet read the walk's far end and the level's answer is a set (SET-ONLY?, src/lib/sparql/emit-item.f), the walk meets the rows as a semi join with those FILTERs inside it; tender-now:2 costs at most 2.63G x 1.10 at target 10,000 with the same answer, and no corpus statement rises past the settled criterion. Depends: none. Claim: unassigned.
