---
title: "Write a walk's WITH where no earlier text is copied"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T09:14:52.771661+01:00"
---

Problem: with each walk's CTEs in the statement's WITH, planner memory per added walk over 400 own rows (window 8) still grows with the walks before it: 199 KB from k=1 to 2, 296 KB from k=32 to 50, about 2.4 KB more per earlier walk, and the statement text per walk grows from 811 B (k=1..8) to 1,006 B (k=8..24); inferred, not measured: each walk's join CTE (REST's nameR, src/lib/sparql/emit-walk.f) projects every earlier variable. Acceptance: planner memory per added walk holds no term that grows with earlier walks; answers unchanged. Depends: none.
