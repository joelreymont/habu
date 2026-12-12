---
title: Push a once-run union, its free branches kept once
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T04:41:16.425203+01:00"
---

Problem: src/lib/sparql/emit-fold.f GROUP-UNION-STEP pushes an outer always binding into a union's branches (PUSHED, joined LATERAL) only where the union is not run once as a CTE (b ONCE?): a LATERAL runs every branch again per outer row, so a branch that binds none of the pushed variables and reads much (measured: 200k rows filtered to 2, 2000 outer rows) went from 62 ms as a CTE to 15.9 s (review of change rxqwmutq, finding 1). So a top-level union with no outer row to read keeps the old CTE and its outer IS NULL OR test, reading the whole union. Acceptance: such a union is pushed too, its branches binding none of the pushed variables written once as a materialized CTE read as the lateral's last branch (the review's model: 6.5 ms, same 5000 rows); a sparql-test case pinning UNION ALL SELECT * FROM t inside the lateral for a row-free top-level union; answers unchanged. Depends: none. Claim: unassigned.
