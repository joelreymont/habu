---
title: "Keep a kept EXISTS's inner hash from rebuilding per row"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T05:24:43.259917+01:00"
---

Problem: inside a correlated EXISTS PostgreSQL runs per outer row, a plain equijoin between two reads is planned as a Hash Right Semi Join priced for one run (joinpath.c hash_inner_and_outer :2276, :2280; initsplan.c check_hashjoinable :3892), so each outer row rebuilds the hash: corpus unkeep3-mixostw hashes all of f.b per loop (4,002 rows against 1,143 for a nested loop that stops at the first match), unkeep3-mixost re-reads f.e (1,480 against 1,127) and reads f.q. Master reads fewer only because its sameTerm arm is an OR PostgreSQL cannot hash; the decided equality (lane deq2) leaves the plain equijoin. Evidence /tmp/carl-deq/ex-{mst1,deq2}-unkeep3-mixost{,w}.txt. Acceptance: both statements read at most 1,143 and 1,127 rows on uf10 with equal answers; no corpus statement reads more rows or runs slower. Depends: none.
