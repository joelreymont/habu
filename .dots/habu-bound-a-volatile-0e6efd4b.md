---
title: "Bound a volatile alias chain's compile memory"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T22:01:42.322752+01:00"
---

Problem: SELECT (RAND() AS ?x1) ... (RAND() AS ?xK) maps 3.3 MB at k=255 on master, beyond syntax.f's 1 MiB promise for a query of 16,384 characters; CTE-TABLE (src/lib/sparql/emit-alias.f near :242) builds a chain of volatile aliases whose memory grows with k squared. Acceptance: the compile peak grows with the query's length only and stays at most 1 MiB at the largest accepted k; an emit-test heavy family holds it and fails on master; SQL unchanged for statements without such a chain. Depends: none. Claim: unassigned.
