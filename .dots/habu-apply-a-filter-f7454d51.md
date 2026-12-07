---
title: Apply a FILTER EXISTS early when its own variables are local
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T03:51:57.428447+01:00"
---

Problem: src/lib/sparql/emit-arms.f +EARLY-FILTERS applies a group's FILTER before an evaluated value only when r binds every variable under it always (ALL-BOUND?), an EXISTS's inner variables included. A FILTER EXISTS { ?s <urn:w> ?t2 } whose ?t2 nothing outside the EXISTS names therefore stays at the group's end, and a building value before it runs on rows the EXISTS drops, where its byte check may reject. Acceptance: a FILTER (NOT) EXISTS applies early when each of its variables is either bound always by r or named nowhere else in its group, its group's FILTERs or the substitution; an emit-test pin shows SELECT ?s ?u WHERE { ?s <urn:n> ?o . FILTER EXISTS { ?s <urn:w> ?t2 } BIND(UCASE(?o) AS ?u) } with the EXISTS inside the table the value reads; the PostgreSQL suite passes. Depends: none. Claim: unassigned.
