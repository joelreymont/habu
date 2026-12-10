---
title: "Walk a MINUS's path from the rows it meets"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T09:55:31.129998+01:00"
---

Problem: a property-path walk in a MINUS or EXISTS group holding items before it becomes a rest walk (REST, src/lib/sparql/emit-walk.f:390): the group's earlier relation moves into CTE nameR, and the walk is seeded from every row of it, not from the outer rows the MINUS meets. For example, SELECT ?s WHERE { ?s <urn:a> ?o0 MINUS { ?o0 <urn:a> ?m . ?m <urn:a>+ ?o1 FILTER (?o1 != <urn:n:1>) } } writes t2r over the whole union of <urn:a> and walks from each of its objects, so its cost grows with the graph, not with the outer rows, against Zen AGENTS.md's cost rule. The union's SubPlan fence also stays inside t2r, because the fence is decided before the walk knows it will rest (/home/joel/carl-briefs/zen-load/uf4c-report.txt). Acceptance: such a walk reads only what the outer rows' keys reach, as a keyed nest does (/home/joel/carl-briefs/zen-load/nestdesign-out.md); no fence is written in a CTE; and an emit-test.f test holds the example. Depends: none. Claim: unassigned.
