---
title: "Write a BIND value a walk's FILTER reads once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T13:24:46.412177+01:00"
blocks:
  - habu-write-a-bind-a12c85c4
---

Problem: on master 439a22e2 `PREFIX zen: <zen:> SELECT ?z ?t WHERE { ?s zen:has ?o BIND(COALESCE(?o + 1, 0) AS ?z) FILTER(?z > 3) ?s zen:of+ ?t } ORDER BY ?z` writes `sparql.arithmetic(` twice: in the walk's CTE fence t2r's SELECT and again in its WHERE FILTER, so PostgreSQL computes the value twice per row. Acceptance: the value is written once in that query and in each like it (a BIND read by a FILTER inside a walk's CTE fence); answers equal; no peak up and no accepted limit down; no Zen corpus statement slower. Depends: habu-write-a-bind-a12c85c4. Claim: unassigned.
