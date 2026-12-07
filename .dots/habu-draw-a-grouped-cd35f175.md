---
title: Draw a grouped or sorted volatile call per EXISTS
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:47:24.319453+01:00"
---

Problem: inside an EXISTS, a volatile call (RAND, UUID, STRUUID) that a grouped or sorted SELECT computes draws once for the whole statement. (1) An aggregate whose argument calls one, in a grouped sub-select, and a HAVING over such an aggregate: `FILTER EXISTS { { SELECT ?m (SUM(RAND()) AS ?r) WHERE { ?q rdfs:label ?m } GROUP BY ?m } FILTER(?r < 0.06) }` counts all or nothing (0 or 144 on sparql-test's store); SAMPLE, MIN and COUNT(IF(RAND()...)) alike. The enclosing-row test (+ENCLOSING, src/lib/sparql/emit-filter.f) is written above the GROUP BY (emit-alias.f +ALIAS; emit-item.f from emit-branch-aggregate.f GROUPS), so PostgreSQL makes it a One-Time Filter over the HashAggregate, whose rescan keeps its hash table; written in the WHERE of the rows grouped it draws per solution. Where a union pre-aggregates per branch it must go into each branch. (2) ORDER BY RAND() and GROUP BY (RAND() AS ?r) in a sub-select, and a GROUP BY key or aggregate argument holding an EXISTS with a volatile call, such as SUM(IF(EXISTS { ... FILTER(RAND() < 0.5) }, 1, 0)). (3) An EXISTS with a volatile call in ORDER BY: `ORDER BY DESC(EXISTS { FILTER(RAND() < 0.5) }) ?l LIMIT 1` gives one answer every run, since the ORDER BY term (emit-aggregate.f ORDER-COLUMNS, +ORDER-TERM) is written with PLAN-ROW empty and reads no row. Acceptance: each draws again for each enclosing solution or row, by the enclosing-row test placed below what groups or sorts; statements without a volatile call unchanged; held by tests beside sparql-test's VOLATILE-VALUES. Depends: none. Claim: unassigned.
