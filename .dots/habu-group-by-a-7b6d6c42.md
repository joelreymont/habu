---
title: Group by a key the compiler decides constant
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:03:14.742689+01:00"
---

Problem: SELECT ?k (COUNT(*) AS ?n) WHERE { ?s rdfs:label ?l } GROUP BY (isIRI(?s) AS ?k) fails with PostgreSQL's 42601 "non-integer constant in GROUP BY": the key's value is decided while compiling and src/lib/sparql/emit-aggregate.f writes the literal as a grouping expression. Acceptance: such a query answers, one group for the constant and none where no solution is; a key written GROUP BY (1) unchanged; result cases that fail before. Depends: none.
