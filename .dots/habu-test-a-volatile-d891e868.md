---
title: Test a volatile FILTER once per solution
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:31:44.777097+01:00"
---

Problem: a FILTER or OPTIONAL condition that calls RAND, UUID or STRUUID is tested per joined row where a later item of the outer group joins the relation that holds it, as PostgreSQL reorders joins around it (src/lib/sparql/emit-fold.f, emit-branch-aggregate.f GROUPS covers only a trailing VALUES over a WHERE): SELECT ?x (COUNT(*) AS ?c) WHERE { { ?s rdfs:label ?l . ?x rdfs:label ?m FILTER(RAND() < 0.5) } VALUES ?s { t:1 four times } } GROUP BY ?x HAVING(COUNT(*) != 4) returns rows, as does OPTIONAL { ?x rdfs:label ?m FILTER(RAND() < 0.5) } before a VALUES. Acceptance: both and the same as a sub-select return none; statements without a volatile call unchanged. Depends: none.
