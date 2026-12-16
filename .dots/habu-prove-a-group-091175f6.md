---
title: Prove a group empty where a volatile FILTER holds false
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T05:09:25.878897+01:00"
---

Problem: a volatile conjunct that compiles to false, such as an EXISTS proved false whose body calls RAND, enters a stand's clause through +FRESH with its own digest (+TEST, src/lib/sparql/emit-filter.f), so HOLDS-FALSE? (src/lib/sparql/emit-plan.f) misses it: `SELECT (COUNT(*) AS ?c) WHERE { ?s <urn:v> ?n FILTER EXISTS { ?s <urn:a> ?x FILTER EXISTS { ?x <urn:b> ?o FILTER(isLiteral(?o) && RAND() < 2) } } }` writes the middle group as `WHERE num_nulls(t2.*)>=0 AND false OFFSET 0` inside an EXISTS, where its RAND-free twin folds to `WHERE false`. Acceptance: the query compiles to the proof its RAND-free twin compiles to; answers unchanged; an emit-test case. Depends: none.
