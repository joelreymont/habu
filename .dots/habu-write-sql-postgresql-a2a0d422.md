---
title: Answer a 40-deep nested sub-SELECT in time
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T23:18:24.336855+01:00"
---

Probl
Problem: a SPARQL query of sub-SELECTs nested 40 deep (test/sparql/corpus/RV2-nest-select-40.rq, store test/sparql/corpus/store.json, database uf10) compiles to SQL that runs past 15 s; each sub-SELECT is an uncorrelated derived table (src/lib/sparql/emit-table.f SUBSELECT), each triple a union of the base's tables and the quad table, and PostgreSQL re-runs nested loops over them for every outer row of a correlated EXISTS. Without the quad table depth 20 takes 0.3 s and depth 40 still runs past 15 s. Acceptance: the query answers within the corpus's 5 s limit, and time grows no faster than the depth. Depends: none. Claim: unassigned.
