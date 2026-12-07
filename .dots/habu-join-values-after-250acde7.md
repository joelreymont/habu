---
title: Join VALUES after a volatile FILTER
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:03:14.756607+01:00"
---

Problem: a trailing VALUES joins into the SELECT whose WHERE holds the query's FILTER (src/lib/sparql/emit-branch-aggregate.f GROUPS, JOIN-VALUES), so PostgreSQL tests a FILTER that calls RAND, UUID or STRUUID once per joined row where SPARQL 1.1 filters first and then joins: SELECT ?s WHERE { ?s a t:10 FILTER(RAND() < 0.5) } VALUES ?s { t:100 four times } returns one to three of a solution's four rows. Acceptance: each solution's rows are all there or none, also for HAVING; statements without a volatile call unchanged. Depends: none.
