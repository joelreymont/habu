---
title: "State a statement's predicate at its object read"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:22:53.205078+01:00"
---

Problem: a query that fixes a statement's rdf:predicate in one graph (GRAPH urn:zen:latest, `sparql_fact_latest_rows`) and reads its rdf:object in another (the default graph, `sparql_fact_rows`) reads every object column (up to 9), since ROW-SLOT? (src/lib/sparql/emit-narrow.f:114) pins only reads of the same `from`: 1,040 of 3,059 Zen corpus queries, records 547 and 587 among them. Acceptance: the cost measured on live; if it costs, the object read keeps only the columns the fixed predicate fills, answers unchanged. Depends: none.
