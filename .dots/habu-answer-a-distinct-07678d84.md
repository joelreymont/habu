---
title: Answer a distinct predicate list by probes
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T20:12:00.789967+01:00"
---

Problem: Zen corpus zq-sap:156, SELECT DISTINCT ?p WHERE { ?s ?p ?o } ORDER BY ?p on base sap, times out at 5 s on carl_load36 (1,987 ms on live). Its count scans over sparql_fact_rows and sparql_node_rows (src/lib/sparql/emit-branch-aggregate.f +UNPIVOT-FROM, FENCE?) sit under OFFSET 0 with the rows source's scope outside, reading 15.4M quad and 16.7M node rows; with no aggregate the counts are only read as > 0, and the label-keyed predicate column is grouped (GROUP BY u.p) where the store's lookup and notnull allow a semi-join from the lookup. Hand-written SQL (existence probes, semi-join) gives the same document in 47-78 ms (/tmp/carl-dp/hand.sql). Acceptance: zq-sap:156 under 100 ms on carl_load36 with the same document; a base stored late in the table measured too; no Zen corpus query slower. Depends: W2b (lane W2, shared own tests inside the fence).
