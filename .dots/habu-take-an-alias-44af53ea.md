---
title: Take an alias only for a table the SQL names
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T21:41:06.540987+01:00"
---

Problem: on the per-branch aggregate path, TABLE-STEP (src/lib/sparql/emit-fold.f:111, via JOIN-TABLE and +AS at emit-table.f:836) takes an alias for a group union's derived table that no FROM names, and UNION-SQL (emit-union.f:1087) takes one for a source union's empty table that +RUN-LEAVES reads by runs. Over PATH-FUSED-STORE, SELECT (COUNT(*) AS ?n) WHERE { { ?s <urn:q> ?x } UNION { ?s ?p ?x } } takes t2 and t3 unnamed; the carried query in TEST-PATH-UNREAD takes t1, t2, t4 and t5 unnamed. Whatever is built with those aliases is work and memory the SQL never reads. Acceptance: those queries take only aliases their SQL names and build no table the SQL does not read; the SPARQL tests pass. Depends: none. Claim: unassigned.
