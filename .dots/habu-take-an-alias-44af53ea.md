---
title: Take an alias only for a table the SQL names
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T21:41:06.540987+01:00"
---

Problem: SPARQL compiles take aliases, and build what goes with them, for tables their SQL never names. Over emit-test's 699 compiles, 105 take 3,177 such aliases: a union is joined into its group, with its table text built, before it is decided whether the SQL reads it whole (TABLE-STEP src/lib/sparql/emit-fold.f:111 and UNION-SQL emit-union.f:1087, 712 aliases); SINGLE-SQL (emit-triple.f:1118) takes one for an OPTIONAL's triple inside the OPTIONAL (2,464 in 22 compiles); +AS (emit-table.f:770) takes one in FILTER EXISTS { ?s <urn:seed>+ ?x }; a sub-SELECT takes one its SQL never names (SELECT * WHERE { { SELECT * WHERE { ?s rdfs:label ?l } } } leaves t1 unnamed), and so does GRAPH ?g over a group union (SELECT * WHERE { ?s rdfs:label ?l GRAPH ?g { { ?s <urn:zen:id> ?i } UNION { ?s <urn:zen:key> ?k } } } leaves t4 unnamed), and SINGLE-SQL takes t1 inside a two-triple OPTIONAL beside a reach CTE (emit-test's COMPILE-SETS case) that the SQL never names. That is work and memory the SQL never reads. Acceptance: no compile in emit-test takes an alias its SQL does not name or builds table text its SQL does not hold; the SPARQL tests pass. Depends: none. Claim: unassigned.
