---
title: Take an alias only for a table the SQL names
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T21:41:06.540987+01:00"
---

Problem: some SPARQL compiles take aliases, and may build what goes with them, for tables their SQL never names. Over emit-test's 858 compiles, 23 take 2,008: VALUES ?g { ... } GRAPH ?g { ?s ?p ?o } with a COUNT, GROUP BY ?g or GROUP BY ?s (11 compiles, 1,426 aliases, up to 251 each) and chains of <urn:c> !<urn:q>+ ?yi (12 compiles, 582, up to 52 each). GRAPH ?g over a group union leaves t4 unnamed too, and no test compiles it: SELECT * WHERE { ?s rdfs:label ?l GRAPH ?g { { ?s <urn:zen:id> ?i } UNION { ?s <urn:zen:key> ?k } } }. That is work and memory the SQL never reads. Acceptance: no compile in emit-test, that query added, takes an alias its SQL does not name or builds table text its SQL does not hold; the SPARQL tests pass. Depends: none.
