---
title: "Look a fence's triples up after a held union's binder"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T23:08:31.358309+01:00"
---

Problem: SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m1 . ?m1 <urn:c> ?z1 . { ?m1 <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:b> ?z1 } } UNION { ?o1 <urn:b> ?m1 } } || ?o0 = <urn:n:1>) } passes 60 s on carl_wsjj_grown with or without the union held (593 ms plain held, 19 s not held). Held, the union ranks last, so ?o0 <urn:a> ?m1 and ?m1 <urn:c> ?z1 share one fence that FENCE-STEP writes as a plain join, and PostgreSQL scans f.c per row (4.7M of 5.8M rows read on plain). Acceptance: that query answers on grown within ten times its plain time, and plain reads no more rows than held today; f.c is read by its subject; equal answers; no corpus statement slower; a test fails on today's SQL. Depends: habu-hold-a-kept-9be65044. Claim: unassigned.
