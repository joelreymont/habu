---
title: "Order a BIND constant's union as a VALUES one's"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T19:40:53.820437+01:00"
---

Problem: in a kept EXISTS, SELECT ?s WHERE { ?s <urn:b> ?o0 FILTER (EXISTS { BIND (<urn:n:7> AS ?o1) { ?o1 <urn:a> ?y } UNION { ?y <urn:b> ?o1 } ?o0 <urn:a> ?o1 . ?o0 <urn:e> ?f1 FILTER (?o1 = <urn:n:7>) } || ?o0 = <urn:n:0>) } joins the union the outer row does not reach first, so the fenced <urn:a> read is probed once per union row for each outer row: 188 ms and 640,774 buffers on zen-test's carl_wsjj_grown, against 37.5 ms and 115,290 with VALUES ?o1 { <urn:n:7> } for the BIND, same answer (/tmp/carl-mf2/r/fb-b.rq and fb-v.rq over emit-test's REVIEW-STORE). Both bind ?o1 to one term in every row. Acceptance: the BIND form joins in the VALUES form's order and reads no more; answers equal; a test fails on today's SQL. Depends: none. Claim: unassigned.
