---
title: Look a group in a per-row EXISTS up by its rows
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T14:59:11.455998+01:00"
---

Problem: in an EXISTS PostgreSQL cannot join (one under ||, say) a group, a sub-SELECT or an OPTIONAL of more than one triple is a derived table the body joins by an equality. PostgreSQL pushes a join's equality into a UNION ALL only where no arm has a WHERE, so it reads such a table whole for every outer row, and an OPTIONAL of a union, joined by arms over a CTE, always does. SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m OPTIONAL { { ?m <urn:a> ?x } UNION { ?x <urn:b> ?m } } FILTER (bound(?x)) } || ?o0 = <urn:n:1>) } reads 5.3 million rows over 6,000 triples and passes 20 s over 60,000; so do { … UNION … FILTER (?x != <urn:n:2>) }, { SELECT DISTINCT ?m WHERE { … } } and { ?m <urn:a> ?x OPTIONAL { ?x <urn:b> ?y } FILTER (!bound(?y)) } in its place. Acceptance: each reads a count of rows linear in its data, as the lateral form does (18,018 and 180,182 rows: /home/joel/carl-briefs/zen-load/union-form.md item 8); no query outside such an EXISTS changes its SQL; answers unchanged; emit-test.f holds one of each. Depends: habu-probe-a-union-5bb92172. Claim: unassigned.
