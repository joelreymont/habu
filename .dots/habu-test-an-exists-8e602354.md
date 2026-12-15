---
title: "Test an EXISTS's unconnected parts apart"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T14:35:18.780593+01:00"
blocks:
  - habu-keep-rv2-u-f4680bbb
---

Problem: an EXISTS or MINUS body of parts that share no variable is one FROM list, and PostgreSQL plans their product: in SELECT ?s WHERE { ?s <urn:v> ?x FILTER NOT EXISTS { ?m <urn:b> ?x . ?y <urn:a> ?z FILTER (?x != ?z) } } each of 2,000 rows tests all 6,000 rows of the second part though the first is empty, and the query passes 5 s. Acceptance: each part that no variable bound in the body links to another is its own test, so a row reads no second part once the first is empty; that query reads a count of rows linear in its data; answers unchanged; RV2-u-f105-207 no slower on plain. Depends: habu-keep-rv2-u-f4680bbb (its per-row disjunct makes the split tip f105-207 into a full read per row). Claim: unassigned.
