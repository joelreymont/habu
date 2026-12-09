---
title: Fence a BIND run at its volatile table
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T12:53:04.644468+01:00"
---

Problem: in a run whose volatile table is still pending, FOLD-ALL's CLOSE-VOLATILE (src/lib/sparql/emit-fold.f) materializes r before RUN, STAND-MADE empties EXTENSION-TWICE (emit-alias.f), so CLOSE-ASKED makes no stand that STAND-AT-END? predicted; the fence at the run's end then counts a joined read alone and names the value, adding a lateral (CROSS JOIN LATERAL ... OFFSET 0) the table at the run's joins makes unneeded. Trigger: PREFIX zen: <zen:> SELECT ?b ?z ?t ?r WHERE { ?s zen:has ?o0 BIND(RAND() AS ?r) BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(?o0 + 1 AS ?z) ?z zen:cites ?t } ORDER BY ?b. Acceptance: that statement has no lateral and its arithmetic written once; a test failing on master; no other statement's SQL changes but volatile runs, each explained. Depends: habu-write-a-bind-a12c85c4 (the BIND lane). Claim: unassigned.
