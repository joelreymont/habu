---
title: Write a union table only where SQL reads it
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T21:10:18.472335+01:00"
---

Problem: after ARMS-STEP (src/lib/sparql/emit-fold.f) joins a union item by arms, KEEP-BRANCHES still writes the union tables the item's kept branches read (WRITE-KEPT, WRITE-WHOLE, WRITE-UNION in src/lib/sparql/emit-union.f), though the arms SQL may never read them: 327 to 535 bytes of statement text and one VALUES alias per such query, measured on PATH-FUSED-STORE in emit-test.f. Clearing the item's branches after the arms join drops them but answers wrongly where a branch's lone item is a union: sparql-test's property case { { t:3 t:20 t:1 . } UNION { ?a rdfs:label|t:20 ?l . } ?a t:20 t:1 . } then differs from its rewrite with the UNION's branches swapped. Acceptance: a union table is written only where SQL that reads it is written; an arms query writes no unread table; every other query's SQL is unchanged; emit-test, store-test and the PostgreSQL SPARQL suites pass. Depends: none. Claim: unassigned.
