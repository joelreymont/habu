---
title: Map at most 1 MiB for nested OPTIONALs with BINDs
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:34:16.687189+01:00"
---

Problem (measured): on wide-store.json, SELECT * WHERE { ?s ?p ?o OPTIONAL { ?s <zen:has> ?o1_ BIND(?o1_ AS ?b1) OPTIONAL { ... } } } nested 24 deep (1,248 characters) is accepted and maps 1,310,720; 68 deep (3,536 characters) maps 8,159,232 with 777,232 bytes of SQL; the same nest without BIND stays at 983,040 at depth 120. Rejected compiles also map more: 126 levels map 2,162,688. This breaks src/lib/sparql/emit-test.f:1 (every query of at most 16,384 characters maps at most 1 MiB). Cause not found. Acceptance: the nest compiles or is rejected within 1 MiB at every depth a 16,384-character query allows, and its SQL grows linearly with depth. Depends: none. Claim: unassigned.
