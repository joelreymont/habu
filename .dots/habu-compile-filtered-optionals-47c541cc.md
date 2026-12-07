---
title: Compile filtered OPTIONALs in 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:47.282744+01:00"
---

Problem: src/lib/sparql/syntax.f promises at most 1 MiB for a query of at most 16,384 characters, but on test/sparql/wide-store.json `?s <zen:of> ?x` followed by k times `OPTIONAL { ?s <zen:has> ?v FILTER(?v != 3) }` peaks 1,114,112 to 1,179,648 bytes at accepted k of 150 to 168, held by COMPUTE-VALUE, COPY-SCOPE and COPY-OPTIONAL copies, and 120 such OPTIONALs each with a variable of its own peak 2,621,440; on a row store, `?x <urn:name> ?s`, a VALUES of 250 variables and L times `OPTIONAL { FILTER(RAND() < 0.5) }` peaks 1,900,544 at L=50 (3,640 characters), about 140 bytes per variable per OPTIONAL. Acceptance: all three shapes compile in at most 1 MiB or are rejected before they are built; statements unchanged; heavy families in emit-test.f hold each shape. Depends: none.
