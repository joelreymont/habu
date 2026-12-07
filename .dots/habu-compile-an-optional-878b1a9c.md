---
title: Compile an OPTIONAL group in a frame
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T02:35:10.149790+01:00"
blocks:
  - habu-reuse-a-region-b2447a52
---

Problem: OPTIONAL-ITEM (src/lib/sparql/emit-item.f) compiles its group in the enclosing allocator, so every level's items, clauses, bindings vectors and fold scratch stay to the compile's end, about 310 KB on the reproducer of habu-compile-a-long-af159487, though the parent reads only the OPTIONAL item's table, WHERE, columns, FILTERs and subject. Acceptance: a group compiles in a region ended once those are copied out, except a group whose one item is a triple or a UNION; opt-nested's live bytes at its peak fall; every emit-test compile's SQL unchanged. Depends: habu-reuse-a-region-b2447a52. Claim: unassigned.
