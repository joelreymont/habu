---
title: "Bind a folded SPARQL chain's columns once"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T16:22:23.288113+01:00"
closed-at: "2026-11-30T16:26:23.019835+01:00"
---

Problem: src/lib/sparql/emit.f JOIN-ROW makes a new bindings vector of a's columns and b's on every fold and leaves the old one dead in the plan's arena, so k unions folded into one chain make vectors of 6, 9, ... 3k bindings; over 2 sources each with its own rows F and unique subject shape, ?s ?p<i> ?o<i> of k=100 patterns compiles in 1,900,544 B and k=150 (rejected) in 3,866,624 B. Acceptance: a chain's columns are made once at their size; that family stays within 1 MiB at every k; statements unchanged. Depends: none. Claim: unassigned.
