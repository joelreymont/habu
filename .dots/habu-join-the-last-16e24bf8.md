---
title: Join the last GRAPH unions by their arms
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:52:27.857350+01:00"
---

Problem: four spellings of a union under GRAPH keep more than their arms: GRAPH ?g {{?p d ?o} UNION {?o d ?p}} keeps WHERE false arms, a branch GRAPH <g> {{A} UNION {B}} whose graph the store lacks keeps one table, {A} UNION {GRAPH ?g {{B} UNION {C}}} keeps one table, and so does {A} UNION {GRAPH <g1> {GRAPH <g2> {B}}} (EXACT-ARM? in emit-union.f stops at the second GRAPH, which would test the innermost FILTERs once per level). Acceptance: each writes what its spelled-out form writes, held by a test; no corpus statement longer. Depends: none.
