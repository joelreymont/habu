---
title: Join the last GRAPH unions by their arms
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:52:27.857350+01:00"
blocks:
  - habu-join-a-const-abf0cb2a
---

Problem: three spellings of a union under GRAPH keep more than their arms after abf0cb2a: GRAPH ?g {{?p d ?o} UNION {?o d ?p}} keeps WHERE false arms, a branch GRAPH <g> {{A} UNION {B}} whose graph the store lacks keeps one table, and {A} UNION {GRAPH ?g {{B} UNION {C}}} keeps one table. Acceptance: each writes what its spelled-out form writes, held by a test; no corpus statement longer. Depends: abf0cb2a.
