---
title: "Flatten a union that is a union's branch"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:58:35.069730+01:00"
---

Problem: a chain of UNIONs is one UNION ALL only along its left side (src/lib/sparql/emit-item.f UNION-ITEM): a branch that is itself only a UNION, as `{A} UNION { {B} UNION {C} }` writes, compiles as a derived table in a branch, so each level repeats every inner variable: 63 levels around 100 variables write 280 KB of SQL and map 4.5 MiB where one flat union writes 174 KB and maps 0.4. Acceptance: such a branch gives its own branches, also through sole groups and a constant GRAPH, spelled as a UNION or as a path alternative; answers unchanged; no statement longer. Depends: none.
