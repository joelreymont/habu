---
title: "Compute a single EXISTS once as its row's column"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:25:56.100499+01:00"
---

Problem: a nested bounded text or expression that reads one EXISTS writes the EXISTS where each level reads it (src/lib/sparql/emit-expression.f NESTED+), so PostgreSQL runs the sub-select once per reference; computed once as a column of its row (a LATERAL or the scope's select list) it runs once per row. Acceptance: an EXISTS read more than once in one expression is evaluated once per row; answers unchanged; measured backend CPU on 100,000 rows no higher. Depends: none.
