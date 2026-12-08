---
title: "Keep a union's graph column one form"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:25:56.253130+01:00"
---

Problem: {GRAPH ?g {?s t:23 ?o}} UNION {GRAPH ?g {?s t:23 ?g}} writes 1271 bytes where 1208 sufficed: one arm binds ?g as a constant and another as an id column, so the union's column-form choice splits ?g into v2_0 and v2_1 (src/lib/sparql/emit-table.f). Acceptance: a union whose arms bind one variable as a constant of a shape and as that shape's column keeps one column; answers unchanged. Depends: none.
