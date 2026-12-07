---
title: Write an unbound native column as a typed NULL
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:22:52.822706+01:00"
blocks:
  - habu-order-a-union-2386f2d7
---

Problem: a union branch that does not bind a native column writes in(NULL::jsonb) (src/lib/sparql/emit-table.f +NULL), which costs about 24 us each to plan where a typed NULL costs under 0.1: a union of 240 constants took 2,955 ms to plan with them against 69. For that cost alone a union column of constants only, and a spread, turn into terms past a branch that does not bind them. Acceptance: a shape that states its type writes NULL of that type; such columns stay native past an unbound branch where planning is then no slower; answers unchanged. Depends: 2386f2d7.
