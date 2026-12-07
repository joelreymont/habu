---
title: "Read a value's text once per row"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:26:59.101217+01:00"
---

Problem: where a union column's string is used several times in a SELECT or ORDER BY, src/lib/sparql/emit-expression.f STR-SPREAD+ writes the whole per-source ladder at each use, and STR-LEAF+ builds the term's jsonb only to read its value back; Zen corpus query 1627 repeats an 8-way ladder 17 times and spends about a third of its execution there. Acceptance: such a string is computed once per row, from the source's own column where one holds it, and an expression used in one branch is computed in that branch only; 1627's answer unchanged; no Zen corpus query slower. Depends: none.
