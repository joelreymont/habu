---
title: Read a VALUES cell directly
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:53:53.710294+01:00"
---

Problem: ROW-CELL (src/lib/sparql/emit-binding.f:1588) walks k list cells to reach column k, and UNDEF-AT? (emit-narrow.f:315), ALL-CELLS? (emit-binding.f:1594), COLUMN-KEYS (emit-item.f:1489) and COLUMN-TERMS (emit-triple.f:1110) call it per row per column, so a VALUES block costs rows times width squared (q953: 744 ROW-CELL PART@ calls, 8 per distinct; hunt rd7). Acceptance: a row's list cells are consecutive nodes in column order, built so by the parser (ROW-VALUES, pattern.f:620, and VALUES-ROW's single form), and ROW-CELL reads cell k with one PART@; statements identical; no case's instructions up. Depends: none.
