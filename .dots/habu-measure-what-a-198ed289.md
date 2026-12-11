---
title: Measure what a nested OPTIONAL chain costs the planner
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T03:24:25.506417+01:00"
---

Problem: a nested OPTIONAL chain (OPTIONAL { ... OPTIONAL { ... } }) compiles each group into its own derived table, innermost first (src/lib/sparql/emit-fold.f FOLD-UNFOLDED, FOLD-TRIPLE), and fences past the join window apply only to OPTIONALs joined at a level, so how its plan memory grows with depth is unmeasured; sibling OPTIONALs grew with the square of their count (889 MB at 113) before fences. Acceptance: plan KB of the opt and opt-nested chains at depths 16, 32, 64, 120 (m.sh, KB-ON); if it grows faster than linearly, the chain is written so it grows linearly, with equal answers on uf10 and the W3C OPTIONAL cases passing. Depends: none. Claim: unassigned.
