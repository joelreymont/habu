---
title: Find the enclosing steps level in constant time
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:16:17.280525+01:00"
---

Problem: IN-STEPS? (src/lib/sparql/emit-plan.f:1056) reads the whole PLAN-LEVELS stack whenever no steps level encloses the compile; called per branch and per COLUMNS-IN, its cost grows with nesting depth (np3: 117 per n^2 instructions in a nested sub-SELECT chain). Acceptance: IN-STEPS? costs the same at any depth; SQL unchanged. Depends: none. Claim: unassigned.
