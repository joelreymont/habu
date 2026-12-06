---
title: "Grow a compile's vectors without old copies"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:19:11.751275+01:00"
---

Problem: a vector in a compile's arena that grows leaves its old blocks until the statement ends: a group's items (PUSH-ITEM, src/lib/sparql/emit-candidate.f) 20,160 bytes at emit-test's opt-nested k=120, clause columns and conditions (CLAUSE-COL, +LISTED, emit-plan.f) 22,080, a scope's first list (SCOPE-FIRST, emit-table.f) 12,480, the plan's levels (PUSH-LEVEL, emit-plan.f) 12,192, and the interns tables (RESIZE, syntax.f) 24,192 at counts k=480; 68,544 bytes, 7% of opt-nested's 983,040 peak; and +EVALUATED (emit-alias.f) swaps a relation's bindings for an ALIASED copy with no spare room, so later BINDs grow it again. Acceptance: a vector whose final count is known when it is made is made that size; the interns tables and the rest leave no old block, or a measured bound per statement says why one stays. Depends: none. Claim: unassigned.
