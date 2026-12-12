---
title: "Bound a path chain's alone end by its keys"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T09:15:19.702794+01:00"
blocks:
  - habu-bound-a-path-59b779a2
---

Problem: where a nest of path EXISTS is answered as one chain from its key (ONCE+, src/lib/sparql/emit-fold.f) and the chain ends at a '+' object no other node names (ALONE?), the once group's end walk starts from every pair of the operand: on master the end's rest CTE reads all of the predicate's table whatever the outer rows (corpus a3), against Zen docs/design.md:39-41. Acceptance: such a chain reads only the pairs its outer keys reach (on a forest dataset whose other trees grow tenfold, every scan's actual rows stay the same), answers equal master's, no corpus statement worse. Depends: habu-bound-a-path-59b779a2 (its anchor of what the keys reach). Claim: unassigned.
