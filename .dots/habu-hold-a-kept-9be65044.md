---
title: "Hold a kept EXISTS's union where holding pays"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T22:33:04.804353+01:00"
---

Problem: unrowt-open reads 12.4M rows plain (3.4 s) and times out on grown unless its union in a kept EXISTS is held and looked up per row (18k rows, 39 ms; grown 229 ms); holding every union (HELD-KIND?, src/lib/sparql/emit-fold.f) loses on RV2-u-f106-140 (11k to 6.5M rows: the held union is ranked after a read with no index), unopen3-rowt and ungiven-1. Acceptance: unrowt-open reads at most 20k rows on carl_wsjj_plain; no corpus record reads more rows or runs more than 1.10x master's instructions on grown. Depends: habu-look-a-group-845f8e4d. Claim: unassigned.
