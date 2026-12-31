---
title: Join a kept cell with a stale one as stale
status: closed
priority: 2
issue-type: task
created-at: "2026-12-31T13:58:37.125661+01:00"
closed-at: "2026-12-31T14:12:16.425885+01:00"
---

Problem: src/core/checker.f ROW-JOIN-PREP rejects the join of a cell one path kept with the same cell a catch left stale on the other as E-STALE-READ, though nothing read it, while JOIN-TAIL joins such a row tail as stale. So check.f --verify-only rejects at the then a word hb --load accepts (a dying body left to the run in one arm, a throwing one in the other), and a recursive word with a real stale read is told of the then instead of its read (src/core/check-walk.f CHECK). Acceptance: such a join is stale and rejected only where the cell is read, at a loop's head too (E-LOOP-CARRIED); both cases above show it by a test; CHECK's comment drops its last sentence. Depends: none. Claim: unassigned.
