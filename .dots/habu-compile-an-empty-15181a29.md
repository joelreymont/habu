---
title: Compile an empty MATCH arm without a dead branch
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T20:07:08.141213+01:00"
---

Problem: T0 (src/habu/t0.f) lowers a niche MATCH whose first arm is empty to cmp; b.ne some; b join where cmp; b.eq join does (4 bytes per MATCH: block-heap REMOVE +12). A nullable read must cost no more than the null test it replaces. Acceptance: a MATCH nullable with an empty none arm compiles to no more instructions than NULL-PTR <> if ... then. Depends: none. Claim: unassigned.
