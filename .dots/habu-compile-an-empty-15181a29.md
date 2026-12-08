---
title: Compile an empty or exiting MATCH arm without a dead branch
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T20:07:08.141213+01:00"
---

Problem: T0 (src/habu/t0.f) lowers a niche MATCH whose first arm is empty to cmp; b.ne some; b join where cmp; b.eq join does (4 bytes per MATCH: block-heap REMOVE +12), and after an arm or IF part that ends in exit, and after again, it emits a branch or epilogue that never runs (block-heap PUT-CHAIN +20, SETTLE +16; /tmp/jerry-kai/bheap2/sizes.txt). A nullable read must cost no more than the null test it replaces. Acceptance: a MATCH nullable with an empty none arm compiles to no more instructions than NULL-PTR <> if ... then; no instruction follows an exit or again within the same arm. Depends: Lower a niche MATCH to a zero test (change sosqnumy). Claim: unassigned.
