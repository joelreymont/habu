---
title: "Write the profiler's control side in Habu"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-29T05:45:56.572111+01:00"
closed-at: "2026-11-29T13:44:05.716491+01:00"
---

Problem: prof-on, prof-off, prof-reset, the report and JSON, the index and sort, and the rewind sync exist twice in machine code (src/habu/prof.f, src/habu/prof-x64.f), and each cp!/ndict! lowering runs a whole-profile sync (about 0.76 ms each), so a profiled library load runs about five times slower. Acceptance: the control side is typed Habu used by both machines through the per-machine pieces; each of the two rewind helpers calls REWIND through REWIND-CELL (skipping a zero cell) in place of today's trim and reclaim twins; REWIND returns at once when nothing in the reclaimed range is deferred or indexed; test/prof-index.f and test/prof-rewind.f pass on both machines; a profiled library load's wall time is within a tenth of its unprofiled time. Depends: the per-machine pieces. Claim: unassigned.
