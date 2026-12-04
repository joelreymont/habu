---
title: Make a tier-0 call cost what its lines cost inline
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T23:25:16.692425+01:00"
---

Problem: tier 0 passes every argument and result of a call through the data stack in memory and clears its register cache across the call (src/habu/t0.f:452 SPILL-ALL, :1559 DO-CALL, :936 BIND-CELLS, :2818 FINISH's results at ;, src/habu/t0-emit.f:560 EMIT-CALL CACHE-CLEAR). A word with data-dependent branches is never a copy word (t0.f:2327, the COPY WORDS header), so its call costs 1.4-3.7 ns more than its lines inline on spark (FMATH:ATAN2 192 ns inline against 201 ns with three lines moved into one word). Passing top cells in registers across calls is HR1, the private register ABI, which Joel parked (dot habu-optimization-73d71564). Acceptance: a small word with if/else/then and calls costs within noise of its lines written inline on arm64 and x86-64, measured; engine and consumer binary sizes measured before and after. Depends: none. Claim: unassigned.
