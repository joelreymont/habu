---
title: "Record a branch's cell facts after its landing"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T04:58:49.268486+01:00"
---

Problem: src/habu/t0.f DO-ENDOF runs ARM-END (CACHE-MEET, CACHE-KEEP into the case entry) before LAND, whose SPILL-ALL/ADD-OFF can write a vreg in place when the integer pool is saturated; WRITES drops the fact from CACHED but the kept copy still has it, so DO-ENDCASE's ARRIVE trusts a vreg that now holds something else. On the installed engine a case arm ending in `x 8 +` with 14 live locals makes a later `x` read 1119 instead of 1111 (review of change krrmkrtrtylt). Acceptance: every place a path's facts are recorded for a join holds that path's facts where it leaves, after its last vreg write; the reproducer gives the right value; a tier-0 test that fails on master passes; the 9351 programs identical. Depends: none.
