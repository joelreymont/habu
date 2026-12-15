---
title: Make a walk stamp cost a few instructions
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T12:06:52.705369+01:00"
---

Problem: TWALK-PASSED? and TWALK-PASS (src/core/checker.f, find by name) cost about 140 user instructions per check-and-stamp pair on the Zen load (measured by the root-needs lane: +50,500 pairs gave +7.18M instructions, /tmp/jb-rn2), although each reads or writes two cells; every stamped walk pays this per term it passes (e7f62aa2, b8ee03ca and the walks since). Acceptance: the pair's cost counted exactly (docs/debugging.md "Timing a change"), the cause found (TWALK-CELLS' address arithmetic, the call frames, T0 code for the words), and the pair brought down to its two cell reads and writes where the cause allows, with the Zen load's instructions falling; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
