---
title: Fold shifts and index loads in T0 code
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T12:59:40.603528+01:00"
---

Problem: T0 (src/habu/t0.f) emits lsr #4; lsl #1; lsl #3 for PAY 2 * cells without folding the shifts, a mov per dup, and an add then a load where a register-offset load would do; about 5 of the 17-22 instructions each walk-stamp site costs come from this (found by the walk-stamp lane, /tmp/jb-stamp disassembly, commit 3c4f9d66 'Lay out walk stamps so T0 copies them inline'), and every word of this shape across the checker pays it. Acceptance: the Zen load's instructions counted against master before and after (docs/debugging.md "Timing a change"); T0 folds adjacent shifts, drops the dup mov where the value stays in a register, and uses register-offset loads and stores where the address is base plus scaled index, if the Zen load falls; stage 3 = stage 4; every verdict and message unchanged on the 9351 programs; the suite passes. Depends: none.
