---
title: "Measure what T0's locals cost on an early exit"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T17:24:28.461359+01:00"
---

Problem: TVK-LOWER-TO takes 56 user instructions per call even when it returns at once (equal kinds, every one of 1,218 calls on syn-0), and RV-TAKE's younger-or-older test about 53, for a few loads and a compare (found by the empty-stack lane, /tmp/jb-empty2, commit b98fde6a); the gap looks like T0's cost of binding locals and making calls, which every word with a locals group pays. Acceptance: on the Zen load, the instructions spent binding and releasing locals and in call frames, counted exactly against the work of the words' bodies (docs/debugging.md "Timing a change", disassembly of TVK-LOWER-TO and RV-TAKE from bin/hb.map); if it is 1% or more, T0 is changed at the cause (locals in registers where they fit, no frame for a word that calls nothing), with stage 3 = stage 4, every program unchanged on the 9351 and the full suite passing; else this dot closes with the number. Depends: none.
