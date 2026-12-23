---
title: Make fewer frames on paths that never use them
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T21:37:12.269589+01:00"
---

Problem: the Zen load makes 211.6M tier-0 frames whose prologues and epilogues run 1.02G instructions (8.5%): by maker, a call 93.5M, a held cell at a structure opener (FRAME-FIRST) 31.1M, WRITES 24.4M, the walk's use rule before a loop 19.8M, a slot bind into a vreg holding another cell 16.0M, execute 11.8M, a replayed if while held 9.4M (measurement /tmp/jb-framemaker/out, method /tmp/jb-framemaker/instrument.diff). At least 19.6M frames of the top sites end without a call: CHECK:T-UNSTALE 5.37M of 5.82M (frame made before a BEGIN loop for a call 92% of entries never make), CHECK:UREC-SAVE 1.82M of 1.96M, and PLACE-OF, XO-MATCH, VEC:ENSURE-N, CWORK:WORK, TOKFOLD, FLOW-ENTRY, SCHEMA-TAG@, NORET-FACT, REQUIRE-PATH=, SPELL-TABLE-ID, E-I-RV. Acceptance: a settled design, then frames on paths that never use them cut at their cause, arm64 first with x86-64 and Wasm byte-identical; the 9351 programs identical; the Zen load's instructions lower and cycles not higher. Depends: none.

Next (cause traced in /tmp/jerry-bugs/cyclewhy: the compiler's added work, not the code lane 2 emits): HELD-SCOPE returns at once when no cell is HELD; KEPT-FORGET runs only when an open structure opened without the frame keeps a held fact; then measure code against compiler work by cross-building master's source with the lane's engine, and placement with a 4-byte pad at lane 2's first changed word.

Shapes that make a frame on a path that calls nothing (review of mzvxlxpo 2026-12-23, master the same): `dup 0< if KEPT else exit then KEPT 1+` and `dup 0< if KEPT then dup 0= if exit then KEPT 1+` (the exit path runs stp/ldp); `dup 0< if KEPT then {: x :} x 1+` (the locals group counts as a use on every path though its bind leaves the cell HELD).
