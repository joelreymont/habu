---
title: "Keep a variable's address in a register within a word"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T03:45:48.489928+01:00"
---

Problem: tier 0 on arm64 loads a variable's address (mov/movk or a literal-pool ldr) before every use, so a word that reads TI, TBLEN and TBASE in a loop reloads each address on every iteration; CHECK-SCAN-WALK's inline blank test is about 15 instructions where the compare itself is three (change wmpryrkz, master 7a096a0d+). Acceptance: within a word, an address already in a register is reused while that register holds it (the emitter's cache of cells extended to addresses), arm64 first; the 9351 programs identical; stage 3 = stage 4; the Zen load's instructions lower. Depends: none.
