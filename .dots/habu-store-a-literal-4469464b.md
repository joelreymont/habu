---
title: Store a literal zero from the zero register on arm64
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T02:36:06.038773+01:00"
---

Problem: tier 0 on arm64 stores a literal 0 by loading it into a register first (mov #0, then str), where str xzr stores it in one instruction; TV-MINT's 12 stores each pay it (change ontpwqny), and every word that clears a cell does the same. Acceptance: arm64 stores a literal 0 (and the same for stp pairs if emitted) from xzr; x86-64 and Wasm unchanged; the 9351 programs identical; stage 3 = stage 4; the Zen load's instructions lower. Depends: none.
