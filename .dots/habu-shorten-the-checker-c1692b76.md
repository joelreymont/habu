---
title: "Resolve a row term in fewer instructions"
status: open
priority: 3
issue-type: task
created-at: "2026-12-03T19:43:13.408814+01:00"
---

Problem: R-RES and T-RES (src/core/checker.f) are the checker's largest self cost (R-RES 29.8M calls, T-RES 18.7M on the Zen load, master d668a98a): R-RES tests R-PLACE before S-ROW, so every row-variable call pays a useless test, and its one-link settle spends 10 instructions on `= over = or 0=` and tests S-ROW twice; T-RES has the same shape. Fewer passes were measured against: a kept answer costs about one call on rows of 0 to 2 entries, and fusing passes saves 0.14-0.3%. Acceptance: row-variable paths test their tag first and the one-link settle branches (path lengths from disassembly: unbound 18 -> about 15, one link 29 -> about 23, one link to an unbound var 40 -> about 28), compression and trail entries unchanged; the 9351 programs identical; the Zen load's instructions lower and cycles no higher. Depends: none.
