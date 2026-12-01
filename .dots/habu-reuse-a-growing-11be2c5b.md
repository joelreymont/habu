---
title: "Reuse a growing buffer's freed pages on Wasm"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T15:49:42.079998+01:00"
---

Problem: tim measured Maki's viewer.wasm at rest (/home/joel/.local/state/herdr-core/default/files/t16/tim-hwmem3-2026-12-01.md): 27 free pages in runs of 15, 9, 1, 1, 1 that no later growth can use, because a buffer that doubles frees its old block while asking for one larger than every free run, so memory grows past it (15 of 22 growths were 16 pages or more). Acceptance: on Wasm a DYNAMIC-BUFFER that grows by doubling to N bytes grows module memory by about N, not by the sum of its sizes: the growth extends the block in place into an adjacent free run or the memory's end where it can, and natively the same growth remaps without a copy where the OS can; a test shows module pages after growing one buffer to 8 MiB, and the viewer's at-rest free runs no longer hold stranded predecessor blocks. Depends: none.
