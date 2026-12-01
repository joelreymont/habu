---
title: "Reuse a growing buffer's freed pages on Wasm"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T15:49:42.079998+01:00"
---

Problem: tim's at-rest measurement of Maki's viewer.wasm (/home/joel/.local/state/herdr-core/default/files/t16/tim-hwmem3-2026-12-01.md) found 27 free pages in runs of 15, 9, 1, 1, 1 pages, and 15 of 22 growths of 16 pages or more: a DYNAMIC-BUFFER of 64 KiB or more that doubles left its predecessors' runs stranded. Acceptance: measured as in that file, on a Habu whose GROW resizes a mapped buffer through mremap, the viewer's at-rest free runs hold no stranded predecessor of a live buffer. Depends: an install of that Habu.
