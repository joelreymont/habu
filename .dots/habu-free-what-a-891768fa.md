---
title: "Free what a build piece takes from the build space's pool"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T21:02:59.738537+01:00"
---

Problem: a compiled build piece that runs a declaration's host code takes stores from the build space's arena pool (SLOT-BASES, SLOT-CAPS, SPAN-LEN in src/core/generated-declaration.f:43-45; SEEN-P :528; TDECL-SEEN-A/U src/core/sumtype.f:374-383); RESET-SCRATCH (src/habu/linker.f:2849, from PIECE+ :2931) zeroes the cells that name them, and the pool never unmaps a chunk (src/core/arena-pages.f:7-8), so each such piece leaves its blocks or a whole 128 KiB chunk mapped until the build exits. Unmeasured. Acceptance: the memory a piece takes from the pool ends with the piece, shown by a build whose mapped pool chunks do not grow with the number of declaring pieces; no cell that outlives a piece names that memory. Depends: none. Claim: unassigned.
