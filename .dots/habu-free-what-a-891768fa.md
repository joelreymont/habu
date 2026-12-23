---
title: "Unmap the build space pool's chunks when a piece ends"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T21:02:59.738537+01:00"
---

Problem: the build space's arena pool (its own copy of src/core/arena-pages.f's CHUNK, CHUNK-AT, POOL-LISTS, all scratch) maps a fresh 128 KiB chunk for each piece whose top level takes from it, and RESET-SCRATCH (src/habu/linker.f, from PIECE+) zeroes those cells after the piece while the pool never unmaps (arena-pages.f:7-8). Measured on master: 3 chunks per engine build (checker.f, type-family.f, the end file), 2 per program build, about 84 KiB resident and 384 KiB of address space, not growing with declaring pieces; no cell that outlives a piece names that memory (scan). A long-lived hb that builds again and again keeps them per build. Acceptance: the chunks a piece takes are unmapped when the piece ends; repeated builds in one hb map no growing number of chunks; warm and cold builds' bytes unchanged. Depends: a design for how the linker reaches the space pool's chain (a header cell is a new public name for Joel). Claim: unassigned.
