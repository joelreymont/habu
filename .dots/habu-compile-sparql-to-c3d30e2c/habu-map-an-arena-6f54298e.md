---
title: Map an arena block alone at its size
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T23:19:56.381458+01:00"
closed-at: "2026-11-30T23:26:29.078920+01:00"
---

Problem: src/lib/arena.f ALONE puts its 24 B chunk record inside the block it maps, so a 49,152 B request maps 65,536 B and a 65,536 B one 81,920 B; CUT-NEWEST zeroes every chunk a CUT drops though only the one kept is reused. Acceptance: a block alone maps its request rounded up to whole granules; a CUT zeroes only the chunk it keeps; arena-test and emit-test pass. Depends: none.
