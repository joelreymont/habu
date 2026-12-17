---
title: "Grow the checker's self-copying stores by remap"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T20:34:53.854352+01:00"
---

Problem: TERM-NAME-GROW (near :2457; a name may lie in the old pool), render.f SEEN-GROW, requires.f GROW-CELLS, include.f ENTRY-GROW and rejection.f ROOM-GROW each map, copy and unmap outside ARENA-BYTES-GROW, so each holds two copies while it grows. Acceptance: each grows without a second copy where the target's mremap moves pages (a name in the old pool rebased; TV-GROW keeps its planes in one mapping, which a mint addresses from one base by the plane stride); the 9351 programs identical; the Zen load's peak RSS and instructions no higher. Depends: habu-grow-a-checker-7f38d477.
