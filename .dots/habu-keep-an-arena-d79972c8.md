---
title: "Map each chunk a compile needs once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.950172+01:00"
---

Problem: a SPARQL compile maps and unmaps 3.5-38 chunks (src/lib/arena.f MAP-IN, ALLOC-ALIGNED in src/lib/memory.f), munmap 1.7-6.6% of its time (/home/joel/carl-briefs/zen-load/compile-hunt3-table.txt). In star60, chain150, uni240 and bindc505 no arena is cut and grown again in its own chain, so a chunk kept at a CUT for the same arena's next GROW is never taken (counts: /tmp/carl-arh1/counts). Which calls the maps and unmaps come from (ALLOC-ALIGNED's realignment, GROW, ALONE, NEW-IN, CUT, RELEASE) is not counted. Acceptance: every mmap and munmap of a compile attributed to its cause on those shapes and the Zen corpus's heaviest statements; each one no chunk the compile needs requires is gone, with no byte lasting to the peak beyond one chunk; compile peaks not up. Depends: none.
