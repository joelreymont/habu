---
title: "Keep an arena's chunk across a cut and the next bump"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.950172+01:00"
---

Problem: a SPARQL compile maps and unmaps 3.5-38 chunks (ARENA:CHOP -> DROP-NEWEST, ALLOC-ALIGNED in src/lib/arena.f), munmap 1.7-6.6% of its time (/home/joel/carl-briefs/zen-load/compile-hunt3-table.txt). Acceptance: an arena that is cut and grown again in one compile reuses its chunk instead of a munmap/mmap pair, with no byte lasting to the peak beyond one chunk; compile peaks not up. Depends: none.
