---
title: Map no memory per SPARQL compile in steady state
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T09:14:52.850364+01:00"
---

Problem: every SPARQL parse maps and unmaps arena chunks (q1388: 8 mmap and 15 munmap at master; MAP src/lib/arena.f:142 through MEM:ALLOC-ALIGNED src/lib/memory.f:98, which maps oversize and trims), so a Zen server makes system calls per query; a fix that chose ALLOC-ALIGNED's form by a build-time [if] was wrong on a cross-build's host (the Windows cross-build crashed). Acceptance: a process compiling one query repeatedly makes no mmap or munmap after its first compile and keeps no fixed count of chunks; every cross-build runs. Depends: none.
