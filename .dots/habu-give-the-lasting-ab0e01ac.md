---
title: Give the lasting allocator a block on a miss
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T04:54:36.153630+01:00"
---

Problem: REUSE-ALLOC (src/lib/sparql/region.f ~:205-221) takes a fill block only from the spare list; once its block runs out with no CHUNK-BYTES spare, every later request goes to the backing arena one by one, so a compile's cost turns on whether a spare happened to exist (bindc505 +294,107 instructions from 8 bytes more per syntax record; /home/joel/carl-briefs/zen-load/sizehunt-report.txt). Acceptance: a miss takes a block of its own; no corpus case slower than master; SQL and peaks unchanged or lower. Depends: none.
