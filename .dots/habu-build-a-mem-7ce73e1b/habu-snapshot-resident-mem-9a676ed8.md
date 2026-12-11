---
title: Snapshot resident memory into the profile
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T20:55:09.512498+01:00"
closed-at: "2026-12-11T07:19:37.258043+01:00"
blocks:
  - habu-record-mem-by-950142f9
---

Problem: the memory profiler's records (slice 1) give asked bytes, not what the kernel holds (design /tmp/stuart/memprof-plan.md, slice 2). Acceptance: snapshots from /proc/self/smaps and pagemap at exit and at each 9/8 growth of live asked bytes write resident bytes per caller node and containers that tile Rss exactly (image, code region's dictionary and code bands, DATA window, stack, files, heap, recorded anonymous memory by word, the checker's named tables by owned resident pages, unrecorded anonymous memory, the profile itself), the peak and last kept. Depends: slice 1. Claim: unassigned.
