---
title: Record memory by caller under --memory-profile
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T20:55:09.497697+01:00"
closed-at: "2026-12-11T07:19:37.939737+01:00"
---

Problem: Habu has no memory profiler (design /tmp/stuart/memprof-plan.md, slice 1). Acceptance: `hb --memory-profile FILE` records every successful map-anon, mmap, munmap, mremap, calloc, realloc and free with its caller chain into FILE, a file-backed shared mapping that survives SIGKILL; live asked bytes by word are exact for a program that takes and frees known sizes; without the flag each primitive pays its test of PROVIDED-XT:MEMORY-CELL (4 instructions a call on arm64), which the hook landed with. Depends: none. Claim: unassigned.
