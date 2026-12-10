---
title: Record memory by caller under --memory-profile
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T20:55:09.497697+01:00"
---

Problem: Habu has no memory profiler (design /tmp/stuart/memprof-plan.md, slice 1). Acceptance: `hb --memory-profile FILE` records every successful map-anon, mmap, munmap, mremap, calloc, realloc and free with its caller chain into FILE, a file-backed shared mapping that survives SIGKILL; live asked bytes by word are exact for a program that takes and frees known sizes; without the flag each primitive pays one load and one branch. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/memprof-1.
