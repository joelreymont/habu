---
title: The linker reads the clock through epoch-ns
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T22:15:10.961712+01:00"
---

Problem: src/habu/linker.f:279-303 defines NOW twice, per OS, through FFI (clock_gettime, GetSystemTimePreciseAsFileTime), duplicating the engine primitive epoch-ns (src/habu/prims.f:578). Acceptance: the linker's NOW words and their FFI are gone; COMPILED-TIME uses epoch-ns; a second-generation engine builds, a warm rebuild is byte-identical, suite file-objects passes. Depends: none. Claim: unassigned.
