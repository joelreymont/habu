---
title: "Name the callers of a build's FFI calls in a profile"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:18:38.376358+01:00"
---

Problem: a build profile charges an FFI call's samples to FFI:ffi-call-k with no caller named, for two causes. (1) src/habu/profiler.f records one edge per sample, from the sampled word to the first word the walk names (:967-975), and every FUNCTION: word calls through the shared FFI:CALL-k (src/lib/ffi-abi.f:716-724), so the edge is always ffi-call-k <- CALL-k and the FUNCTION: word and its callers get no edge. (2) The conservative scan of every stack cell takes stale code-shaped cells before the real frames: an unwritten slot in libc's frame, and BCB-ENTER's reserved x20 slot (src/habu/habu1.f:2020-2045), both holding FN-LOOKUP / ERR-RESTORE from a first call's symbol lookup; a cell holding a word's start names the word before it (profiler.f:952). Reproducer: /tmp/jerry-kai/ffiprof/repro.f and its gdb dumps. Acceptance: in a build profile, an FFI call's samples are charged to the Habu word that made the call, through its callers, with every adjacent pair of the walk an edge; on arm64 no stale cell takes a sample. Depends: none. Claim: unassigned.
