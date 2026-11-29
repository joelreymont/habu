---
title: Make the built-in profiler the profiling tool
status: open
priority: 2
issue-type: task
created-at: "2026-10-23T18:50:08.039225+03:00"
---

Joel (2026-10-23): profiling stays built in, so any platform Habu runs on can be profiled without external tools; no DWARF work for this. src/habu/profiler.f samples per word with callers on arm64 and x86-64. Gaps: (1) no per-instruction counts inside a word: add a per-pc histogram for chosen words and print it beside the native disassembly; (2) words compiled after prof-on land in the defer column: the index must take definitions published while sampling. Acceptance: on ARM64 and x86-64, a workload that defines its own words reports them by name with per-instruction counts for a named word; suite tests on both. Claim: unassigned.
