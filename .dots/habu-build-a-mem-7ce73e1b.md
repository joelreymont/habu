---
title: Build a memory profiler
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T20:24:07.598546+01:00"
---

Problem: Habu has no way to say what a program's memory is for; Tender's fetcher-check test takes 2 GB and nobody can say what the check's sandboxed hb holds or why (Joel, 2026-12-10: 'the right approach is to use a memory profiler ... we have one in habu or you build one'). Acceptance: a Habu profiler reports, for a program run under it, its peak and live memory by allocating word with its callers, plus the fixed parts (engine image, dictionary, stacks, mapped files), in a form a person reads; forth.md's profiling heading names it; run on Tender's fetcher check it says what each part of the check's memory is for. Depends: none. Claim: agent=stuart (design).
