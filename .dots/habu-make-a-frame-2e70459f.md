---
title: Make a frame only on paths that call on x86-64
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T23:20:31.849681+01:00"
---

Problem: once arm64 shrink-wraps (habu-make-a-frame-5f30d6bf), x86-64's tier 0 still makes a word's frame at entry, and its profiler and memory profiler read a unit's record state from its first bytes (src/habu/profiler.f near :216-285, memory-profiler.f near :389-406). Acceptance: x86-64 shrink-wraps as arm64 does (lea rsp for frame moves), its profilers and test/x86-64-frame-census.f read the record state at a pc by walking the unit's code; the suite passes on an x86-64 host. Depends: an x86-64 host; Joel 2026-12-16 (interview): x86-64 work waits while pulsar is unreachable.
