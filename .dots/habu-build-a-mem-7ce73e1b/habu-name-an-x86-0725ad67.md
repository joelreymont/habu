---
title: Name an x86-64 heap take by its allocating word
status: closed
priority: 2
issue-type: task
created-at: "2026-12-11T00:00:38.309725+01:00"
closed-at: "2026-12-11T08:27:53.595816+01:00"
---

Problem: under --memory-profile on x86-64, a heap take's caller chain starts with no word (the libc row's return address is not the calling word's), so its leaf comes from the stack scan and can be a stale return address (src/habu/memory-profiler.f header); on arm64 the leaf is exact. Acceptance: on x86-64 a heap take's leaf is the word that called the allocator, exact as on arm64 (the hook gets the calling word's return address for the libc rows), shown by test/memory-profile.f's leaf checks run on pulsar. Depends: none. Claim: unassigned.
