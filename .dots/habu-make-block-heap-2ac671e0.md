---
title: Make BLOCK-HEAP as fast as libc
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.516948+01:00"
---

Problem: src/core/block-heap.f is 4x slower than libc through the FFI (133 vs 35 ns per 64-byte take/free): spin lock through the atomic-cas kernel call (:60-61, 18%), LOG2 (:67) and LOWEST (:70) one bit per step, accessors as calls (:72-77). Under tasks it collapses: 20M take/free steps over four tasks took 4.4-5.4 s wall and 14 s CPU, libc 0.5 s and 0.9 s (spark). Used by Wasm, Windows and DYNAMIC-STORAGE. Acceptance: inlined count-leading/trailing-zeros and compare-and-swap; take/free pair measured before/after on arm64 and x86-64. Four tasks take no more CPU per step than one. Depends: none. Claim: unassigned.
