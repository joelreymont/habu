---
title: Make BLOCK-HEAP as fast as libc
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.516948+01:00"
---

Problem: a 64-byte take/free pair through src/core/block-heap.f costs 66 ns on spark against libc's 35 (tools/code-bench.f, heap row): every size, the smallest included, goes through the two-level lists. Four tasks already cost per step what one does. Acceptance: each heap keeps a bin of freed blocks per small size, as spec/BlockHeap.tla models; the pair costs no more than libc's, measured with tools/code-bench.f on arm64 and x86-64. Depends: none. Claim: unassigned.
