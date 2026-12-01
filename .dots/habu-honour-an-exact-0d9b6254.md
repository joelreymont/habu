---
title: Honour an exact DYNAMIC-BUFFER reservation
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T12:42:13.083741+01:00"
---

Problem: src/core/dynamic-storage.f CAPACITY answers max(need, 2 x old, 64), so every -RESERVE at least doubles even where the caller reserves a known final count, and a buffer never shrinks: Maki's wasm viewer holds its buffers' peaks doubled at rest (tim, /home/joel/.local/state/herdr-core/default/files/t16/tim-habu-growth-2026-12-01.md item 2). 132 -RESERVE calls in Zen, Tender and Maki may rely on amortized doubling. Acceptance: a caller that knows its final count gets that capacity, and incremental reservations stay amortized. Depends: none. Claim: unassigned.
