---
title: Commit a Windows heap region by need
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T16:27:53.649867+01:00"
---

Problem: src/lib/block-heap.f:67 and :223-227 map REGION-BYTES (1 MiB) through map-anon on a heap's first take, which commits it on Windows, so every Windows task that takes one heap block commits 1 MiB. Acceptance: a Windows task that takes one small heap block commits a page group, not 1 MiB. Depends: none. Claim: unassigned.
