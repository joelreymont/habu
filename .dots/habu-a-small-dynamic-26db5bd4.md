---
title: A small DYNAMIC-BUFFER costs a whole page
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T06:34:38.430507+01:00"
---

Problem: Maki (tim): each DYNAMIC-BUFFER is its own mapping, a whole 64 KiB page on Wasm; Maki's viewer maps 14.5 MB for 9.7 MB of capacity. Acceptance: a buffer costs about what it holds on every target, with one allocator; engine fixpoint, size and warm-equals-cold hold. Depends: none.
