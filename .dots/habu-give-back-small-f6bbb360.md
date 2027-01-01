---
title: Give back small blocks another task freed
status: open
priority: 3
issue-type: task
created-at: "2027-01-01T16:36:54.219440+01:00"
---

Problem: blocks under 64 KiB that another task frees stay with their owner while it waits (REMOTE in src/core/block-heap.f): 20 of 50 KB freed by the main task left 1,046,976 bytes where glibc left 90,624. Acceptance: a waiting task holds no more than 64 KiB of what others freed of it; spec/BlockHeap.tla gains the step and TLC checks it. Depends: none. Claim: unassigned.
