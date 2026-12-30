---
title: "Take Linux HEAP blocks from the task's block heap"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:23.602938+01:00"
blocks:
  - habu-zero-block-heap-dd32acf8
  - habu-grow-a-mapped-26c48f3a
  - habu-list-the-blocks-cb11efb9
---

Problem: the switch itself (heap.f:16-24, :101-113 onto heap.f:116-131's path), with HEAP's Linux madvise and mincore tail zeroing (heap.f:27-95), the memory profiler's events and src/os/linux/elf.f HEAP-TRIM-BYTES following it. Acceptance: the parent's. Depends: habu-zero-block-heap-dd32acf8 habu-grow-a-mapped-26c48f3a habu-list-the-blocks-cb11efb9. Claim: unassigned.
