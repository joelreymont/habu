---
title: "Take Linux HEAP blocks from the task's block heap"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:23.602938+01:00"
closed-at: "2027-01-01T07:16:38.173325+01:00"
---

Problem: the switch itself (heap.f:16-24, :101-113 onto heap.f:116-131's path), with HEAP's Linux madvise and mincore tail zeroing (heap.f:27-95), the memory profiler's events (it hooks the calloc and realloc rows: rows.f:832-835, :903-904, habu1.f:2152-2153, :4398-4399, memory-profiler.f:1105-1113) and src/os/linux/elf.f HEAP-TRIM-BYTES following it, and the checks that read HEAP as glibc's malloc moving with it: src/lib/fs-mutate-test.f:2404-2421 (mallinfo2) and tools/code-bench.f:603-611 (LIBC-PAIRS). heap.f's header states that no block crosses between HEAP and C's allocator: HEAP's calloc, realloc and free are its own private primitives (prims.f:579-581) and no FUNCTION: binds libc's allocator. Acceptance: the parent's. Depends: habu-grow-a-mapped-26c48f3a. Claim: unassigned.
