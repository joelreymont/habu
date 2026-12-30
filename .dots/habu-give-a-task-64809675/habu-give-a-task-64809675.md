---
title: "Give a task's HEAP blocks back when it ends"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:23.552020+01:00"
---

Problem: on Linux HEAP is glibc's calloc, realloc and free (src/lib/heap.f:16-24, :101-113); glibc keeps each thread's arena after the thread ends and frees no arena, so memory freed by ended tasks stays: 57.5 MB after the joins of a 126-task reproducer, against 3.84 MB with HEAP's blocks from BLOCK-HEAP as on Wasm and Windows (heap.f:116-131); a top pad of 0 makes it 85.6 MB (hunt: /tmp/jerry-bugs/taskmem-hunt-out.md). Acceptance: on Linux HEAP takes from the task's block heap, an ended task leaves no HEAP memory behind (the reproducer at its floor), and no hot path runs slower than with glibc. Depends: its children. Claim: unassigned.
