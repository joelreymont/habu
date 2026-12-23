---
title: "Keep a store's change block between transactions"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T10:17:14.099363+01:00"
---

Problem: once the mapped spill lands (habu-drop-db-s-bf38ddb0), a transaction of 129 to 4,096 changed pages takes its heap block at 128 KiB or more, which glibc gives as its own mmap and munmap (src/os/linux/elf.f:186-188), so each such transaction maps and unmaps fresh pages: 100 aborted 100-PUT transactions made 100 mmap(135168) and 100 munmap (/tmp/jerry-mapF/logs/st-new-h.win). Joel: "memory allocations on the hot path are smells to be eliminated". Acceptance: the handle keeps its block between transactions and frees it when it drops its data; repeated such transactions on one handle make no mmap or munmap, by strace in a test; TxUnwind.Pages in lean-habu models the kept block and DISCARD is generated from it. Depends: habu-drop-db-s-bf38ddb0. Claim: unassigned.
