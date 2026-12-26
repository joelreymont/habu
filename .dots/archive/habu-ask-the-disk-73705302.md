---
title: "Ask the disk for a scan's next pages together"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T06:40:40.054187+01:00"
closed-at: "2026-12-26T17:11:03.936702+01:00"
---

Problem: a first read of a committed page that is not in the OS page cache waits for the disk alone: READ-SEALED (src/lib/db.f:1121) reads its 512 bytes with one blocking pread and the kernel reads no further. Zen's queries are point lookups (ranges=0), not range scans: classify-page-17 makes 195,477 first-touch reads on 68,795 distinct 4 KiB pages, 80% of consecutive reads more than 4 MB apart, but those pages lie in 14,166 aligned 128 KiB blocks (design /tmp/jerry-bugs/design-readahead-out.md; carl /tmp/carl-jerry-1224.md item 2). Acceptance: a first read whose page would wait asks the disk for the aligned 128 KiB block around it, then reads as today; a first read from memory makes the same one system call as today; marked pages, the served store, macOS and Windows unchanged; classify-page-17 from a cold store timed before and after. Joel 2026-12-24 named the two OS-FILE words: PREAD-NOWAIT (a positioned read that answers only bytes already in memory) and PREFETCH-HINT (asks the kernel to start reading a range). Joel 2026-12-24 named FS-ABI:IOVEC-OFF: the per-task offset of PREAD-NOWAIT's struct iovec in fs.f's band, so the probe allocates nothing per call. Depends: none. Claim: unassigned.
