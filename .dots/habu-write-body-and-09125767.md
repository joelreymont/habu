---
title: Write body and tree pages in runs
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:59:21.228030+01:00"
---

Problem (carl, Zen import): db.f writes one lseek and write per 512-byte page; writing contiguous pages in runs saves up to ~160 s of a full import (/tmp/carl-habu-speed.md item 3), checksums staying. Acceptance: contiguous pages written in one call, durability and failure recovery unchanged, measured on carl's rig. The buffer for it is there (RUN, FLUSH-RUN, src/lib/db.f, 4,120 bytes a handle), but WRITE-SEALED flushes it after each page, so it holds one page at most and costs a copy; on branch smaller, where a long body is one write of up to 4 KiB, it is gone. Finish the runs for tree pages too, or drop the buffer. Depends: the mapped spill's landing. Claim: unassigned.
