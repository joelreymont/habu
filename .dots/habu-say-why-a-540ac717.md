---
title: Say why a file that is not regular cannot be read
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T12:02:03.456414+01:00"
---

Problem: src/lib/fs.f OPEN-SIZED calls FSTAT-FAIL with cause 0 for a descriptor that is not a regular file (a FIFO, a device), so its E-FS-STAT rejection carries no reason text. Acceptance: FS:READ-FILE+ of a FIFO rejects naming the path and that it is not a regular file; a test shows the text. Depends: none. Claim: unassigned.
