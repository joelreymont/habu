---
title: "Read a Windows write's error inside its lock"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T21:35:37.883421+01:00"
closed-at: "2026-12-08T10:02:41.182317+01:00"
close-reason: "stale: no longer applies"
---

Problem: src/lib/os-file/windows.f TRANSFER reads FFI:ERRNO (GetLastError) for ERROR_IO_PENDING after LOCKED's finally ran ReleaseSRWLockExclusive (WAITED-WRITE's UNMARKED-START), which Windows does not document as keeping the last error. Acceptance: the start's last error is captured inside the hold that made the call, and the pulsar pipe probe's unmarked write still answers its count. Depends: none. Claim: unassigned.
