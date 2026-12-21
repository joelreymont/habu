---
title: "Set OS-FILE:ERRNO when REALPATH fails on Windows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:01:31.463313+01:00"
---

Problem: on Windows OS-FILE:REALPATH's failure errno goes to the cell FS:ERRNO reads, not OS-FILE:ERRNO, so a caller reading OS-FILE:ERRNO sees a stale value (stuart, swai lane s3fold on pulsar); src/lib/fs-mutate.f PARENT-REAL (:673-680) reads OS-FILE:ERRNO after REALPATH. Acceptance: after a failed REALPATH both read its errno on every target; a test on Windows and POSIX. Depends: none. Claim: unassigned.
