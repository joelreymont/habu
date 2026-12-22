---
title: Set errno through errno-cell in LINUX-RESERVE
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T14:01:00.259128+01:00"
---

Problem: src/lib/os-file/posix.f:601 declares FUNCTION: ERRNO-AT __errno_location, which LINUX-RESERVE uses to store errno; the engine primitive errno-cell answers the same cell on every target, so the binding duplicates it. Acceptance: LINUX-RESERVE stores through errno-cell and ERRNO-AT goes; os-file-map passes. Depends: the errno-cell commits on master. Claim: unassigned.
