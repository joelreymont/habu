---
title: Go on when a path chunk cannot be unmapped
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T12:42:03.575615+01:00"
closed-at: "2027-01-01T19:49:27.556736+01:00"
---

Problem: CHUNK-UNMAP (src/core/include.f:1522) ends the process when munmap refuses, which at the process's mapping limit it does for a chunk in the middle of a larger mapping, so a failed or truncated require ends a server that could go on. Acceptance: the chunk's pages are given back or the chunk is kept for the next path, and the process goes on. Depends: none. Claim: unassigned.
