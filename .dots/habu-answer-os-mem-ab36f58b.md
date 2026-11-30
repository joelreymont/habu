---
title: "Answer OS-MEMORY:TOUCHED+ from mincore on macOS"
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T16:20:13.824645+01:00"
---

Problem: on macOS OS-MEMORY:TOUCHED+ (src/lib/os-memory.f) answers the whole range as one touched run, so a macOS host links a program with a large zero DATA buffer at the cost of its size, not of the pages it stored into. Acceptance: on a macOS host TOUCHED+ answers exactly the pages mincore marks MINCORE_INCORE or MINCORE_PAGED_OUT ($21), its unit test (src/lib/os-memory-test.f) passes there, and a build of the zero-buffer reproducer from a macOS host costs the same at $10 and $80000010 bytes. Depends: habu-link-zero-buffers-3f57b1ad. Claim: unassigned.
