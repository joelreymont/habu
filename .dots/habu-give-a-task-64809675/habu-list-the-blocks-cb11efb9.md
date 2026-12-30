---
title: "List the blocks that cross between HEAP and C's malloc"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:23.586109+01:00"
closed-at: "2026-12-30T07:57:00.529592+01:00"
---

Problem: once HEAP no longer is glibc's malloc on Linux, a HEAP block freed or realloc'd by C code, or a C-malloc'd block freed through HEAP, corrupts memory; nobody has listed the FFI calls that hand a block across. Acceptance: a list, path:line, of every such crossing in src/ and tools/, each with which side allocates and which frees. Depends: none. Claim: unassigned.
