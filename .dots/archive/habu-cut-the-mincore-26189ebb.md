---
title: Cut the mincore primitive
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T12:42:03.612261+01:00"
closed-at: "2027-01-01T21:41:02.745558+01:00"
---

Problem: mincore (src/habu/prims.f:586, src/habu/habu1.f:2094, src/os/linux-x86-64/rows.f:77) is private to HEAP, whose only caller went with HEAP's own count of resident pages. Acceptance: the primitive, its rows and its disassembler and memory-hook mentions are gone on every machine, and prim-parity passes. Depends: none. Claim: unassigned.
