---
title: Find which SPARQL emit block abandons a chunk tail
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T20:29:05.142143+01:00"
closed-at: "2026-11-30T21:24:11.128461+01:00"
---

Problem: with the store's records kept in place, 3,200 B more held before emit moves one of emit's later allocations past a 64 KiB chunk, abandoning about 62 KB: /tmp/carl-audit/f3-repro/peak2.f unique k=2 rises from 720,896 to 786,432 and loose k=5 from 917,504 to 983,040 (ARENA:PEAK) though emit adds the same bytes. Acceptance: the allocation that crosses, and why emit makes a block that large, measured; a fix brief follows. Depends: none. Claim: unassigned.
