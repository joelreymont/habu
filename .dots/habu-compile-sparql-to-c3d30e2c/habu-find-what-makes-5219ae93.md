---
title: Find what makes a SAP compile map four pages
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T19:41:53.256232+01:00"
closed-at: "2026-11-30T20:28:00.752227+01:00"
---

Problem: Zen's mark and mi queries over SAP's description (/tmp/carl-m1/named) each map 262,144 B (ARENA:PEAK) at the stack with the one-pass store read, where they mapped 196,608 before the shape and from name maps, though the store now holds 59,272 B after its read against 90,872. Acceptance: which phase and which allocations make each compile's fourth 64 KiB page, measured with Zen's own description; a fix brief follows. Depends: none. Claim: unassigned.
