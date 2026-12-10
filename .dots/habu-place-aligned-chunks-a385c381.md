---
title: Place aligned chunks at a hint on macOS
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:27:05.195160+01:00"
---

Problem: src/lib/memory.f ALLOC-ALIGNED asks at NEXT-ALIGNED only on Linux; on macOS it maps with no hint, so every answer not at a MEM-64K multiple is released and mapped again SLACK longer and trimmed (memory.f header), and how often a macOS compile realigns is not measured. Acceptance: on macOS, the maps per aligned chunk counted on the corpus profile, each realignment's cause named; aligned chunks realign only where the address space has no room at the hint; no case slower past 1 in 10,000. Depends: a macOS host agents reach. Claim: unassigned.
