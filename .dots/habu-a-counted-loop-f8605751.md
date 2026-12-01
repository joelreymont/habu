---
title: A counted loop keeps its index in memory
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T06:34:38.390697+01:00"
---

Problem: T0 on linux-aarch64 loads the loop-stack pointer and the index and limit, and stores the index, every iteration of ?do/loop, though the body reads i from a register. Acceptance: a loop body nothing in it reads the memory copy of keeps index and limit in registers, on every target. Depends: none.
