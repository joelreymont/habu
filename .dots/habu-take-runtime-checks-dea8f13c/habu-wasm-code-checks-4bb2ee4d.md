---
title: Wasm code checks the data-stack bound on every push
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T06:34:38.362178+01:00"
---

Problem: T0's Wasm emitter follows every data-stack push with a bound compare and an unreachable trap (fault 102); native pushes are a plain store. A runtime check in default code (CLAUDE.md Changes). Acceptance: default Wasm code runs no per-push bound check; an overflow still stops the program. Depends: none.
