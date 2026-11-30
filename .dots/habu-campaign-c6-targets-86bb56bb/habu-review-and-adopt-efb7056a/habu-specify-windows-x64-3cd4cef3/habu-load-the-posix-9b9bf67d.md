---
title: Load the POSIX libraries only for POSIX targets
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T10:16:58.442940+01:00"
closed-at: "2026-11-30T14:42:58.674766+01:00"
---

Problem: every non-Wasm build loads libc, fork and signal libraries and the reaper, which a Windows program cannot use. Acceptance: one builder rule names the POSIX targets; others load only the libraries above it; every target keeps its bytes. Depends: none.
