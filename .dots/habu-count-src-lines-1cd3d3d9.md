---
title: Count source lines only when a rejection prints
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T09:14:25.493592+01:00"
---

Problem: FILE-POS (src/core/check-walk.f near :3680), 0.85% of tenderd's self instructions, scans 13.37 MB (about the summed source size) to keep a line and column that only a printed rejection reads (src/core/rejection.f near :629). Measured on Zen, tender, tenderd loads, master f3f746e1 (/tmp/jb-real5/out, /tmp/jb-real5/gdb). Acceptance: the byte offset kept, line and column counted only where a rejection or diagnostic prints them, with identical positions in every message; instructions fall by about that share; every message unchanged on the 9351 programs and the diagnostic suites; the nine suites pass. Depends: none.
