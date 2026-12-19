---
title: Answer a zero-byte read at once on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T00:20:53.920939+01:00"
---

READ-ROW (rows.f) and OS-FILE:READ (os-file/windows.f) issue ReadFile for a length of 0. On a pipe that waits until it has bytes or its writer is gone (aio/windows.f:5-6), and on a blocking socket until data arrives (not observed). read(2) answers 0 at once, as TCP4 and serial already do (tcp4-test.f:526, serial-test.f:276). Fix: both answer 0 for a length of 0 before any call. Acceptance: a windows-x86-64 case reading 0 bytes from an empty PIPE read end answers 0.
