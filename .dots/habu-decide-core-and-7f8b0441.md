---
title: Decide core and OS-FILE I/O on an overlapped regular file
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T00:20:53.896072+01:00"
---

XFER, (rows.f) and TRANSFER (src/lib/os-file/windows.f) give an overlapped handle offset 0. On an overlapped regular file, reads repeat the first bytes, writes land at byte 0, and a read at end of file answers EIO. Only a parent's std handle or FFI code supplies one. Needs design: append for writes and fail for reads, or fail for both. Acceptance: the rule written in both places' comments, and a windows-x86-64 test that fails without it.
