---
title: Read standard input on Windows
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T12:02:03.391762+01:00"
closed-at: "2026-12-02T12:46:27.101003+01:00"
---

Problem: the Windows kernel has no read row (src/os/windows-x86-64/rows.f SYSCALLS,), so a program reading standard input or a pipe reaches E-LINK-FOREIGN-WORD, and a pipe's end (ERROR_BROKEN_PIPE) is not read as end of file. Acceptance: a windows-x86-64 program reads its standard input from a file and from a pipe to the end, as on Linux. Depends: habu-give-windows-programs-c3c234e7. Claim: unassigned.
