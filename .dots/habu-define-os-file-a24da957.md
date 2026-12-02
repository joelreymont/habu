---
title: "Define OS-FILE:WRITE-ERRNO on Windows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:35:40.522406+01:00"
---

Problem: src/lib/fd.f:204 TRY-WRITE calls OS-FILE:WRITE-ERRNO, which src/lib/os-file/windows.f does not define, so a Windows program writing through FD does not build. Acceptance: a windows-x86-64 program writing to a pipe through FD builds and prints what linux-x86-64's prints, EPIPE after the reader closes included. Depends: none. Claim: unassigned.
