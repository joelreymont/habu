---
title: Answer EAGAIN from core read and write on a non-blocking socket on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T00:20:53.867456+01:00"
---

TCP4 connections are non-blocking (src/lib/os-socket/windows.f:207, :228), as is every socket AIO arms (WSAEventSelect, src/lib/aio/windows.f header). READ-ROW (src/os/windows-x86-64/rows.f) maps every failure except ERROR_BROKEN_PIPE to EIO, and `write` maps through WRITE-MAP,, so a would-block answers EIO where POSIX answers EAGAIN. Not yet observed: the Win32 code, and whether an overlapped transfer on a non-blocking socket fails or pends. No would-block has been observed yet: aio-test.f:846's -1 was a read of a closed handle (dot habu-read-the-reused-*), not a would-block. Acceptance: the code observed on PULSAR for a read of an empty non-blocking socket and a write to a full one; both rows map it to EAGAIN; a rows-test case that fails without the mapping.
