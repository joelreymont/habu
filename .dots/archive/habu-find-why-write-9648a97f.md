---
title: Find why write on a socket fails on Windows
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:56:11.203268+01:00"
closed-at: "2026-12-19T23:41:00.192414+01:00"
close-reason: "Core write and read give an overlapped handle an OVERLAPPED with an event and wait on it: the rows ask NtQueryInformationFile's FileModeInformation (found by GetModuleHandleW and GetProcAddress) as OS-FILE:OVERLAPPED? does, and never give a synchronous handle one. write maps ERROR_INVALID_PARAMETER to EINVAL. src/os/windows-x86-64/rows-test.f passes on PULSAR; with the old rows its socket write and read cases answer -1, and the reproducer's write answers errno 5."
---

On PULSAR, aio-test's CASE-HALTED-REUSE, CASE-CLOSED-REUSE and CASE-TWO-MASKS (whose POKE is a write on a socket) fail or hang because OS-FILE write (WriteFile) on an accepted socket answers -1: 'expected 16 got -1' (stuart-aiowait lane, 2026-12-19, logs /tmp/stuart-aiowait/logs/pulsar-aio.log and pulsar-trace.log). On POSIX write on a socket works, and os-file/os-socket promise each call answers as its POSIX twin. Acceptance: the cause with path:line (likely an overlapped socket handle given to a synchronous WriteFile, or the handle class's dispatch), a reproducer, and the fix as a sentence; the fix is a second lane.

## Cause (stuart-sockwrite lane, 2026-12-19)

The failing call is the engine's `write` row, not OS-FILE's WRITE: aio-test's
POKE (src/lib/aio-test.f:210) and CASE-HALTED-REUSE (src/lib/aio-test.f:839)
call the core `write`, whose Windows row (src/os/windows-x86-64/rows.f:879)
is OS-WRITE, (src/os/windows-x86-64/sys.f:113), a synchronous
`WriteFile(h, buf, len, &written, NULL)` (sys.f:121). Every Winsock socket
Habu makes is opened for overlapped I/O: OS-SOCKET:SOCKET passes SOCKET-FLAGS
= WSA_FLAG_OVERLAPPED | WSA_FLAG_NO_HANDLE_INHERIT
(src/lib/os-socket/windows.f:60, :215), and an accepted socket inherits it
from its listener. WriteFile with no OVERLAPPED on an overlapped handle fails
with ERROR_INVALID_PARAMETER (87), which the row maps to EIO (sys.f:128),
so `write` answers -1 with errno 5. Accepting, AIO arming and non-blocking
mode play no part.

Reproducer: /tmp/stuart-sockwrite/sockwrite.f, cross-built to
sockwrite.exe and run on PULSAR (log /tmp/stuart-sockwrite/run1.log). Each
run writes 16 bytes with `write`, then reads the other end:

- accepted socket, never armed, non-blocking: -1, errno 5, Win32 87, peer
  receives nothing (WSAEWOULDBLOCK);
- OS-SOCKET:SEND on the same socket: 16, peer receives 16;
- connected client socket: -1, errno 5, Win32 87;
- accepted socket after ioctlsocket FIONBIO 0 (blocking): -1, errno 5,
  Win32 87;
- accepted socket after an AIO WRITABLE wait that answered ready: -1, errno
  5, Win32 87;
- a client socket WSASocketW made without WSA_FLAG_OVERLAPPED (blocking):
  16, errno 0, peer receives 16.

Fix: the Windows `write` row must give WriteFile an OVERLAPPED (with an
event, waiting for ERROR_IO_PENDING) when the handle is opened for
overlapped I/O, as os-file/windows.f TRANSFER does, so `write` answers as
write(2) on every descriptor, sockets included. An overlapped WriteFile on a
socket is not yet observed; the fix's run on PULSAR is its check.
