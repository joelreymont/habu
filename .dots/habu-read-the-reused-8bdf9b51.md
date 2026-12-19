---
title: Read the reused socket in CASE-HALTED-REUSE
status: closed
priority: 2
issue-type: task
created-at: "2026-12-20T00:39:49.424741+01:00"
closed-at: "2026-12-20T00:47:04.339141+01:00"
close-reason: "CASE-HALTED-REUSE reads the socket XC now holds (XC @ TCP4:CONNECTION-FD FD>N), not the closed socket's saved number, which on Windows is no longer a live HANDLE; its comment says the next socket takes the number only on POSIX. aio-test passes on Linux and on PULSAR."
---

src/lib/aio-test.f:846 reads from num, the first XC socket's handle number saved at :824, whose socket was closed at :803. POSIX gives the new XC the lowest free descriptor, the same number (TOOK-NUMBER, :797-798, asserts it off Windows); Windows gives it another HANDLE, so the read fails with ERROR_INVALID_HANDLE and F882/F883 fail on PULSAR (socket-read hunt, 2026-12-20: num 200, new XC 316; a read of 316 answers the 16 bytes). Acceptance: the case reads from the socket XC holds; aio-test passes on PULSAR and Linux.
