---
title: Find why write on a socket fails on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-19T22:56:11.203268+01:00"
---

On PULSAR, aio-test's CASE-HALTED-REUSE, CASE-CLOSED-REUSE and CASE-TWO-MASKS (whose POKE is a write on a socket) fail or hang because OS-FILE write (WriteFile) on an accepted socket answers -1: 'expected 16 got -1' (stuart-aiowait lane, 2026-12-19, logs /tmp/stuart-aiowait/logs/pulsar-aio.log and pulsar-trace.log). On POSIX write on a socket works, and os-file/os-socket promise each call answers as its POSIX twin. Acceptance: the cause with path:line (likely an overlapped socket handle given to a synchronous WriteFile, or the handle class's dispatch), a reproducer, and the fix as a sentence; the fix is a second lane.
