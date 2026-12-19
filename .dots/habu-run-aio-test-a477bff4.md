---
title: Run aio-test and fs-test on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-19T22:17:30.228474+01:00"
---

Problem: a Windows cross-build of src/lib/aio-test.f fails at :108-109 (PROCESS-SYMBOLS for clock_gettime, no Windows branch) and of src/lib/fs-test.f at :1137-1138 (geteuid) with E-FFI-LIBRARY: Windows has no process-wide symbols; seen at master 10ad94c6 and before 8b7a18c7 (stuart's host-threads hunt, 2026-12-19, /tmp/stuart-winposix/results.txt). Acceptance: both tests load and pass on Windows (PULSAR) and still pass on Linux, each POSIX-only case kept to the targets that have it.
