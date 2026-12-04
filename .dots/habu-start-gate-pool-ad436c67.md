---
title: "Start gate pool rows at the shell's open-files limit on macOS"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T17:18:53.558796+01:00"
---

Problem: GT-POOL-RESET raises the pool's soft RLIMIT_NOFILE and every row inherits it; on Linux the spawn's child sets the shell's limit back (PROCESS:OPEN-FILES-LIMIT, applied with prlimit64 after fork), but macOS spawns through posix_spawn, which cannot set a child's rlimit, so a macOS row still starts at the raised limit and a test that forgets FD-LIMIT:RAISE passes in the suite and fails alone. Acceptance: on a Mac, a pool row of sh -c 'ulimit -Sn' started from a shell at 256 prints 256. Depends: the gate pool stack landing. Claim: unassigned.
