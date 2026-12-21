---
title: Socket-activate a child on macOS
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T07:36:54.495320+01:00"
---

Problem: PROCESS:SOCKET-ACTIVATED (Habu 0d323402) is Linux only: macOS spawns with posix_spawn, which runs no code between fork and exec, so the child cannot write its own pid into LISTEN_PID. Maki builds on macOS and its view-host would hand its service a listener there (tim, 2026-12-21). Acceptance: on macOS the option gives the child LISTEN_PID (its own pid) and LISTEN_FDS as on Linux, through a spawn path that runs code before exec, with spawn-test's case passing there. Depends: habu-write-the-macos-c3243bc9 (macOS is parked by Joel's ruling "no macos anymore. we'll fix it later"). Claim: unassigned.
