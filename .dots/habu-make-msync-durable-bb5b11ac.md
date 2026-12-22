---
title: Make MSYNC durable on macOS
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T13:04:52.360852+01:00"
---

Problem: OS-FILE:MSYNC on macOS is msync MS_SYNC (src/lib/os-file/posix.f ~657), which per Apple's fsync(2) does not ask the drive to flush (only fcntl F_FULLFSYNC does), while MAP-WRITE's comment says MSYNC makes the range durable, as it does on Linux and Windows. Acceptance: macOS MSYNC follows msync with the descriptor's F_FULLFSYNC (FULL-SYNC, ~522), its comment says so; built for macOS; run on a macOS host when one is reachable. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-macmsync.
