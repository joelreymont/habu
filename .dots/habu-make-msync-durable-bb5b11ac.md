---
title: Make MSYNC durable on macOS
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T13:04:52.360852+01:00"
---

Problem: OS-FILE:MSYNC's and OS-FILE:WRITE-BACK's macOS branches (src/lib/os-file/posix.f: msync MS_SYNC, then the descriptor's F_FULLFSYNC for MSYNC) are compiled and linked for macos-aarch64 but have never run: no macOS host is reachable. Acceptance: test/os-file-map-test.f passes on a macOS host (its MSYNC and WRITE-BACK cases, the EINVAL case included). Depends: a reachable macOS host; habu-build-os-file-7cfbb5ad (its cross-build). Claim: unassigned.
