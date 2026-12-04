---
title: "Start a macOS child at its program's original open-file limit"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T17:18:53.558796+01:00"
---

Problem: a Habu program raises its soft RLIMIT_NOFILE at entry (OS-LIMIT:RAISE-OPEN-FILES), and on macOS spawns through posix_spawn, which cannot set a child's rlimit (src/habu/habu1.f header), so every child starts at the raised limit instead of OS-LIMIT:ORIGINAL-OPEN-FILES, and a program that runs alone at launchd's 256 behaves differently from the same program a Habu parent starts. Acceptance: on a Mac, from a shell at 256, a Habu program's child running sh -c 'ulimit -Sn' prints 256. Depends: a Mac host. Claim: unassigned.
