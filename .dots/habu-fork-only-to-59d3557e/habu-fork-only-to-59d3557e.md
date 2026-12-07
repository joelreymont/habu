---
title: Fork only to exec
status: open
priority: 1
issue-type: task
created-at: "2026-10-28T19:04:35.597440+02:00"
---

Goal: Habu forks only to exec (Joel), since a child that goes on running Habu after a fork in a process with threads is outside what POSIX supports. Problem: src/lib/test/subject.f:60, src/lib/process-pty-io.f:159 and many tests (through PROC-FORK:CHECKED and PROC-FORK:RAW) still fork and continue. Such a child has no alternate signal stack on macOS, so a stack overflow dies unnamed; on Linux it can hang on an allocator lock another task held; and a failed region remap exits with a line unlike every other fatal line. Acceptance: each caller spawns a fresh process through package PROCESS (approved by Joel); src/lib/fork-child.f, src/lib/process-fork.f (FORK-HELD :42, RAW :113), the ACROSS-FORK hooks (src/core/dynamic-storage.f:75, src/habu/address-cells.f:132, src/habu/profiler.f:1420) and ERROR:CHILD-TOP (src/lib/error.f:959) are deleted. A test holds that a failed SUBJECT:REJECTED? still shows the child's output. PROCESS:DETACHED has a POSIX body (setsid at spawn) with a test, so a program that double-forks to detach can spawn itself instead. Depends: habu-detach-a-child-4d98ed1e. Claim: unassigned.
