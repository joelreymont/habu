---
title: Give back the task port reference of each Mach semaphore call
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T20:28:58.190466+01:00"
closed-at: "2026-12-23T20:43:52.000000+01:00"
close-reason: "Take the task port without a new reference"
---

Problem: src/lib/os-task/posix.f SEM-INIT (:209-211) and SEM-DESTROY (:216-218) pass task_self_trap's answer (MACH-TASK, :51) to semaphore_create and semaphore_destroy; each task_self_trap call adds a reference to the task port that nothing gives back (src/os/macos-aarch64/sys.f:156-158), so every Mach semaphore made or destroyed on macOS leaks one. Acceptance: both take the task port name the process already holds (libSystem's mach_task_self_, no reference taken) with no lookup per call; a macos-aarch64 cross-build of a program that starts and ends tasks succeeds; the os-task suites pass on spark. Depends: none. Claim: unassigned.
