---
title: Write overlapped stdout and stderr in OS-WRITE on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T00:20:53.828907+01:00"
---

OS-WRITE, (src/os/windows-x86-64/sys.f:138) gives WriteFile no OVERLAPPED. When a parent hands Habu a socket or file opened for overlapped I/O as stdout or stderr, TERMINAL-OUT (src/habu/kernel-x64.f:1178, behind `type`) throws E-FS-IO with errno EINVAL. Crash and boot text is also lost (crash-x64.f:68, fault.f:121 and :398, boot-x64.f:100, kernel-x64.f:156). A named pipe accepts the call, and Habu never hands a child an overlapped socket or file. Needs design: TERMINAL-OUT relies on OS-WRITE, keeping rdi, rsi and rdx, and the crash path may lack stack for CreateEventW and a frame. Acceptance: on PULSAR, a program whose stdout is an overlapped socket prints its `type` text and a crash report; the fix as a sentence.
