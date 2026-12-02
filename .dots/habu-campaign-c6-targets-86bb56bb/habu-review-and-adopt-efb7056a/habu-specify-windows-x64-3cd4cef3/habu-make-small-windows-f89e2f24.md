---
title: "Make small Windows pipe writes cost what Linux's do"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T17:47:23.500573+01:00"
closed-at: "2026-12-02T21:35:31.682386+01:00"
---

Problem: a non-blocking write to a Windows pipe hands WriteFile to the thread pool's persistent thread and waits for the call's return (src/lib/os-file/windows.f REC-START), since a pending write ends with the thread that began it; that round trip makes a small write several times dearer than an inline WriteFile. Maki's kernel pipe (maki src/kernel.f WRITE-ALL) makes such writes for every kernel request, from server tasks. Acceptance: on windows-x86-64 a 10-byte non-blocking write to a draining pipe costs no more than an inline WriteFile, and every write a task started still reaches the reader after the task ends, is halted or killed. Depends: none. Claim: unassigned.
