---
title: Let a task be given a machine stack size
status: open
priority: 3
issue-type: task
created-at: "2026-12-29T21:29:28.367314+01:00"
---

Problem: TASK:NEW and HTTP's connection tasks (src/lib/task.f, src/lib/net/http.f) size only the data stack. The machine stack, which recursion uses, is the host's default, as THREAD-START passes pthread_create no attribute (src/lib/os-task/posix.f, windows.f). With 8 MiB a task ends between 400,000 and 1,000,000 of the smallest frames; with an unlimited stack limit, between 100,000 and 150,000. No catch gets the overflow: the whole process ends, exit 102, every other connection with it. Zen's server sets the C library's default for all its threads instead (ENGINE:DEEP-THREADS, src/engine.f), which works on Linux alone. Acceptance: a program states the machine stack of a task it makes and of the HTTP server's tasks, on Linux, macOS and Windows; a test recurses in such a task to a depth the default does not hold; TASK:NEW's comment says which stack its number sizes; Zen's DEEP-THREADS can go. Depends: Joel's yes to the new public name. Claim: unassigned.
