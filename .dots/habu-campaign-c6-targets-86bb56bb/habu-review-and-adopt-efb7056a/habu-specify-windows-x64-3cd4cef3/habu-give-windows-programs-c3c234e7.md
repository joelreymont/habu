---
title: Give Windows programs file I/O
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T16:02:54.089369+01:00"
---

Problem: fs.f, fd.f and fs-mutate.f make their file calls through OS-FILE, whose one form is src/lib/os-file/posix.f (macOS and Linux only, posix.f:5), so no Windows program can open, read, write, list, rename or delete a file. Acceptance: a windows-x86-64 program on Windows does what FS:MAKE-DIRS, WRITE-ALL, READ-ALL, FILE-SIZE, FS-LIST:EACH, ATOMIC-WRITE-FILE and REMOVE-TREE do on Linux, with FS:ERRNO in the same numbers. Depends: habu-a-windows-foreign-4daafce5. Claim: unassigned.
