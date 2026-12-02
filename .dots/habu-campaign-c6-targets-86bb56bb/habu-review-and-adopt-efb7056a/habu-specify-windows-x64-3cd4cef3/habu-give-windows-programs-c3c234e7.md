---
title: Give Windows programs file I/O
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T16:02:54.089369+01:00"
---

Problem: fs.f, fd.f and fs-mutate.f make their file calls through OS-FILE, whose one form is src/lib/os-file/posix.f (macOS and Linux only, posix.f:5), so no Windows program can open, read, write, list, rename or delete a file. Acceptance: a windows-x86-64 program on Windows does what FS:MAKE-DIRS, WRITE-ALL, READ-ALL, FILE-SIZE, FS-LIST:EACH, ATOMIC-WRITE-FILE and REMOVE-TREE do on Linux, with FS:ERRNO in the same numbers; a windows-x86-64 program that requires src/lib/fs.f builds (today rejected at fs.f:38, `BOOT:data-base` private and sealed, because tools/hb-build-core.f ENGINE-LIB-FILES loads fs.f after SEAL-ENGINE for Windows). Depends: none. Claim: unassigned.
