---
title: Give Windows programs file I/O
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T16:02:54.089369+01:00"
---

Problem: src/lib/fs.f requires src/lib/ffi-abi.f, which rejects windows-x86-64 (ffi-abi.f:35), and the Windows seam answers no FFI row (src/os/windows-x86-64/rows.f:23), so no Windows program can open, read, write, list, rename or delete a file. Acceptance: a windows-x86-64 program on Windows does what FS:MAKE-DIRS, WRITE-ALL, READ-ALL, FILE-SIZE, FS-LIST:EACH, ATOMIC-WRITE-FILE and REMOVE-TREE do on Linux, with FS:ERRNO in the same numbers. Depends: none. Claim: unassigned.
