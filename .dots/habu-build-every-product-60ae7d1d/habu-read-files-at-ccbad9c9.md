---
title: Read files at build time in a Windows cross-build
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T21:02:00.648837+01:00"
---

Problem: src/lib/os-file/windows.f reaches the OS only through FUNCTION: rows, which are target words, so a top-level FS:FILE-SIZE or FS:READ-ALL in a --target windows-x86-64 build is rejected E-TARGET-WORD at CREATE-FILE. Acceptance: a program whose top level reads a file builds for windows-x86-64 from spark as it does for linux-x86-64. Depends: none. Claim: unassigned.
