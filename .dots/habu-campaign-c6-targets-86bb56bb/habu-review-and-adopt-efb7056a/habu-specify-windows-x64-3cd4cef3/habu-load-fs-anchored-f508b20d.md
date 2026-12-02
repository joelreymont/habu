---
title: Load fs-anchored.f and fs-lock.f on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T12:02:03.415663+01:00"
---

Problem: src/lib/fs-anchored.f and src/lib/fs-lock.f pick host numbers and calls themselves and do not load for windows-x86-64; fs-anchored's step names several components under a directory handle, which the Windows form does not translate: AT-WIDE (src/lib/os-file/windows.f) builds a `\\?\` path, so a `/` or `..` in the name is taken literally. Acceptance: both files load for windows-x86-64 through OS-FILE and their tests pass there. Depends: habu-give-windows-programs-c3c234e7. Claim: unassigned.
