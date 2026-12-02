---
title: Load fs-anchored.f on Windows
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T12:02:03.415663+01:00"
closed-at: "2026-12-02T21:33:18.503346+01:00"
---

Problem: src/lib/fs-anchored.f picks host numbers and calls itself and does not load for windows-x86-64; its step names several components under a directory handle, which the Windows form does not translate: AT-WIDE (src/lib/os-file/windows.f) builds a `\\?\` path, so a `/` or `..` in the name is taken literally. OPEN-LOCK-DIR (src/lib/os-file/windows.f) opens a directory's `:habu-lock` stream by the directory's final path, resolving the name a second time, so a directory renamed or replaced in between locks another file's stream. Acceptance: fs-anchored.f loads for windows-x86-64 through OS-FILE and its tests pass there; the lock stream opens relative to the directory handle it checked. Depends: none. Claim: unassigned.
