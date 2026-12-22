---
title: "Map a store's pages on Windows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:04:17.062521+01:00"
---

Problem: no Windows run has mapped a store. There EXTENT-PAGES (src/lib/db.f:314) maps only the pages the file holds, since OS-FILE:MAP-READ (src/lib/os-file/windows.f:1973) maps through CreateFileMapping with size 0, which cannot reach past the file, and GROW (src/lib/db.f:341) links a newer extent only once the file holds twice the newest's pages, so pages past the extent are read and checked unmapped until then; Windows may refuse SetEndOfFile while a view is mapped (inferred from the code). Acceptance: on windows-x86-64 a snapshot open and a writer map the store's committed pages and the DB tests pass there, each page a map's extent covers checked once per process as on Linux, and a Windows run trims a store (OPEN-WRITER's trim and TX-ABORT's resize) while a view of it is mapped. Depends: none. Claim: unassigned.
