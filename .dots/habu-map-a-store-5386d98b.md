---
title: "Map a store's pages on Windows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:04:17.062521+01:00"
---

Problem: MAKE-MAP (src/lib/db.f:269) maps 2 x end pages, past the pages file's end; on Windows OS-FILE:MAP-READ (src/lib/os-file/windows.f:1973) maps through CreateFileMapping with size 0, which cannot reach past the file, so MapViewOfFile fails and MAKE-MAP throws STORE-FAULT 'the store's pages file could not be mapped' for every snapshot open that pins a map (inferred from the code; not yet run on Windows). Acceptance: on windows-x86-64 a snapshot open and a writer map the store's committed pages and the DB tests pass there, with the same once-per-process page checks as Linux. Depends: habu-check-each-page-b921c85c (its map extents decide how a map grows). Claim: unassigned.
