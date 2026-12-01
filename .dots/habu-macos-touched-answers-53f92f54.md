---
title: macOS TOUCHED+ answers the whole range
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T07:20:42.468374+01:00"
---

Problem: src/lib/os-memory.f TOUCHED+ answers one run of the whole range on macOS (no page query), so a macOS-hosted link copies, scans and compares every byte below each file, as before the zero-buffer link. Acceptance: on macOS TOUCHED+ answers the touched pages (mincore, counting MINCORE_INCORE and MINCORE_PAGED_OUT), and src/lib/os-memory-test.f runs ONE-PAGE, MERGED and FRESH there too. Depends: none.
