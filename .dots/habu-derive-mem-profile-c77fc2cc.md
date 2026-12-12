---
title: "Derive memory-profile's page sizes from the page size"
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T05:03:17.974494+01:00"
---

Problem: test/memory-profile.f expects written-page counts in 4 KB multiples (12288 for a word's pages, 8192 for HELD's table; TOUCH-PAGES 12 kB, HELD 8 kB), so on a 16 KB-page host (neubau, getconf PAGESIZE 16384) four cases fail with 16384, the same at 03b177cc and master 2f8f62e8; spark (4096) passes. Habu's suites run on neubau now. Acceptance: the test derives each expected size from the host's page size (the engine's or the OS's, as the profile itself measures), passes on spark and on neubau, and still fails when the profile counts a page wrongly. Depends: none. Claim: agent=kevin-hpage workspace=.jj-ws.noindex/kevin-hpage.
