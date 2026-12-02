---
title: Give Windows programs 32767-unit paths
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T10:47:07.612593+01:00"
---

Problem: src/os/windows/target.f PATH-CAP is MAX_PATH (777 UTF-8 bytes) because FS-ABI's band in src/habu/layout.f has 17664 bytes before USE-BAND's fixed offset 39944, while Windows file calls given a \\?\ path take 32767 UTF-16 units. Under \\?\ Windows takes / literally, and FS:JOIN-PATH writes /, so a path joined under a \\?\ parent names no file. Acceptance: a windows-x86-64 program opens and creates a file by a path of 32767 UTF-16 units, and by FS:JOIN-PATH of a \\?\ parent and a name. Depends: none. Claim: unassigned.
