---
title: Declare a record whose buffer MAKE cannot take
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:12:07.006843+01:00"
---

Problem: a STRUCTURE counts one item per FIELD and one per cell of a BUFFER, and one past EFFECT-DEPTH-MAX (2048) is rejected at its declaration (src/core/structure-decl.f ITEMS-FULL), because MAKE would take every cell from the stack. A record kept in memory and filled through its accessors never uses MAKE, yet cannot hold a buffer above about 16 KB. src/lib/fs-mutate.f reclaim keeps its two paths outside its record for that reason, since PATH-CAP is 98298 on Windows. Acceptance: such a record is declared and used through its accessors; a use of its MAKE or UNMAKE is rejected at that use and names the cause; reclaim holds its paths again and a windows-x86-64 program still builds. Depends: none. Claim: unassigned.
