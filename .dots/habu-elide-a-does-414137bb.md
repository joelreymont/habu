---
title: Elide a does> clause of casts only
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:09:48.092348+01:00"
---

Problem: T0 elides a does> clause only when no token follows does> (src/habu/t0.f:1942 CLAUSE-EMPTY?), so a clause made only of CAST: words, which emit no code, still costs a call, a branch and a frame per read (src/core/pointer-storage.f's TABLE-BASE, OPTION-CELL and the other new definers; FAM-A-FIELD grew from 32 to 44 bytes). Acceptance: such a clause is elided as an empty one is, so a read of these definers' cells is one load again. Depends: none.
