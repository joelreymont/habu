---
title: Move a u16, u32 or char pointee at its width
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T08:51:49.266161+01:00"
---

Problem: @ and ! through a ^u16, ^u32 or ^char are accepted and move a whole cell (src/core/checker.f CELL-FETCH-TOK :21057, CELL-STORE-TOK :21087; src/habu/t0.f DO-FETCH :1594, DO-STORE :1601), so a ! into a DYNAMIC-BUFFER u32 element writes over the next element: in /tmp/struct-design/p2.f, 7 stored to element 1 and then 9 to element 0 leaves element 1 reading 0. docs/forth-card.md:141-142 says such an @ is E-MISMATCH. Acceptance: @ and ! through ^u16, ^u32 and ^char move their type's bytes, a fetch zero-extending, in a compiled body, a replayed step and at top level; a word compiled once that moves a cell through ^t is rejected at a call binding t to u16, u32 or char, as habu-reject-a-cell-0f903de2 says for u8; p2.f's element 1 reads 7; the card and docs/forth.md state the rule; the suite passes. Depends: none.
