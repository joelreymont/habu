---
title: Keep no cell that a throwing body replaced
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:31:20.158577+01:00"
---

Problem: a cell counts as left alone by a body that throws when its type is the same one, not its value (src/core/checker.f XMASK-OF compares terms, and every `n` is one term). So `: M ( n -- n ) [: 1 + dup 0 > if 5 throw then ;] catch drop ;  1 M .` loads and prints 2, and after `: Q ( n n -- n n ) swap dup 0 > if 5 throw then ;`, `: M ( n n -- n n ) [: Q ;] catch drop ;` returns its inputs swapped. docs/forth.md says that a drop, a swap or an overwrite loses the evidence. Acceptance: each program is rejected as a stale read; one that only copies or tests the cell (`dup 99 = if 3 throw then`) still loads; cases in test/catch-stale-suite.f hold them. Depends: none. Claim: unassigned.
