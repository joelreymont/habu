---
title: Checked source reads and writes any address through a base plus an offset
status: open
priority: 1
issue-type: task
created-at: "2026-11-10T18:43:12.993249+02:00"
---

Problem: a checked program reads and writes any address, because a pointer takes any offset. After `variable V  7 V !`:

- `: W ( n -- ) V NULL-PTR - NULL-PTR swap + ! ;`, `9 W` leaves 9 in V: an address becomes a number, and the number a pointer again. `@` in place of `!` reads V the same way.
- `: T ( -- n ) V $100000000000 + @ ;`, `T` passes the check and stops with E-MEMORY-FAULT, rc 110. An offset that lands on mapped storage reads it in silence.
- `: P ( -- n ) NULL-PTR DATA-VA VA>N + $30 + @ ;` reads the engine's next wordlist id, and `!` writes it, in a program that requires nothing. After `require src/lib/task.f`, `NULL-PTR TASK:SELF-CONTEXT + $30 + @` reads the same cell.

A private `CAST:` from `n` to a pointer, which the checker admits, reaches a neighbour's cell in the same way: one over the cell of `defer D ( -- Q:tok )` lets D answer a token the package Q never made.

Settled: the words that step a pointer leave ordinary source, by being private and not by a check of who calls them, and a package makes a pointer only through a private `CAST:` of its own. The children do it.

Acceptance: each program above is rejected at the step, in the load and the check, as a test; no checked program reads or writes outside the object its pointer names. With that and habu-make-the-main-9c45a882 no program can store into the current-wordlist cell, so CHECKER-RESOLVE:AUTHORITY (src/core/checker.f:2190) loses its answers for a current wordlist that is no definition context, and becomes the decoding of the open section.

Depends: habu-make-the-main-9c45a882, for AUTHORITY only; the rest is done in the children habu-convert-cell-stepping-e464c2f9, habu-delete-cell-stepping-09f5cf39, habu-design-strings-as-0e813b5d and habu-bound-byte-stepping-01f99cb9. Claim: unassigned.
