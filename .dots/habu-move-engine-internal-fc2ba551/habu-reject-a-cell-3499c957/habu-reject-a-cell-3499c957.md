---
title: "Delete the checks a cell declaration no longer needs"
status: open
priority: 2
issue-type: task
created-at: "2026-11-18T13:41:29.073746+01:00"
---

Problem: xt!, ptr-cell!, ptr-cell-mark and scratch-cell-mark are BOOT's alone, so only the engine can declare a cell, and the checks that a program's address lies in the build's data check the engine at run time: the offset compare and the E-XTBAND line in src/habu/habu2.f (:1639, :1729) and src/habu/kernel-x64.f (:3110), RELOC:XTCELL-OFF-MAX, and src/habu/linker.f GROUP-ENTRIES' throws (E-COMP-STATE, an entry unaligned, across an extent's end or past the file's data). docs/forth.md ("`xt!` is the sanctioned mint") also tells a program to use a word it can no longer name. Acceptance: those checks, their tests and EXIT-STATUS:ADDRESS-CELL's "offset" are gone, or a program that reaches one is named; the choice between the host's table and the open image's stays; the forth.md passage says only what a program can write; the engine converges. Depends: none. Claim: unassigned.
