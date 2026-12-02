---
title: Let ptr-field point at any stored type
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T19:08:12.688141+01:00"
closed-at: "2026-12-02T20:44:10.444208+01:00"
---

Problem: the checker treats ptr-field's pointee type variable as one cell (docs/forth.md:1325-1336; src/habu/prims.f:445 PE-PTR-PTR-B), so `: S1 ( ^n -- ^^ZLIB:zstream ) 2 ptr-field ;` is E-MISMATCH ("b is one cell; zlib:zstream is 14 cells"), though the cell holds a pointer and ptr-field never reads the pointee; src/lib/zip-state.f's CAST: >STREAM-CELL works around it. Acceptance: ptr-field joins that rule's exceptions so its pointee stands for any stored type; >STREAM-CELL is deleted and INPUT-STREAM is `2 ptr-field`; the rule's text in docs/forth.md says so. Depends: none. Claim: unassigned.
