---
title: Keep no caller-typed quotation under a generic type
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:46:43.796872+01:00"
---

Problem: a quotation kept by `is` in a defer, or stored in a typed cell, whose type names type or row variables must work for every type they stand for; a word that keeps a quotation whose types its caller chose lets each caller pick them. On master 7276b20a `defer DN ( c -- c ) : INSTU is DN ; : GOU ( -- ) [: drop 5 ;] INSTU ;` makes DN forge a linear token, and so do a typed cell `TYPED-VARIABLE QR [ R [ R -- R ] -- R ]` stored through `: STPR ( [ R [ R -- R ] -- R ] ^[ R [ R -- R ] -- R ] -- ) ! ;` with `[: drop drop 5 ;] QR STPR`, a declared installer, a pointer to a quotation and recursion (src/core/checker.f IS-APPLY, QCON-OK?, CELL-STORE-TOK). Acceptance: each such keep is rejected at its `is`, store or call, whatever path brings the quotation there; a quotation made where it is kept and as general as the defer or cell loads and runs; an installer of a defer or cell without type variables (Maki WORKER!'s shape) and a word that only runs its quotation parameter are unchanged; a test holds each. Depends: none. Claim: unassigned.
