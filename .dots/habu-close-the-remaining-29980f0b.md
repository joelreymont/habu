---
title: "Make the checker's declaration table private"
status: open
priority: 2
issue-type: task
created-at: "2026-11-15T22:43:13.070718+01:00"
---

Problem: the table `CHECKER-REG:DECLARATIONS` (src/core/checker.f:842) is public, and its rows hold the words that record a checked effect, so a program can give its own word a false effect:

    package P
    : TWO ( -- n ) 2 ;
    CAST: >ROW ( n -- [ str str -- bool ] )
    : GO ( -- ) s" TWO" s" -- n n" CHECKER-REG:DECLARATIONS CHECKER-OWNER-ABI:TRUST-DECL-OFF + @ >ROW execute drop ;
    GO
    : USE ( -- n ) TWO + ;
    USE .

The load accepts USE, which then underflows at run time (E-UNDERFLOW, rc 85). `BODY-ITEMS:EFFECT-CELL` (src/habu/layout.f:656), the cell that holds the effect read for a body's signature, is public too.

Acceptance: the program is E-UNDEFINED at `CHECKER-REG:DECLARATIONS`, rc 70, in the load and in tools/check.f, and a program that names `BODY-ITEMS:EFFECT-CELL` is E-UNDEFINED there. Both are private, imported by the engine files that use them; no caller check. A test holds both.

Depends: none. Claim: unassigned.
