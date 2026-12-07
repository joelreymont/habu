---
title: "Stop a colon clause's check as its definer does"
status: open
priority: 2
issue-type: task
created-at: "2026-11-25T20:52:22.020765+01:00"
---

Problem: after a rejected `does>` clause, tools/check.f --verify-only stops at the definer's first top-level call and never reports a later rejection. With one form a line,

    : D ( n -- ) create , does> ( -- n ) @ 0= ;
    : Z ( -- n ) 1 ;
    5 D W1
    : BAD ( -- n ) 1 2 ;

it gives the clause's E-MISMATCH at 1:40, then W-CHECK-STOPPED at `D` 3:3, "no `parses:` declaration says what it reads", which is false: D is a definer and reads a name. --all-errors reports four errors: the clause, `D`, `W1` and BAD.

Acceptance: --verify-only and --all-errors report the same errors, BAD's E-MISMATCH among them, and neither gives W-CHECK-STOPPED; a test pins it.

Depends: none. Claim: unassigned.
