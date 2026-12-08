---
title: "Keep a throw's overwritten cell through a pointer store"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T07:10:23.988924+01:00"
---

Problem: with `defer NP ( a -- ^a )`, `: S6 ( n -- n ) [: dup 99 = if 3 throw then ;] NP {: p1 :} [: drop 8 dup 0 > if 5 throw then ;] p1 ! p1 @ catch drop 1+ ;` loads, though the quotation stored through p1 overwrites the cell with 8 before it throws, so the read after the catch is stale. The same loads with the store through `: STO ( ^a a -- ) swap ! ;` and through `: STOREP ( ^a ^a -- ) swap @ swap ! ;`. QUOT-PAIR's stores branch (src/core/checker.f) widens only the copy taken under `^`, not the term `p1 @` reads; the cause is not yet established. Acceptance: each program is rejected as a stale read, and is a case in test/catch-stale-suite.f. Depends: none. Claim: unassigned.
