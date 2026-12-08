---
title: "Keep a throw's overwritten cell through a pointer store"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T07:10:23.988924+01:00"
---

Problem: with `defer NP ( a -- ^a )`, `: S6 ( n -- n ) [: dup 99 = if 3 throw then ;] NP {: p1 :} [: drop 8 dup 0 > if 5 throw then ;] p1 ! p1 @ catch drop 1+ ;` loads, though the quotation stored through p1 overwrites the cell with 8 before it throws, so the read after the catch is stale; so do the same with the store through `: STO ( ^a a -- ) swap ! ;` or `: STOREP ( ^a ^a -- ) swap @ swap ! ;`, and `: S6 ( n bool -- n ) if [: dup 99 = if 3 throw then ;] else [: drop 8 dup 0 > if 5 throw then ;] then catch drop 1+ ;`. Cause: a `^a` cell's content is one term that every read copies, but a store meets the stored quotation's throw masks into a copy (TV-BIND binds a copy under `^`), into the stored side only (QUOT-PAIR's stores branch) or nowhere (a kept pair). Binding the content itself under `^` judges the stores right but makes a read alias the cell, so a later join of a read value widens the cell's content (the xt-effect case "a join leaves the cell the outputs of the quotations it picks from reach" then fails): the pair cannot tell a store from a read. Acceptance: the four programs are rejected E-STALE-READ and are cases in test/catch-stale-suite.f; a mask is never widened by a pair. Depends: none. Claim: unassigned.
