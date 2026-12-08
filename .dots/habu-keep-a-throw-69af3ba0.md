---
title: "Keep a throw's overwritten cell through a pointer store"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T07:10:23.988924+01:00"
---

Problem: with `defer NP ( a -- ^a )`, `: S6 ( n -- n ) [: dup 99 = if 3 throw then ;] NP {: p1 :} [: drop 8 dup 0 > if 5 throw then ;] p1 ! p1 @ catch drop 1+ ;` loads, though the quotation stored through p1 overwrites the cell with 8 before it throws, so the read after the catch is stale; so do the same with the store through `: STO ( ^a a -- ) swap ! ;` or `: STOREP ( ^a ^a -- ) swap @ swap ! ;`, and `: S6 ( n bool -- n ) if [: dup 99 = if 3 throw then ;] else [: drop 8 dup 0 > if 5 throw then ;] then catch drop 1+ ;`. Cause: QUOT-PAIR (src/core/checker.f) pairs two quotations' facts and kept masks but never their throw masks (Q>XDMASK, Q>XRMASK), so the term `p1 @` reads, or the join's, keeps the first quotation's all-intact mask and RSCATCH's CWIN-LIVE marks no cell stale; giving both terms the AND of their masks at every pair, trailed as TRAIL-FACTS! is, rejects all four. Acceptance: the four programs are rejected E-STALE-READ and are cases in test/catch-stale-suite.f; a mask is never widened by a pair. Depends: twznmouq on master. Claim: unassigned.
