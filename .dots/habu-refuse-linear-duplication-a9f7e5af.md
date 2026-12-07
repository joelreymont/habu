---
title: "Test a linear store inside a quotation output"
status: open
priority: 2
issue-type: task
created-at: "2026-10-29T21:26:44.801443+02:00"
---

Problem: a quotation whose type only the enclosing word's declared output fixes must obey the linear rules once that type is known. A copy and a drop there are tested (test/checker-soundness-suite.f LINEAR-LATE-COPY, :680 and :687), but a store of the token is not, nor is a quotation that only passes the token through. After `DEFLINEAR QLIN:tok`, `: P7D ( ^QLIN:tok -- ^QLIN:tok [ QLIN:tok ^QLIN:tok -- ] ) [: ! ;] ;` is rightly rejected with E-LINEAR-MEMORY and `: P4D ( -- [ QLIN:tok -- QLIN:tok ] ) [: ;] ;` rightly certifies; nothing would catch a change to either. Acceptance: test/checker-soundness-suite.f holds P7D as E-LINEAR-MEMORY at `!` and P4D as accepted. Depends: none. Claim: unassigned.
