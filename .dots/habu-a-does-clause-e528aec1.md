---
title: "Test a does> clause that forges a width"
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T22:23:08.856894+02:00"
---

Problem: a `does>` clause that claims what raw storage cannot hold is rejected under two codes: `: MK ( n -- ) create , does> ( -- ^width<n> ) ;` is E-MISMATCH ("an undeclared cell holds only a plain number, flag or character, never a nominal value"), while `^^u8` and `^[ -- ]` in the same place are E-RAW-CELL-PTR. test/compiler/raw-cell-pointer-rejections.f:173-190 covers the pointer, the quotation and a linear token, not a width, so nothing would catch a clause that forges one. Acceptance: a width claimed by a `does>` clause is a rejected case beside the others; the nominal values (a width, a linear token) share one code and one reason, and the test names it. Depends: none. Claim: unassigned.
