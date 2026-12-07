---
title: "Render a rejection's inferred effect from its inputs"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:58:49.782162+01:00"
---

Problem: the E-INPUT-UNDERFLOW diagnostic for the wide -rot program (test/diag-position-test.f WIDE-ROT-AT) prints "inferred: n n n -- lq2<n,a> n": the left of -- shows inputs the definition does not have. Acceptance: the inferred line states the definition's declared inputs and the outputs at the rejection, with a test on its text. Depends: none. Claim: unassigned.
