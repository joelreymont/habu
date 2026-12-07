---
title: "Pin a constructor typed from its quotation's input"
status: open
priority: 2
issue-type: task
created-at: "2026-11-25T14:28:40.373424+02:00"
---

Problem: no test holds that a constructor in a quotation takes its payload's type from the quotation's input, not from the enclosing word's declared output. `ENUM flag up down ;ENUM  : Q3E ( -- option<flag> ) 3 [: OPTION:SOME ;] execute drop construct flag up OPTION:SOME ;` checks and runs; the nearest cases, test/type-ctor-suite.f:936-941, do not cover it.

Acceptance: test/type-ctor-suite.f checks Q3E, and the type-ctor suite passes.

Depends: none. Claim: unassigned.
