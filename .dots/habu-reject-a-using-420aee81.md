---
title: Reject a using-stack overflow in check.f
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:57:46.458939+01:00"
---

Problem: src/core/checker.f CHECKER-USING (:14791) stops check.f with an internal error, 'checker: using stack overflow', where the load rejects E-USING-OVERFLOW (src/habu/interpreter.f :1237). Acceptance: check.f --verify-only prints the load's E-USING-OVERFLOW record at the same place with rc 70, through the load's writer; a require-check case fails without the change. Depends: none. Claim: unassigned.
