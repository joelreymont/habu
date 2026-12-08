---
title: Go on after a duplicate definition in a multi-error load
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T11:36:03.239665+01:00"
---

Problem: in a multi-error load (CHECK:MULTI-ERR-BEGIN ... CHECK:MULTI-ERR-END, and check.f --all-errors), a definition rejected E-DUPLICATE-DEFINITION stops the whole load: src/core/check-hook.f:610 rejects before DEFINITION's multi-error resume, so nothing after it is checked or reported. Every other rejected definition is reported and the load goes on. Acceptance: a load with a duplicate definition followed by a definition with its own error reports both and goes on to the end, as a test. Depends: none. Claim: unassigned.
