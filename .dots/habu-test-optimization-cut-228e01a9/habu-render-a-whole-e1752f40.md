---
title: Test that a diagnostic shows a whole effect
status: closed
priority: 3
issue-type: task
created-at: "2026-10-03T21:58:27.891741+03:00"
closed-at: "2026-12-08T10:02:42.565278+01:00"
close-reason: no one shown to meet it
---

Problem: a diagnostic prints a wide effect whole, because its text buffer grows (src/core/render.f:312), but no test holds it, and a fixed buffer once cut such an effect short. A word declared with 70 `n` inputs and the body `drop` shows all 70 declared inputs and all 139 inferred cells; one with 255 shows 255 and 509, in prose and under `--json-errors`. Acceptance: a test rejects a definition with 70 inputs and one with 255, and asserts the full count of types in the declared and the inferred effect, in prose and in JSON. Depends: none. Claim: unassigned.
