---
title: Wait for a wake by its event in WAKE-TRIES
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T11:17:59.981377+01:00"
---

Problem: the model test's WAKE-TRIES (src/lib/net/model-test.f, ~3665-3670 at cf415267) retries by sleeping between tries, where a test waits for a condition through its event or by polling with a deadline. Acceptance: WAKE-TRIES waits on the wake's own event or polls with a deadline, no sleep; model test passes with a steady check count. Depends: none. Claim: unassigned.
