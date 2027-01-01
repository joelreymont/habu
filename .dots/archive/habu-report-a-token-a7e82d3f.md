---
title: Report a token fault after an unseen call
status: closed
priority: 2
issue-type: task
created-at: "2026-12-15T22:25:02.115726+01:00"
closed-at: "2027-01-01T21:18:04.596065+01:00"
---

Problem: src/core/check-walk.f CHECK-VERDICT returns VERDICT-DEFERRED once UNSEEN is set, before it tests RCOMPILE, so a token refusal pinned after a call the pre-verifier has not seen is never reported at --verify-only: `: X ( -- ) PZR then ;` after a top-level rendering evaluate defining PZR gives rc 0 with W-CHECK-DEFERRED on both master and the TRUSTED: candidate, where --load refuses it. Acceptance: a compile refusal pinned anywhere in a body is reported at --verify-only even when its verdict is deferred, with a test. Depends: none. Claim: unassigned.
