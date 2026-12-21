---
title: "Keep a finally body's rejection record past its cleanup's"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:01:31.499004+01:00"
---

Problem: a cleanup that passes a rejection record of its own (REJECTION:SAVE then PASS) replaces the body's record (rejection.f:1436-1439, 1510-1518; FINALLY-COUNT moves STAMP only at the kept count); t0.f:3140-3142 claims the record survives (from the finally-text design, inferred, not reproduced). Acceptance: reproduce; the body's record reaches the catch, or the claim is corrected with the reason. Depends: none. Claim: unassigned.
