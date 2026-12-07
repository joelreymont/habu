---
title: Wait for the rest, not a guess, in model-test
status: closed
priority: 2
issue-type: task
created-at: "2026-12-07T14:42:13.443144+01:00"
closed-at: "2026-12-07T16:15:25.185152+01:00"
---

Problem: src/lib/net/model-test.f's RESTS-CANCELLED and STOP-REST sleep 800 ms (WAKE-MS) before their cancel or stop, hoping the call has begun its rest, and fail with no defect when a host runs them late. Acceptance: both wait for the state the call records as it rests, and no sleep stands between the call and the cancel. Depends: none. Claim: unassigned.
