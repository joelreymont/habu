---
title: "Wait for the AWAIT's park off Linux"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T11:17:59.981377+01:00"
---

Problem: off Linux, the model test's AWAIT-PARKED (src/lib/net/model-test.f:3855-3857) sleeps WAKE-MS where it must wait for the main thread's AWAIT to park: no reader of the call a thread is blocked in exists there, so a slow host can cancel before the park and a fast one waits for nothing. On Linux it polls TEST-WAIT:MAIN-PARKED?. Acceptance: AWAIT-PARKED waits for the park by its event or a poll on every target, no sleep; model test passes on macOS arm64. Depends: a macOS host to run it. Claim: unassigned.
