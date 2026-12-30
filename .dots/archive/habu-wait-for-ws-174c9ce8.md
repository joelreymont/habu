---
title: "Wait for WS's loss in LOSS-CASE, not a sleep"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T14:26:46.554534+01:00"
closed-at: "2026-12-30T17:30:24.624263+01:00"
---

Problem: src/lib/net/ws-test.f LOSS-CASE (master bd236af9, :1634) sleeps SHORT-MS before it checks that a socket lost while its call is out was told no closed, so a clock of the test's own decides whether a closed told too early is caught (test/AGENTS.md: no clock of a test's own decides its outcome). Acceptance: the case waits, through an event of WS's own, until WS has handled the loss with the call out, then checks that no closed was told; no sleep is left in it. Depends: none. Claim: unassigned.
