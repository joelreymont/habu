---
title: Time tcp4 waits from what the wait controls
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T10:40:52.970473+01:00"
---

Problem: src/lib/net/tcp4-test.f T-WAIT-DATA charges the wait with ready minus the peer's write even when the main thread entered READABLE-WITHIN? after the write, so a main thread held before the wait fails its 500 ms bound; T-READ-WAITS stamps start after TASK:ACTIVATE, so a main thread held there fails 'elapsed >= 40'; T-REJECTED frees a port and expects connect to be refused, which another process taking the port breaks ('connect: unexpectedly opened'). Acceptance: each case times only the wait it asserts (from the later of the peer's write and the wait's start) and T-REJECTED connects to a port it keeps bound without listening; tcp4 passes under 30 concurrent copies. Depends: none. Claim: unassigned.
