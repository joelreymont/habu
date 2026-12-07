---
title: Keep net tests off short server bounds
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:42:38.265275+01:00"
---

Problem: mcp-routes-test, bearer-test, test-model-test, test-issuer-test, web-session-test, mcp-test and ws-test (src/lib/net) serve every case at a 500 ms idle bound (IDLE-MS), so a request whose head comes later on a loaded host is closed unanswered and the case fails with nothing wrong, as http-test did. In http-test.f, HALTED-REPLY-CASE fails when its halt comes after the server's 200 ms linger, CLOSED-BY-SERVER? asserts a close within 1 s, and SHARED-DEADLINE-CASE (200 ms) and FLOOD-CASE (1 s) pass on a late head but then test nothing. Acceptance: only a case about a bound runs under a short one, and no request's head is read under it; each test passes, and still tests what it names, under random pauses of its process. Depends: none. Claim: unassigned.
