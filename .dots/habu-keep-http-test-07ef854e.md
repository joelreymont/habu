---
title: "Keep http-test's requests off its idle bound"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:17:34.307003+01:00"
---

Problem: src/lib/net/http-test.f serves 32 times with IDLE-MS (500 ms, :97), the time a connection may wait for its request's head, though most of those cases do not test that bound. On a loaded host a client whose head arrives later is closed unanswered and the case fails: 1 of 24 runs, 8 at once, failed an expected 413 with libcurl code 52 (empty reply) in LARGE-BODY-CASES. Inferred, not yet shown: that the idle bound closed it. Acceptance: the cause is shown; only a case about the idle bound runs under a short one; the test passes under random pauses of its process. Depends: none. Claim: unassigned.
