---
title: Fail the gate-signal case a writer outlives
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:35:24.580377+01:00"
---

Problem: test/gate-signal-test.f EXPECT-GONE waits for the FIFO's end of file with no deadline (-1 GONE-WITHIN?) while the test itself holds LIFE-WR, which keeps an escaped writer (a cat reading the LIFE FIFO) alive, so an escape hangs the suite for good (an hour in the 59f16614 run) instead of failing it; killing the writer then lets the case pass. Acceptance: an escaped writer fails the case with a message naming it, within a bounded wait, shown by a case that leaves one. Depends: none. Claim: unassigned.
