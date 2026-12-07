---
title: "Find why signal-test's loser misses its deadline under load"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T13:55:41.692790+01:00"
---

Problem: in the full suite on a loaded spark (load 36), src/lib/signal-test.f RACE-CASE's assertion 'the loser closed on its own deadline, not on the next signal' (:483) failed; standalone it passed 5 of 5. Acceptance: the cause named from evidence and the fix landed, so the case fails only when the loser waits past its own window and the suite passes under load. Depends: none. Claim: unassigned.
