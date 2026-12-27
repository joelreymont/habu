---
title: Pin a snapshot of an attached store without a trip
status: open
priority: 2
issue-type: task
created-at: "2026-12-27T20:08:40.065716+02:00"
---

Problem: each snapshot of an attached store costs a round trip (PIN, src/lib/db.f near :3061): 23 of the 30 trips of opening a Maki design again. A served store has one session, so by reading its client knows the last commit already; compaction would have to be told. The client keeps the lease of its own last commit until its next one, so the server counts every page it may still read (carl: commits will write into room that earlier ones freed, habu-write-a-store-17245cc1, ruling M5). Acceptance: a snapshot after the session's own last commit makes no trip, shown correct against a compaction at every point (its spec first if the state machine changes). Depends: none. Claim: tim.
