---
title: Test that DRIVE takes an event queued before the limit
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T08:50:15.390806+01:00"
---

Problem: src/lib/browser/clearance.f DRIVE takes the limit only after a STEP that waited on EVENT, so an event a command's wait queued before the deadline passed moves first; no case shows it: HELD, STANDS and FELL pass with the limit taken before or after the STEP (re-review of utrnlvtl, 2026-12-30). Acceptance: a clearance-test case with one deciding event in CHROME's queue (read by a SEND, never raced against Chrome's writing), its deadline then put in the past and DRIVEn: the event decides; with LIMIT before STEP the case fails; no clock of the test's own decides it. Depends: none. Claim: unassigned.
