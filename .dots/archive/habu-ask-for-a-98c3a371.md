---
title: "Ask for a halt and a child's turn in one loop"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T12:42:03.624990+01:00"
closed-at: "2027-01-01T18:27:59.772945+01:00"
---

Problem: STOP-ASK and POLL-NOW (src/lib/process.f:986, :1039) each hold the same loop: poll with no wait, again on EINTR, E-PROC-OUTPUT on a fault. Acceptance: one word polls and both use it; stdlib-process-fixtures passes. Depends: none. Claim: unassigned.
