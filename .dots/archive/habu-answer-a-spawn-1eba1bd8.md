---
title: "Answer a spawn's failed descriptor close"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-09T11:18:09.152945+01:00"
closed-at: "2027-01-02T11:48:07.132665+01:00"
---

Problem: src/lib/process-fork.f drops close_range's answer in the child after fork, so a failure leaves the parent's descriptors open in the program it runs. Acceptance: the child reports the failure as it reports a failed exec. Depends: none. Claim: unassigned.
