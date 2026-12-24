---
title: Check the error each C2 rejection test expects
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T06:10:15.619096+01:00"
---

Problem: most C2 rejection cases assert only exit 70 (SUBJECT:EXITED?), never the error code: test c2-read-effects :44-78, c2-mut-view, c2-loan-checker, c2-view-record-mut and many cases of c2-memory-source (census /tmp/jerry-census/out-03.md, 2026-12-24). A case rejected for another reason still passes, the failure certify-does-definer's long-named case had (ebce5c13). Acceptance: each C2 rejection case asserts its error code and position; each fails once with the rule it tests disabled. Depends: none. Claim: unassigned.
