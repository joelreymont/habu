---
title: Find why a lost ROLLBACK lost its text
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T10:35:14.861231+01:00"
---

Problem: src/lib/pg-rows-test.f ROLLBACK-LOST (about 472) failed once in a full suite on spark under load: both REJECTION-NAMES checks (PG:REJECTED$ starts with '42P01: ' and names lost_missing_q) were false while the body still threw PG:E-QUERY and connection A ended. It passed alone 3 of 3 times and in 4 other full suites. Acceptance: the cause is found and fixed where it lies, so the case cannot fail from timing. Depends: none. Claim: unassigned.
