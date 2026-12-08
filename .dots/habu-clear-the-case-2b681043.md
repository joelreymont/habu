---
title: Clear the case label after route cover cases
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T12:04:42.580956+01:00"
---

Problem: src/lib/net/http-test.f ROUTE-COVER-CASES (about :3109) sets T-LABEL and never clears it, so any later unlabelled case that fails is reported as 'a method that is not a token is E-ROUTE'. Acceptance: a failure after ROUTE-COVER-CASES is reported under its own label or none. Depends: none. Claim: unassigned.
