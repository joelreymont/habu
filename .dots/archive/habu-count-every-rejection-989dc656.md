---
title: Count every rejection a check ends on
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T20:52:42.866249+01:00"
closed-at: "2027-01-01T21:16:47.090647+01:00"
---

Problem: E-CHECK-REJECTED is missing, or leaves a rejection out of its count, when a declaration or a library definer throws the rejection: parses: NOPE 1 and generates: NOWHERE ( -- n ) end with their record alone, and ARENA T:X n over an existing X-NEW (src/lib/arena.f required) ends so too, or says 1 after two records. Acceptance: each check that rejected something ends with one E-CHECK-REJECTED whose count is the number of error records before it. Depends: none. Claim: unassigned.
