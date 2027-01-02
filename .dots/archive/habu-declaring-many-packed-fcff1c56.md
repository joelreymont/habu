---
title: Declaring many packed types is quadratic
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T14:55:31.426808+01:00"
closed-at: "2027-01-02T14:55:46.025850+01:00"
---

Problem: LAY-FIND in src/core/type-family.f scans every layout record, and the lookups of a generated word's or a constructor package's family scan every variant or family, so declaring n types takes time with n squared. Acceptance: the last of many declarations costs what the first did. Depends: none. Claim: unassigned.
