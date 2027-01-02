---
title: "A type's use pays for other types' fields"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T14:16:13.043036+01:00"
closed-at: "2027-01-02T14:30:58.717169+01:00"
---

Problem: src/core/type-family.f chains field records by a hash of their owner (FVX), so a reader of one owner's fields walks every owner in its bucket, and PF-FIND scans every field the process knows. Acceptance: the cost of a use of a type does not grow with the other types declared. Depends: none. Claim: unassigned.
