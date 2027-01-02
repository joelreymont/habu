---
title: Find a used primitive without a table walk
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T08:50:47.644293+01:00"
closed-at: "2027-01-02T09:46:18.468987+01:00"
---

Problem: src/core/checker.f NAV-PRIM-ENTRY compares every row of the primitive table with a name at each use of a primitive, so each use costs the table's length; it was about a fifth of what hb --check --json adds to a load (profile of the change "Write a check's uses as JSON"). Acceptance: the cost of a use does not grow with the table, and the use lines stay the same. Depends: none. Claim: unassigned.
