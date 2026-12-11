---
title: "Estimate a fence's scans as joined, not crossed"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T06:14:25.965271+01:00"
---

Problem: in a star past the window each lateral fence's 4 scans of knowledge.quad are estimated as a cross product, 625 rows per fence (5^4), so star-169's top estimate is 6.6e102 rows (hunt pscan, spark /tmp/carl-pscan); the scans are joined by their shared subject, which PostgreSQL does not see as joining them inside the fence. Acceptance: a fence of k scans on one subject is estimated at or under the rows of one scan of its least selective predicate; plans and answers of the corpus no worse. Depends: none.
