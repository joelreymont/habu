---
title: Write an EXISTS a BIND reads once per level
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T16:35:00.770681+01:00"
---

Problem: a BIND of an EXISTS that meets a bound variable writes the EXISTS's subquery twice at each level (unh, carl-briefs/zen-load/unh-report.txt 'Out of scope'), so PostgreSQL plans and runs it twice per row. Acceptance: the statement holds the subquery once per level, rows and answers equal, a test failing on the twice-written form. Depends: dot 7489f428 (the union stack). Claim: unassigned.
