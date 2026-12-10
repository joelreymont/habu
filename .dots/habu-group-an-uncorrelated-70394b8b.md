---
title: Group an uncorrelated sub-SELECT once under a NOT EXISTS or MINUS
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T16:50:15.921151+01:00"
---

Problem: a NOT EXISTS or MINUS holding an uncorrelated grouped sub-SELECT beside a correlated triple makes PostgreSQL rebuild the GroupAggregate once per outer row; on uf100 both shapes (carl-briefs/zen-load/scan1rv-report.txt, cases n20 and n21) pass 10 s on every tree. Acceptance: the groups are built once per statement, both cases read what one grouping plus a probe per outer row reads, a test fails on the old form. Depends: none. Claim: unassigned.
