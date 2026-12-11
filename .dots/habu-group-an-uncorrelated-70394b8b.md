---
title: Build a group that reads no outer row once per statement
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T16:50:15.921151+01:00"
---

Problem: a grouped sub-SELECT or grouped union that reads no outer row is rebuilt by PostgreSQL once per outer row: a sorted Group or GroupAggregate has no reuse on rescan, where ExecReScanAgg keeps a HashAggregate's table (PostgreSQL 18.6 nodeAgg.c about :4486-4495). On uf100 a NOT EXISTS (n20) and a MINUS (n21) each holding an uncorrelated grouped sub-SELECT beside a correlated triple pass 10 s on every tree (carl-briefs/zen-load/scan1rv-report.txt); on uf10 LN3-2 (/tmp/carl-uf9/q/LN3-2.rq) times out at 15 s on its grouped union, and ran in 5,189 ms only where an extra FROM item turned the plan into a HashAggregate. Acceptance: such groups are built once per statement; n20, n21 and LN3-2 read what one grouping plus a probe per outer row reads, with equal answers; no corpus statement reads more rows (exact counts) or runs slower than master's plus a tenth; a test fails on the old form. Depends: none. Claim: unassigned.
