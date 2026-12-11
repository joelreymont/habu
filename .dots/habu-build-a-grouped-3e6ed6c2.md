---
title: Build a grouped union once where it reads no outer row
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T04:23:22.723098+01:00"
---

Problem: LN3-2 (/tmp/carl-uf9/q/LN3-2.rq) times out at 15 s on uf10 with master's SQL: a grouped union that reads no outer row is planned as a sorted Group over a Merge Append, which PostgreSQL reruns for every outer row (ExecReScanAgg reuses a HashAggregate's table on rescan, nodeAgg.c about :4486-4495; a sorted Group has no such reuse). Under the union shield's holder it ran in 5,189 ms only because the extra FROM item changed the plan to a HashAggregate; the shield drops that holder at one-item levels (u3h, /tmp/carl-u3h). Acceptance: LN3-2 finishes under 15 s on uf10 with an equal answer, and no corpus statement reads more rows (exact counts) or runs slower than master's plus a tenth. Depends: none. Claim: unassigned.
