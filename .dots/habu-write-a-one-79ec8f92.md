---
title: Write a one-row VALUES column once inside a union fence
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T07:54:33.174711+01:00"
---

Problem: a one-row VALUES whose column meets a fenced union is written twice inside the fence, as its fixes' = ANY over the VALUES CTE and as the constant itself (query /home/joel/carl-briefs/zen-load/cb1-report.txt failure 2, /tmp/carl-cb1/x/q1-t.rq: Filter q_1.o_ref = 621 AND q_1.o_ref = ANY ((InitPlan 2).col1)), so PostgreSQL estimates one condition twice; before the constant meet moved inside, the constant stood above the fence. Acceptance: such a column is written once inside the fence, as the constant; answers equal. Depends: the union fence stack (pmxtlloq) landed. Claim: unassigned.
