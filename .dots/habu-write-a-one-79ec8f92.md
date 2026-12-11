---
title: Write a one-row VALUES column once inside a union fence
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T07:54:33.174711+01:00"
---

Problem: a one-row VALUES whose column meets a union is written twice: inside the arm as = ANY(ARRAY(SELECT knowledge.sparql_id(t3.column1) FROM t3)) over the VALUES table, and outside as t5.v2 = knowledge.sparql_id(t4.v2), from which PostgreSQL derives the constant into the arm (query /tmp/carl-cb1/x/q1-t.rq on carl_load36, base tenders: Filter q_1.o_ref = '621' AND q_1.o_ref = ANY ((InitPlan 2).col1)), so PostgreSQL estimates one condition twice. Acceptance: such a column is written once inside the arm, as the constant; answers equal. Depends: none. Claim: unassigned.
