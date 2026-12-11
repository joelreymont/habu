---
title: Write a CTE-fenced union without OFFSET 0
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T07:33:05.168436+01:00"
---

Problem: a union fenced as a MATERIALIZED CTE body is written WITH tK AS MATERIALIZED (SELECT * FROM (... UNION ALL ...) AS tM OFFSET 0); MATERIALIZED already keeps PostgreSQL from pushing conditions in, so the OFFSET 0 is redundant (JOIN-LATERAL, src/lib/sparql/emit-table.f:1456, fencing and naming the CTE at :1476-1477: FENCED, :1445, writes the OFFSET 0 and ONCE-NAMED, :1148, wraps it as MATERIALIZED; seen on the union stack in both-checks, f3b-report.txt in /home/joel/carl-briefs/zen-load; no master corpus statement reaches it today). Acceptance: no fence inside a MATERIALIZED CTE body writes OFFSET 0; plans and answers unchanged; no compile instr or peak up. Depends: none. Claim: unassigned.
