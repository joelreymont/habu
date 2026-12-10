---
title: Write a CTE-fenced union without OFFSET 0
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T07:33:05.168436+01:00"
---

Problem: a union fenced as a MATERIALIZED CTE body is written WITH tK AS MATERIALIZED (SELECT * FROM (... UNION ALL ...) AS tM OFFSET 0); MATERIALIZED already keeps PostgreSQL from pushing conditions in, so the OFFSET 0 is redundant (JOIN-LATERAL's once arm, src/lib/sparql/emit-table.f; seen in emit and pg of both-checks, f3b-report.txt in /home/joel/carl-briefs/zen-load). Acceptance: no fence inside a MATERIALIZED CTE body writes OFFSET 0; plans and answers unchanged; no compile instr or peak up. Depends: the union-fence stack (snnoqtrm, rvumrkpr) landed. Claim: unassigned.
