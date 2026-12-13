---
title: Join a group to bound variables as a lateral subquery
status: active
priority: 2
issue-type: task
created-at: "2026-12-13T08:59:38.626512+01:00"
---

Problem: the SPARQL compiler compiles a group (a UNION, or a group of patterns) joined to variables already bound outside it as a separate subquery, which PostgreSQL cannot push the join into, so each branch reads everything under its predicates before the join: Tender's checklist confirmation check (tenderd/bidding.f CHANGED near :657, its LATER union and EACH-FACT's halves) reads every zen:written-by citation and every zen:status fact of the base once a lot is confirmed: 275-326 ms at a tenth of prod1's volume, linear in the base; on prod1 it exceeds Zen's 5 s statement timeout, so the Felgueiras lot's checklist answers 504 (evidence /tmp/kzi/bidq: seed/, test/plan-confirmed*.txt, test/v1, test/v2, z/test/compile2.f). Acceptance: such a group compiles so the outer bindings reach each branch (a correlated LATERAL subquery, or the bindings pushed into each branch), with the same answers; the sparql suite holds a regression test on the shape whose plan reads only the bound rows; the seeded CONFIRMED plan falls to a few ms with Tender's query unchanged. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-lateral.
