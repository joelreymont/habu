---
title: "Decide a datatype's plainness and class once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.307830+01:00"
---

Problem: NAMED? (src/lib/sparql/emit-candidate.f:80) and EXPRESSION-VAR (emit-narrow) call PLAIN? (emit-parameter.f:111), which reads the IRI's HEAD$ on every use (7-28 PART@ calls per distinct; uni240 480 calls on 2 nodes), and DATATYPE-CLASS (emit-filter.f:229) calls KEPT-CLASS (:218) on every use (8-19 per distinct) (/home/joel/carl-briefs/zen-load/prd-table.txt). Acceptance: plainness and class decided once per datatype member; statements identical; compile instructions not up. Depends: none. Claim: unassigned.
