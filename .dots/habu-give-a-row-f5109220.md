---
title: Give a row its variable number once
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.284537+01:00"
---

Problem: FIND-ROW (src/lib/sparql/emit-triple.f:1536) reads each row node's variable number on every row of every call through SAME-AS? (expression.f:934) and NUMBER-NAMED? (:923), 15-30 PART@ calls per distinct, and calls VARIABLE-NUMBER (:928) for its reader each call, 10-16 per distinct (/home/joel/carl-briefs/zen-load/prd-table.txt). Acceptance: FIND-ROW reads no node part to compare a row's variable; statements identical; compile instructions not up on the eight cases. Depends: none. Claim: unassigned.
