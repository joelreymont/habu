---
title: Join a notnull SPARQL lookup inner
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:46:43.808877+01:00"
---

Problem: a FILTER on a predicate variable's label (STRSTARTS(STR(?p),...)) runs on every fact row because the label comes through a LEFT JOIN PostgreSQL cannot reduce (Zen corpus query 1627: 749 ms fragment, hand form 9.6 ms). Acceptance: a lookup slot the store marks notnull is read through an inner JOIN; 1627's answer unchanged and its time near the hand form; no Zen corpus query slower. Depends: none. Claim: unassigned.
