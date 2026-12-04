---
title: Speed a SPARQL label filter on a predicate variable
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:46:43.808877+01:00"
---

Problem: Zen corpus queries 1627-1646 (a FILTER on a predicate variable's label, STRSTARTS(STR(?p),...)) take about 260 ms each on master's emitter (carl_load). Reading the notnull lookup through an inner JOIN was measured and rejected: PostgreSQL estimates the join at 1/n_distinct(node.id) of the fact rows (70-300x too few) and slows other queries (162: 16 to 203 ms). Acceptance: the cause found and fixed in the emitted statement; 1627's answer unchanged; no Zen corpus query slower. Depends: none. Claim: unassigned.
