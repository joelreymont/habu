---
title: Inline a SPARQL lone scan with a constant end
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:46:43.830181+01:00"
---

Problem: the bindings before an unbound predicate's arms are a MATERIALIZED CTE when their one read has a constant end, and a CTE column has no statistics, so each arm's join is misestimated (Zen corpus query 2719: 826 ms, inlined 342 ms, hand 58 ms). Acceptance: such a read is inlined into each arm; 2719's answer unchanged; no Zen corpus query slower. Depends: none. Claim: unassigned.
