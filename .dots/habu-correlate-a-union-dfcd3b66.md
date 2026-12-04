---
title: Correlate a UNION inside an OPTIONAL
status: active
priority: 2
issue-type: task
created-at: "2026-12-04T08:39:36.521118+01:00"
---

Problem: Habu's SPARQL emitter makes a UNION's arms MATERIALIZED CTEs unless an arm is a lone scan (src/lib/sparql/emit-arms.f:399), so a UNION nested in an OPTIONAL that joins on an outer variable is computed for the whole store before the join: Tender's goods-lot query on prod1 scans 632k zen:written-by facts to use 1566 (cost 9.6M of 9.6M) and hits Zen's 5 s limit on every answering tick. Acceptance: an OPTIONAL group that joins on an outer variable is joined per outer row (LEFT JOIN LATERAL under the outer bindings), so its cost follows the outer rows: the goods-lot shape on 600k rows answers in milliseconds, with the same answers as today. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-optional
