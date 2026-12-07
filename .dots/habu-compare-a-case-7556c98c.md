---
title: Compare a case-folded column with a constant by index
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T22:01:42.376530+01:00"
---

Problem: FILTER(LCASE(?l) = "equity") compiles to (CASE WHEN least(3*octet_length(label),1048577)<=1048576 THEN lower(label COLLATE "pg_unicode_fast") ELSE ... END) = sparql_string($1), which no index matches, so Zen's zq-company line 142 probes node by key 6,015 times on the lane store; a compared value enters no answer, as LIKE's operand does (src/lib/sparql/emit-expression.f:38-41, LIKE-OPERAND+). Acceptance: a native text comparison of LCASE or UCASE of a column writes lower/upper of the column unbounded, as LIKE does, so lower(label COLLATE "pg_unicode_fast") = $1 is served by node_lower_trgm; zq-company 142 reads at most master's 16,504 buffers on both Zen stores; answers equal; no corpus query slower. Depends: none. Claim: unassigned.
