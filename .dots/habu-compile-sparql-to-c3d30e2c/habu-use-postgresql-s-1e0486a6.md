---
title: "Use PostgreSQL's planner as a tool for SPARQL"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-26T19:41:18.721647+01:00"
closed-at: "2026-11-29T13:55:33.119970+01:00"
---

Problem: Joel 2026-11-26: "integrating with [PostgreSQL's cost-based optimizer] and using it as a tool". The compiler withholds one join from PostgreSQL's planner: a keyed union's bound rows are a MATERIALIZED CTE in every query, though where they are one source read with no constant subject or object NOT MATERIALIZED ran the whole-base count (K2) 1.75 to 3.2 times faster; chains need it (C4 0.3 ms materialized, 48.6 ms inlined). Plan cost cannot choose per query: on Zen's 35-query fixture it ranks wall time at Spearman 0.79, and 0.36 among queries over 50 ms, as PostgreSQL multiplies the selectivities of patterns on one subject. Acceptance: such bound rows are written NOT MATERIALIZED, every other statement is byte-identical, answers are equal and K2 on Zen's sized fixture is faster than materialized. Depends: none.
