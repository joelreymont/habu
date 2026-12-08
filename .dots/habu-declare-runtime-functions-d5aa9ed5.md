---
title: "Declare runtime functions' measured costs to PostgreSQL"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:23:07.806667+01:00"
---

Problem: every SPARQL runtime function PostgreSQL calls rather than inlines declares procost 100 (src/lib/sparql/runtime.sql, Zen's sql/sparql.sql and sql/schema.sql), but measured per call on neubau (units of 3.78 ns) concat costs 985, cast 787, in 654, arithmetic 548, floor 480, substr 428, lcase 376, relation 376, equal on numbers 301, sparql_date_term 270, order on numbers 243, sparql_instant_term 223 and within about 7, so the planner weighs plans on costs off by 2-14x; table and method in /tmp/carl-rxc on spark (p1.tsv, p2final.tsv). An inlined function's cost is its built-ins' (textregexeq and the jsonb operators at procost 1), which no COST clause reaches. Acceptance: each called function declares a COST within 2x of its measured cost; Zen's corpus plans that change run no slower; the measurement method is a test or tool that keeps them true. Depends: none.
